# Library-audit follow-ups moved out of code comments (2026-12-06; library-audit 2026-09-16 ClinicoPathDescriptives)

The library reviewer counts TODO/FIXME comments in shipped R files as a finding, so follow-ups live here.
`tools/release_gate.py` (`check_todo_comments`) now FAILs on one in any shipped file.

### ClinicoPathDescriptives `/audit-module` findings (2026-12-21 13:27, standard profile; fixed in round 3 the same day)

Report: `../ClinicoPathDescriptives/docs/audit/MODULE_AUDIT_REPORT_20261221-1327.md` (gitignored there).
Probe scripts and reviewer sections: `development-scripts/audit_clinicopathdescriptives_2026-12-20/audit-module-2026-12-21/`.
14 READY, 0 HIGH. 23 MEDIUM reported, 15 reproduced by a run, 3 refuted. Fixed by four parallel fixers (tables, quality, detect, plots); regression tests
`tests/testthat/test-clinicopath-descriptives-release-1-2-0-audit-*.R` (110 blocks, each fails on the build before the fix).
Sibling installed in jamovi 2026-12-21 19:46: every sibling test file 0 failures; release gate 0 blocking; smoke PASS.

- [x] `checkdata`: "MAD (Median Abs. Deviation)" shows the 1.4826-scaled value; a degenerate IQR rule is still counted ("flagged by 2 of 2 methods") on 0/1 data; "Data appears suitable for planned analyses" printed beside "Highly skewed".
- [x] `outlierdetection`: the skewness notice recommends the Robust Z-score, which flagged 8.1% against 1.7% on log-normal data; Mahalanobis at n = 15 reports 0 outliers with no notice that it cannot flag at that n.
- [x] `vartree`: a root title equal to a level of the first variable puts that level's mean on the root.
- [x] `crosstable`: a group level "Total" (finalfit) or "Overall" (gtsummary) gives two identical headers; a variable named `label` fails under finalfit; "NA" in the NEJM test cell where the notice says blank; 29 messages name gtsummary/arsenal/finalfit while the dropdown shows other titles.
- [x] `tableone`: a median of 0.00375 prints "0.00 [0.00, 0.02]" (t1) and "0.00 (0.00, 0.03)" (t2).
- [x] `dataquality`: column "N" counts rows including missing, beside "Missing".
- [x] `agepyramid`: single-gender summary says both columns sum to 100%; a custom colour with a leading space fails at render with no notice.
- [x] `summarydata`: one sentinel value (999 among values near 1) gives a 3.9 MB panel (20,534 histogram bars); `svglite` is needed at run time and arrives only through `kableExtra`.
- [x] `reportcat`: three Turkish entries write `%{percent}` while the value already ends in "%" ("%60.0%"); fix in the sibling and umbrella `tr.po`, rebuild `tr.json`.
- [x] Decision taken (D1, convert everywhere with `jmvcore::toNumeric()`): whole-number columns typed Nominal/Ordinal are refused by `alluvial` (weight), `categorize`, `summarydata`, `vartree` (summary variable) and converted by `agepyramid`, `benford`, `outlierdetection`, `chisqposttest`. `test-summarydata-validation.R:242` asserts the refusal. Convert everywhere, or keep refusing and name the remedy in the message.
- [x] Decision taken (D2, keep as is): `chisqposttest` and `summarydata` blank their panels before a `reject()` (deliberate per the code comment; against review guide section 5).
- [x] Round numbers in scientific notation: `alluvial`, `benford`, `categorize`, `checkdata`, `chisqposttest` ("1e+05", "5e-04", "3e-04").
- [x] `venn`: 15 "Advanced Venn Styling" controls have no `enable:` binding (source only, not run).
- [x] Checkpoints inside catch-all handlers (`chisqposttest`, `reportcat`, `summarydata`, `tableone`, and `venn`) re-raise a restart; tested with `flush = FALSE`.
- [ ] Not run, needs the jamovi window: client-side rounding items (`benford` bin listing, `categorize` break points, `vartree` pattern percent); table notes cut at " [" on older jmvcore (complete on jamovi 28.19; 2.7.27 untested).
- [x] The LOW items that were confirmed or shown by a run were fixed with the MEDIUMs; refuted items left alone.
- [ ] Still open from round 3: `alluvial` 2 (needs a default change), `reportcat` 4 and `benford` 11 (need new options), `summarydata` 8 (table structure), `chisqposttest` 11 column-% half (needs a column), `checkdata` 6 transform name untranslated, `benford` plot panel titles come in English from benford.analysis, most INFO items.
- [ ] Stale catalog entry: the old crosstable description (lower-case "hmisc") is still in the sibling `catalog.pot`/`tr.po`/`en.po` (release gate advisory).

### ClinicoPathDescriptives pre-release review follow-ups (2026-12-20, closed 2026-12-21)

Deferred from the execution-based review before the 1.2.0 submission and fixed in the second pass
on 2026-12-21, together with what reading the nine example files in jamovi 28.19 turned up.
Regression tests: `tests/testthat/test-clinicopath-descriptives-1-2-0-followup-*.R`
(50 blocks; each fails on the build before the fix). Harnesses:
`development-scripts/audit_clinicopathdescriptives_2026-12-20/`.

- [x] `crosstable`: each p-value names its test in the Clinical summary style; the NEJM, Lancet and
      Hmisc legend explains the rank-based F statistic beside the "Wilcoxon" footnote.
- [x] `crosstable`: only whole-number codes are treated as categories (changes results for a
      non-integer measurement with few distinct values in two styles).
- [x] `crosstable`, `tableone`: per-variable decimals in the arsenal and gtsummary cross tables;
      finalfit states its fixed decimals in a note.
- [x] `chisqposttest`: note for a pair with identical distributions; counts-mode sentences say
      "observations"; integer count cells; welcome text names the right module.
- [x] `checkdata`: singular forms, decimal-year ages, blank strings as missing, CV wording for coded
      and negative variables, nested parentheses, sentences that said "below" for content above.
- [x] `checkdata`, `vartree`, `venn` and others: upper-case emphasis in sentence case (about 80 msgids,
      Turkish carried over); 15 `toupper(.())` headings removed.
- [x] `summarydata`: one precision rule for the text panels and the gt table; plain sparkline labels.
- [x] `reportcat`: tie rounding matches the table; a single rate is not printed as a range.
- [x] `vartree`: no dangling comma with counts off.
- [x] `agepyramid`: percentage columns are unrounded proportions with `format: pc`; plural forms.
- [x] `outlierdetection`: the IQR rule is not applied when more than two thirds of the values tie
      (changes results); `checkdata`, `summarydata` and `dataquality` blank the rule when IQR = 0.
- [x] `dataquality`: the stale results heading is stored in the old `.omv`, not in code; jamovi
      rewrites it when the analysis re-runs, so the re-saved example carries the current title.
- [x] `crosstable`: unused `formula` parameter and the repeated `subtitle` item removed; `tableone`:
      unused `@importFrom jmvcore constructFormula` removed.
- [x] `categorize`: the report sentence uses the label precision.
- [x] `benford`: on a 72 ppi display the diagnostic plot lost every plain-face label (text under
      8 px is not drawn by jamovi's image device on macOS). The renderer lays the panels out itself
      and sets the text size.
- [x] `dataquality`: rotated labels of the last columns ran off the Missing Patterns plot.
- [x] Sibling: `tests/testthat/setup-null-device.R` stops test runs rewriting the tracked
      `Rplots.pdf`. On 2026-12-21, at the user's request, the file was taken out of the three
      unpushed commits that held it (it was never in a pushed commit) and `Rplots.pdf` was added to
      the sibling's `.gitignore`. The old tip is kept at `refs/backup/pre-rplots-removal`.
- [x] `tableone` (Simple frequency tables) and `vartree` (nodes, pattern layer, Pattern Table,
      hidden-branch notice): missing values are labelled "Missing", not "NA". `tableone_test.omv`
      re-saved; its data table is unchanged.
- [x] Sibling tests under `R CMD check`: the nine release test files read `../../DESCRIPTION`,
      which the installed layout does not have, and two oracles used `format()`, which resolves to
      `jmvcore::format` there. `R CMD check` with tests: Status OK, 1,603 pass, 0 fail, 15 skips.
- [x] Turkish: three `venn` sentences printed the count and the total in each other's place.
- [x] `venn`: the UpSetR plot lost its set-size tick labels and bar counts (annotations on) or all
      of its labels (annotations off) at 72 ppi; text scales raised so every label is 8 pt or more.
      The advanced Venn diagram cut a long set name at the panel edge; the x axis now widens with
      the longest name.
- [x] `alluvial` (GG Alluvial engine) stratum counts at 2.5 mm and `venn` dense annotated UpSet
      bar labels at 2.8 / 2.2 mm were not drawn at 72 ppi; both are 8 pt or more now. Every literal
      text size in the 14 shipped analyses was listed and checked against 8 pt.
- [x] Example `.omv` files: jamovi 28.19 changed cells of text ID columns on open and save
      (`agepyramid_test` `id`, `histopathologyDescriptives` `int`). The committed data tables were
      put back into the re-saved files; all nine now match the committed data cell for cell.

Still open:

- [ ] `alluvial`: jamovi's snapshot has easyalluvial 0.4.0; `flow_border_size` is passed only when
      the installed function has it. Require `(>= 0.4.1)` once the snapshot moves.
- [ ] `dataquality`: the tied-share rule (more than two thirds of the values equal) is applied by
      `outlierdetection`, `checkdata` and `summarydata` but not here, where only IQR = 0 blanks the cell.
- [ ] `checkdata`: the score footer prints "Generated by ClinicoPath Data Quality Assessment Module"
      and the run date, so a re-run of an unchanged analysis changes its stored output.
- [ ] `agepyramid`: the sparse-band notice counts band totals, while the default percentages are
      within gender; a band with 5 cases in total can hold 1 or 2 of one gender.
- [ ] `summarydata`: jamovi chooses decimals per column, so a table that mixes scales prints a mean
      age as "49.4378". One row per statistic, or one table per variable, would avoid it.
- [ ] Other base-graphics or small-text plots in the umbrella: text under 8 px at 72 ppi is not
      drawn on macOS (see CHANGELOG 2026-12-21). Every plot type of the 14 shipped Descriptives
      analyses was rendered at 72 ppi in jamovi's R and read (`render72.R` in the audit folder);
      the other modules were not.
- [ ] jamovi 28.19 misreads text ID columns when it opens an `.omv` (wrong values in the last rows,
      different on each opening, reproduced with no module loaded). Cause: a shared buffer in
      `formatio/omv.py`. The report for the jamovi team is written
      (`development-scripts/audit_clinicopathdescriptives_2026-12-20/jamovi-team-report/REPORT.md`,
      with the small-text defect, which is `ragg` + Helvetica and not jamovi's code); sending it is
      the user's step.
      Checked 2026-12-21: the 42 example files of jjstatsplot, meddecide, jsurvival and OncoPath
      (171 committed versions) and the umbrella's 15 jamovi-saved files with a text ID column hold
      no altered cell (`gui/omv_history_scan.py`, `gui/omv_vs_source.py` in the audit folder).
      Run the scan again after any example is re-saved through jamovi before the fix ships.
- [ ] Tests: 9 umbrella blocks read `categorize_test`, `vartree_test`, `venn_test` or
      `chisqposttest_test`, which the sibling does not ship, so they cannot run there.
- [ ] Example `.omv` files were saved by the jamovi 28.19 server (archive version 11.0, the same as
      the files they replace); confirm once that they open in the oldest supported jamovi
      (`minApp: 2.7.27`), which is not installed here.

### ClinicoPathDescriptives follow-up (2026-12-19, `78ac10f`)

- [x] Translated the [12 English messages seen in Turkish output](vignettes/jamovi_library_review_guide.md#descriptives-verification-on-2026-12-19)
      and three more `reportcat` sentences in both catalogs. Verified adjusted summaries, missingness
      and exclusion messages, and the four five-set warning bullets in the installed sibling.
      The shared audit suite now repeats these [output checks](vignettes/jamovi_i18n_guide.md#checking-translated-output-in-the-sibling).
- [ ] Split `checkdata::.run` (1,518 physical lines) by responsibility when next opened for
      planned feature or bug work. Finding 5 stays deferred. Start with outlier checks,
      distribution, plausibility and HTML rendering.
- [x] The `outlierdetection` wrapping pass is present. The backend has 261 `.()` calls and
      all 245 Turkish catalog entries referencing that backend have translations.
- [x] The 32 braced escapes in `chisqposttest` and `venn` are gone. The power warning resolves
      in Turkish, as does the five-set warning.
- [x] `benford` and `summarydata` route through `Exploration` again. The sibling defines and cites `moments`.

### kappaSizeFixedN, kappaSizeCI (meddecide)
- [ ] One restricted-ML fit: `kappaSizeCI.b.R:.rmlSlopes` still fits with BFGS over the plain simplex, the
      copy that did not reproduce IR-03 in 912 rare-category fits; move both onto `kappaSizeFixedN`'s fit.

# jsurvival 1.1.7 pre-library-submission statistical review (2026-11-30)

Scope: logical, mathematical, statistical and clinical errors in the 9 shipped analyses; four parallel
reviewers ran each analysis against independent oracles (scripts kept in the session scratchpad only).
No CRITICAL defect; 1 HIGH, 3 MEDIUM, ~14 LOW. All fixed in the umbrella, synced with `_updateModules.R`.

## Acceptance criteria
- [x] Every fix has a regression test that fails on 1.1.6 (`test-jsurvival-audit-fixes-20261130.R`: 12/13 blocks fail on 1.1.6, 13/13 pass now; block 3 is the no-regression guard).
- [x] Sibling suite under `Rscript --vanilla`: 340 tests, 1775 expectations, 0 fail/skip/error, ClinicoPath not loaded.
- [x] Turkish: 20 new msgstrs in sibling AND umbrella tr.po, `msgfmt -c` clean, 0 untranslated; inst/i18n rebuilt.
- [ ] R CMD check --no-manual --no-vignettes: Status OK.
- [ ] release_gate (sibling) 0 blocking; submodule_smoke PASS; check_test_namespaces 0 foreign; saved GUI examples PASS.
- [ ] Installed in jamovi; GUI spot check of the zero-event Cox row.

## Fixed (finding -> where)
- HIGH survival: zero-event group divergent Cox HR shown + "compatible with no difference" -> blank cells, `not_estimable` note, dropped from narratives (`R/survival.b.R`, `.cox()`).
- MEDIUM survival: time-unit note claimed cutpoints rescaled -> note corrected + default-in-months disclosure (singlearm's decision: values used as typed).
- MEDIUM survivalcont (and survival): wrong median definition boilerplate -> singlearm's KM definition, only when a median exists.
- MEDIUM multisurvival: interaction models counted conditional/interaction terms as "significant factors", two panels disagreed -> both count only non-interaction variables, disclose.
- LOW: survival median lower-only CI text; silent missing-explanatory drops; calibration slope >1 text; RCS log-axis text; survivalcont landmark-as-missing, exhausted-tail 0%, tied-cutoff message, p=0.000; singlearm mean observed time label; multisurvival apparent C in nomogram text, strata contradiction, >10% bootstrap exclusion caveat; outcomeorganizer composite censored label; timeinterval caveat.

## Decisions
- Default cutpoints are NOT rescaled by unit (kept singlearm's documented decision; disclose instead).
- Version 1.1.7 (v1.1.6 tag already on 01dd6ca).
- Umbrella `jmvtools::prepare()` run 2026-11-30: 9 jsurvival headers -> 1.1.7; it also regenerated 21 other stale headers (jjstatsplot versions; agreement/enhancedROC/psychopdaROC clearWith + requiresData from commit 9420d9fd4). Commit those separately.
- pkgdown refused 8 unindexed `*Class` topics; added `@keywords internal` (as multisurvivalClass had). Site built; .jmo rebuilt (SHA in RELEASE_CHECKLIST).

# jsurvival 1.1.5 module audit — fix plan (2026-11-23; executed the same day, uncommitted)

Source: `../jsurvival/docs/audit/MODULE_AUDIT_REPORT_20261123-0943.md` (9 analyses; 3 HIGH, 22 MEDIUM,
about 95 LOW). Finding numbers below are that report's per-analysis numbers ("survival 3" = finding 3 in the
survival section).

## Goal and acceptance criteria

Goal: clear every HIGH and MEDIUM finding and the shared LOW classes, in the umbrella source, mirrored to
`../jsurvival`.

Done when all of these hold:

- [x] Every fixed finding has a test that failed on the unfixed tree (0 skips) and passes now.
- [x] English output is unchanged except where a finding says it must change (36-configuration text diff,
      old tree vs new tree).
- [x] `../jsurvival`: suite 0 failing / 0 skips with only jsurvival loaded; `tools/submodule_smoke.R` PASS;
      dependency guard 5/5; `release_gate.py` 0 blocking on both trees; `_updateModules.R --dry-run` 0 changes.
- [x] Turkish catalogue: 0 empty entries, `msgfmt -c` clean, `i18n_carry_translations.py` reads 0 to carry.
- [ ] `/audit-module ../jsurvival --functions <changed>` re-run reports HIGH 0 and no MEDIUM from this list.

## Results (2026-11-23)

Done and verified in `../jsurvival` (nothing committed in either repository):

- Phase 1: all three HIGH findings. Phase 2: all 22 MEDIUM findings, with D1-D6 on their recommended defaults.
- Phase 3: `<` in table cells; unit-aware plot window in the three analyses that lacked it; static panels in
  datetimeconverter and outcomeorganizer; the multi-event hint in singlearm and survivalcont; singlearm 2-4;
  the Time Interval summary labels.
- Regression file: `tests/testthat/test-jsurvival-audit-fixes-20261123.R`, 37 blocks, 123 expectations; every
  block was seen failing before its fix except the ones noted under Rulings. Copied to jsurvival by hand
  (the mirror does not copy new test files).
- jsurvival: suite 28 files, 1,592 passing, 0 failing, 0 skips, ClinicoPath not loaded; install check
  `RESULT jsurvival PASS (0 findings, 1276 functions scanned)`; dependency guard 5 passing; release gate
  0 blocking, 0 advisory; `_updateModules.R --dry-run jsurvival` 0 add, 0 update, 0 delete.
- Turkish: 32 new or reworded strings translated, 0 empty, `msgfmt -c` clean, 0 to carry.
- Independent review of the diff (one fresh reader): 0 critical, 5 important, 6 minor. The 5 important ones
  are fixed with tests: three umbrella tests that pinned removed text; a false two-digit-year warning for
  date-times with a zone offset; one tick on a shortened plot window; the serial-range warning missing on the
  forced Excel path; a LASSO Cox message wrong for an all-censored cohort.
- English output over 36 configurations against commit `450fb61`: 13 items differ, each one an intended
  change (read item by item; one of them exposed the duplicated variable in the new calibration note, fixed).
- Umbrella: release gate 0 blocking; `jmvtools::prepare()` changed only the six expected headers.
- Umbrella tests: the 194 test files of these analyses were run. The 33 with any failure were rerun with the
  umbrella source loaded, on commit `18bc80d34` and on the new code: no block fails now that passed before,
  12 that failed before pass now, and 56 blocks fail in both (older failures, not from this work). Seven
  umbrella test files were updated because they pinned text this work changes.

Rulings made while executing (each is a decision taken without asking):

- CIF median at the last observed time (singlearm 2): behaviour kept, the always-true clause removed and the
  comment corrected. Cost if wrong: a well-defined median at the last time stays withheld.
- `<` neutralising applied without a look in the jamovi app (the connector was down), on the strength of the
  earlier in-repo measurement. Cost if wrong: a harmless space after `<` in such labels.
- Umbrella `devtools::document()` not run (whole-package load beside other uncommitted work). Cost: the
  umbrella `man/*.Rd` of survival, singlearm, multisurvival, outcomeorganizer and datetimeconverter lag by
  the new option-description sentences until the next `document()` run. jsurvival's are regenerated.
- Three test blocks were not seen failing as tests: the four datetimeconverter blocks (the failure was shown
  by a probe run instead) and `.plotWindow()` (a new function).
- Multi-cut log-rank p in survivalcont changed to survdiff's own without a dedicated test (same one-line
  class as the tested survival fix).
- outcomeorganizer (D2): only the option description was changed. A retitle to "Interval endpoints check" was
  tried and reverted, because the run-time messages call the feature "Interval censoring". Cost: the label
  still names a feature that only checks two columns.
- The interaction caveat in multisurvival lost its "are not ranked here" wording, since nothing is ranked now.
- `.plotWindow()`: a window the user shortens below two years with the spacing untouched gets five intervals.

Follow-up pass (2026-11-23, "fix the left open items"; uncommitted):

- Done per analysis: outcomeorganizer (hierarchy and recurrence notices, plot error surfaced, wording);
  oddsratio (Firth-aware advice, failed nomogram / univariable Firth named, panel layout, labels);
  lassocox (plot labels, split stated, empty states hidden, wording); timeinterval (timezone line, time basis
  only for months and years, ambiguity sentence, extreme-count pool, enable rules); datetimeconverter
  (wording, two-digit notice severity, panel title); survivalcont (PH notice once, restart passed on, failure
  reason kept, low/high side stated, unit-aware person-time default, seed placement); multisurvival (variable
  names as typed in the PH, contribution and interaction tables, Fine-Gray titles, forest-style message,
  dropped time points named); survival (median sentences, RMST unrounded and its bound message, landmark
  order, stratified column title and missing count, notes for optional steps without a variable); singlearm
  (readable severity, one Kaplan-Meier fit per run, completion notice only without errors).
- Shared: `.displayTerm()` in `R/utils-survival-tables.R`; "Outcome Recode Notes" title in five analyses;
  full category names in option titles.
- Translation: `tools/i18n_scan_literals.R` (parser-based list of English literals outside `.()`); about 95
  literals and fragments wrapped; 141 Turkish strings; catalogue 4,307 msgids, 0 empty.
- Umbrella: `jmvtools::prepare()` and `devtools::document()` run; only these analyses' headers and help
  pages changed, and each header matches jsurvival's apart from the package name.
- Verified: regression file 49 blocks, 157 expectations, passing under the jsurvival tree and under the
  umbrella source; jsurvival suite 28 files, 1,626 passing, 0 failing, 0 skips; install check PASS
  (1,278 functions); dependency guard 5; release gate 0 blocking, 0 advisory; dry-run 0 changes. Umbrella
  tests (194 files, umbrella source): no block fails that passed on commit `18bc80d34`; 14 umbrella test
  files were updated in total because they pinned text or rounding this work changes.

Rulings in the follow-up pass:

- Excel serial dates stay UTC in datetimeconverter (documented and tested behaviour; the note discloses it).
- Group and risk labels that are also written to the data sheet ("Low marker", "Low Risk"), method keys
  compared in code, finalfit-style metric lines and distribution names stay English.
- The literal scan is a list to read, not a gate count.
- The `strongest_*` computation inside multisurvival's two summary helpers is kept: a test reads the helper's
  return value. Only the unused locals were removed.
- `.displayTerm()` joins interaction parts with " * " ("g3: C * g2: Y").

Third pass (2026-11-23, "fix the still open items") - done, uncommitted:

- [x] survival: spline knots read from the fitted model (as stored numbers; an `eval()` first try tripped the
      no-eval audit test); reference-level notes; competing-risk Cox explanation; calibration plot message.
      Ruling: the two early explanation writes stay (they are the only content on an early return).
- [x] multisurvival: significance judged at the table's three decimals in BOTH branches (the first try
      missed the term-level branch, which is the one used; the re-audit caught it); nomogram failure reason
      shown; Fine-Gray nomogram axis checked by execution, no change needed.
- [x] survivalcont: residual plot caption names its model; precision note for a tiny per-unit hazard ratio.
- [x] singlearm: empty time-point explanation; restricted-mean SE blank with a note when there is no event;
      a failed hazard renderer shows its error.
- [x] oddsratio: `Age` and `age` keep their own labels (finalfit gets unlabelled data; cleaned names are unique).
- [x] lassocox: single-entry cache of the cross-validated fit (`.lassocoxCvCache`), keyed with `identical()`
      on the design matrix, outcome, folds, standardisation and glmnet version; fit warnings are replayed.
- [x] datetimeconverter: the 11 `enable:` bindings on the "Add to data" boxes removed. Ruling: "box always
      usable" over "box ignored while its preview box is off", which could leave an empty data column.
- [x] "Competing Risks" in every analysis that offers it.
- [x] Older failing umbrella test blocks: 58, not 56. All repaired in the test files (27 text moved to a
      table, 14 reject() now asserted, 11 harness, 5 the test's own input, 1 expectation reversed on
      evidence). No product defect among them.
- [x] `/audit-module ../jsurvival` re-run: `../jsurvival/docs/audit/MODULE_AUDIT_REPORT_20261123-1641.md`.
      1 HIGH, 17 MEDIUM, 80 LOW, 15 INFO as raised; 13 HIGH/MEDIUM fixed with tests the same day.

Still open after the re-audit:

- [ ] Nothing was looked at in the jamovi app (the connector does not start: `uvx` not found). This covers
      every rendering claim: NaN cells, empty headings, notes cut in the client, the "Add to data" boxes.
- [ ] survival [MEDIUM, not run]: rate-scale estimates at a fixed 3 decimals (`zto`) in the parametric and
      standardization tables.
- [ ] survival [MEDIUM, not run]: `pairwiseSummary` and `ageAdjustedCoxHeading` not blanked on skip paths.
- [ ] survival [MEDIUM, not run]: age-adjusted and age-time-scale Cox keep levels emptied by the strata filter.
- [ ] survivalcont [MEDIUM, not run]: "Recursive Optimal" re-searches the whole range after removing a
      0.1 SD band; decide to recurse within subgroups or rename the method.
- [ ] All analyses [MEDIUM, class]: user names in `setNote()` text (cut at " [") and in text cells (`<` plus a
      letter). Fixed at 8 survivalcont sites and 1 multisurvival cell; 225 `$setNote(` calls ship. A single
      wrapper would close the note half.
- [ ] 80 LOW and 15 INFO findings in the report's per-function sections (visible-but-empty results, a
      half-finished selection shown as an error, cleaned names in notices, month-scaled defaults, English
      outside the translator, unbound pass-through arguments).
- [ ] survivalcont: when day-first dates are read month-first, the refusal names swapped columns; the
      date-format hint is only in the warnings panel (raised by the test repair, not verified in the app).

## How the work is done (applies to every slice)

1. Grep the umbrella tests for the old behaviour before changing it (a test may pin the thing being fixed).
2. Write the regression test, run it, record the failure.
3. Fix in the umbrella `R/` or `jamovi/` source. Edit directly, not through `/fix-function`: that command
   appends `T` to `menuGroup`, and the mirror then refuses the analysis.
4. If a yaml changed: snapshot generated files, `jmvtools::prepare()`, diff what it wrote.
5. `Rscript --vanilla tools/mirror_to_submodule.R --module jsurvival [--regen] <paths>`; verify in the sibling.
6. New or reworded strings: `i18nUpdate()` in the sibling, Turkish with `po_set.py`, rebuild JSON.

One slice = one commit-sized change. Stop and re-plan if a slice's test shows the finding was wrong.

## Phase 1 — HIGH (three slices; land 1B, then 1C, then 1A — smallest and most isolated first)

### 1A. Text dates read as the wrong dates — survival, survivalcont, singlearm, multisurvival

Root cause: the four date blocks call the lubridate parser for `timetypedata` directly
(`R/survival.b.R:765`, `R/survivalcont.b.R:921`, `R/singlearm.b.R:1232`, `R/multisurvival.b.R:1457`).
`.parseDateText()` in `R/utils-dateshape.R:100` already refuses wrong-shaped text; `.dateParser()` already
accepts the seven `timetypedata` keys.

Measured today with the existing guard:

| Input, setting | Bare lubridate | `.parseDateText()` |
|---|---|---|
| `15/01/2020 14:30`, ymdhms | 2015-01-20 (wrong) | refused |
| `12/2018`, mdy | 2018-12-20 (wrong) | refused |
| `15/01/20`, ymd | 2015-01-20 (wrong) | 2015-01-20 (still wrong) |
| `2020-01-15 14:30:00`, ymdhms | correct | correct |

So the guard closes two of the three shapes; two-digit years need a notice of their own.

- [x] Test: the three inputs above, per analysis, assert no wrong time is produced silently (refused values
      counted in the existing "Unreadable dates" warning; two-digit years raise the new warning).
- [x] Replace the bare parser call with `.parseDateText(x, timetypedata)` in the four blocks. Refused values
      then reach `.countDateParseFailures()` and the existing warning with no new text.
- [x] Check the class each block gets back (Date for date-only, POSIXct UTC for ymdhms) feeds its
      `interval()` / `time_length()` code as before; one differential run per analysis on ISO dates must be
      identical to today.
- [x] Two-digit years: move `timeinterval`'s existing `.countTwoDigitYears()` (called at
      `R/timeinterval.b.R:876`) to a file-level helper in `R/utils-dateshape.R` and have it also return one
      raw-to-parsed example. Its rule is the right one: the year lubridate assigned does not appear in the
      value's own text. A plain "no four-digit token" rule is wrong (it misreads packed `20200115`). Each of
      the four analyses shows a strong warning that quotes the example ("15/01/20 was read as 2015-01-20"),
      because a general remark about the century pivot would not explain that reading.
- [x] Extend the "Unreadable dates" text: when values are refused for shape, say that DateTime Converter can
      standardise the column first.
- [x] singlearm (`:1253`) and multisurvival (`:1472`) stop on an entirely unreadable column before their
      parse-warning code. After the swap a whole column can be refused for shape, so that stop message must
      name the shape reason too.
- [x] Behaviour change to state in NEWS.md: values the old parser accepted and the guard refuses (month/year
      only, `HH:MM` under the seconds format, packed five- or six-digit year-inside strings) now exclude that
      patient with a warning, where before they produced a wrong time.
- [x] Per-block differences to respect: survivalcont wraps parsing in `tryCatch`; singlearm also accepts
      native Date/POSIXt input (`:1206`), which must not go through the text guard.
- [x] Not in this slice: collapsing the four blocks into one helper. They differ in how they report
      (notice panel vs `reject()`), and the smallest safe change is the one-line parser swap in each.

### 1B. outcomeorganizer multi-state panel shows n = 0 four times

- [x] Test: multi-state run with known counts; assert the four n in `eventRecodeInfo`.
- [x] `R/outcomeorganizer.b.R:2141`: count `mydata[["myoutcome"]]`, not `mydata`. Keep the fixed levels 0-3
      so an absent state still prints 0; do not reuse the sparse `outcome_counts` from the caller. The test
      uses counts 2, 1, 3, 0 plus a missing value.
- [x] While there (same panel, report finding 3): for time to progression, name the recurrence variable in the
      copy-ready text (`:2341`) and the zero-event panel (`:2137`).

### 1C. survival spline curve built on the wrong knots under stratification

- [x] Test: splines + stratified Cox + a stratum with missing values; assert the plotted hazard ratio at a
      grid point equals `predict()` from the fitted model.
- [x] `R/survival.b.R:5800`: take `rcs_values` after the stratum filter at `:5825`, and move both guards
      (all-missing and unique-values, `:5801-5814`) and the empty-level drop (`:5798`) after it as well.
- [ ] Safer form if cheap: read knots and boundary knots from the fitted model's term instead of rebuilding
      them, so the two can never diverge again.
- [x] Add `stratified_cox` and `strata_variable` to the `clearWith` lists of `rcsTestTable`, `rcsPlot` and
      `rcsInterpretation` in `jamovi/survival.r.yaml` (checked: all three lack both), so the spline results
      are not left stale when stratification is toggled.
- [x] Make the test discriminating: give the rows with a missing stratum extreme predictor values, and compare
      range, median, hazard ratio and interval against a run on data with those rows removed beforehand.

## Phase 2 — MEDIUM, one slice per analysis

### survival
- [x] 3: median table restricted-mean columns. Decision D3 below.
- [x] 4: gate the parametric model on the same 10-event rule as the other model paths (`:1400`), or reword
      the warning at `:1195` to say what is still shown. Gate is recommended.
- [x] 5: name the calibration model's covariates in its note (`:5429`); add `rcs_analysis`, `age_adjustment`,
      `age_variable`, `stratified_cox`, `strata_variable` to the calibration `clearWith` lists
      (`jamovi/survival.r.yaml:1798`).
- [x] 11 (LOW, one line): weighted log-rank p from `sd_result$pvalue`, not a recomputed df (`:3187`).

### survivalcont
- [x] 2: rewrite the two sentences that say no adjusted p is reported (`:4921`, `:4943`).
- [x] 3: stop rounding the RMST horizon in the narrative (`:4313`, `:4325`; same change `survival` got) and the
      medians in the multi-cut table and summary (`:3898`, `:2419`).
- [x] 10 (LOW, real logic error): keep the method key in English and translate only at display
      (`:3563`, `:3855`, `:4080`, `:3288`).

### multisurvival
- [x] 2: "Analysis complete" shows raw HTML with explanations on. Pass the explanation as trusted markup or
      write it to its own panel (`:2238`, `:503`).
- [x] 4: add the landmark disclosure to the Fine-Gray branch (`:6260`).
- [x] 6: Kaplan-Meier `legend = 'none'` (`:4488`). Render once first to confirm the curves really are
      unlabelled; then show the legend.
- [x] 5: caption the risk-group plot's p as apparent, or drop the p there (`:4929`).
- [x] 7: "strongest predictor". Decision D5 below.
- [x] 3: write the three failure reasons to a place that is visible with summaries off (table note).

### datetimeconverter
- [x] 1: close the gap between the two serial-range tests (`:798`, `:835`); correct the comment.
- [x] 2: when a text format is overridden by the Excel reading, say so (`:2143`) and fix the option
      description (`jamovi/datetimeconverter.a.yaml:104`).
- [x] 3: mask large positive missing codes the way negative ones are masked, or report "N values too large to
      be serial dates" (`:773`). Confirm the reader's inferred step by running it first.
- [x] 4: append the active caveat to the copy-ready sentence, or withhold it as the grade is withheld (`:1465`).

### oddsratio
- [x] 1: pre-check for `:` in explanatory factor levels and reject with advice that works in jamovi
      (`.prepareOddsDesign`, `:759`). Reproduced today.
- [x] 2: see Phase 3, shared `<` fix.

### lassocox
- [x] 1: show collected warnings when the run ends in a refusal (`on.exit` flush of `warn_env`, `:214`).
- [x] 2: Decision D4 below.

### timeinterval
- [x] 1: count non-missing values that failed to parse separately from missing ones and say so in the summary
      and the quality text (`:514`, `:739`, `:2213`).

### outcomeorganizer
- [x] 2: Decision D2 below.

## Phase 3 — shared LOW classes (one slice each; each fixes several analyses)

- [x] `<` plus a letter in table cells: neutralise once in `.populateSurvivalTable()`
      (`R/utils-survival-tables.R:11`), reusing the rule at `R/utils-eventindicator.R:487`; apply the same
      helper at the direct `addRow()` sites in survivalcont and outcomeorganizer. Observe one case in jamovi
      first; this class is "likely", not seen.
- [x] Month-scaled defaults: one unit-aware default for `endplot`/`byplot` and "12, 36, 60" in the four
      survival analyses, following survivalcont's `:5285`.
- [x] Static panels (glossary, explanations, about) filled in `.init()` so they are never visible-but-empty:
      datetimeconverter, outcomeorganizer, oddsratio, timeinterval.
- [ ] Cleaned column names: route the secondary tables and notices through `.displayNames()` in
      multisurvival, survival, survivalcont.
- [x] Multi-event with no level assigned: let the shared helper's specific message through in singlearm
      (`:959`) and survivalcont (`:1087`).
- [x] singlearm 2, 3, 4: the always-true tail condition (`:2104`), the "are retained" wording (`:1332`), the
      dropped interval in the copy-ready summary (`:4583`).
- [ ] Untranslated fragments: wrap the sites the report lists per analysis, then extend
      `check_untranslated_prose` to short labels spliced between translated parts. A pseudo-translation run is
      the acceptance test.
- [ ] Remaining per-analysis LOW items: file as TODO rows here after Phase 2; do not batch them into fixes.

## Phase 4 — release

- [x] Turkish for every new or reworded string; `NEWS.md` bullets in plain language.
- [x] Full verification block from the acceptance criteria.
- [ ] Re-run the audit on the changed analyses.

## Decisions for the maintainer (recommended default first; work proceeds on the default unless told otherwise)

- **D1 version.** `v1.1.5` is already tagged in jsurvival. Recommended: keep adding under 1.1.5 while
  unpublished work is pending, and bump to 1.1.6 at release. Affects only `NEWS.md` headings.
- **D2 outcomeorganizer interval-censoring options** change no result. Recommended: reword the option text to
  say it checks the two columns and exports nothing. Alternative: remove the three options, which breaks
  saved `.omv` files and the R wrapper's arguments.
- **D3 survival median-table `rmean` columns.** Recommended: title them "Restricted mean" and "SE", and add a
  note naming the horizon (longest follow-up over all groups). Alternative: drop the columns, since the RMST
  table covers the statistic without extrapolating; that changes default output.
- **D4 lassocox minimum of 3 censored patients.** Recommended: keep the limit, reword the one-level message so
  it no longer talks about competing events. Alternative: event-only fold stratification so complete
  follow-up cohorts can run; larger change, needs its own validation.
- **D5 multisurvival "strongest predictor".** Recommended: delete the sentence; a ranking that depends on
  measurement units cannot be made right by wording. Alternative: rank by Wald z and say so.
- **D6 date-time formats.** After 1A, day-first date-time text is refused with a pointer to DateTime
  Converter. Recommended: leave it there. Alternative: add `dmyhms` and `mdyhms` to `timetypedata` in four
  `.a.yaml` files (regenerates four `.h.R`).

## Working notes

- Audited tree: jsurvival `450fb61` plus uncommitted changes; umbrella `18bc80d34` plus uncommitted changes.
  Nothing from this plan is committed.
- Evidence levels in the report: 5 findings reproduced by running, 18 confirmed by re-reading, the rest one
  reader's trace. Treat a "traced" or "likely" finding as a hypothesis: its test comes first.
- Refuted, do not re-raise: stale Cox narrative beside Fine-Gray (cleared by `clearWith`); day-first
  four-digit-year dates under ymd (they return missing and are reported); missing Turkish for the
  "no complete records" message (present, wrapped across lines).
- The readers never ran jamovi. Phase 3's `<` class and multisurvival 6 need one look in the app or a render.
- Codex reviewed slices 1A-1C read-only (2026-11-23) and confirmed all three root causes. Its additions are
  folded in above: the landing order, the two-digit-year rule, the early stops in singlearm and multisurvival,
  the behaviour change for previously accepted values, and the spline `clearWith` gap (which I checked in the
  yaml). It also confirmed `.parseDateText()` returns the same classes the four blocks handle today.
- D6 detail from the same review: `dmyhms`/`mdyhms` would still not read `HH:MM` without seconds; that needs
  the `_hm` formats too, which is one more reason to leave D6 on its default.

# meddecide 1.1.3 pre-release review — fixes applied, follow-ups (2026-11-07; uncommitted)

Scope: delta 403e034..45e7bc8 (~4,100 changed lines in 15 analyses), 4 oracle reviewers + 1 docs reviewer.
No S1. Fixed: S2 decision narrative vs Youden notice (`.youdenRunCI`, band "indistinct"); S2 agreement
positive-category matching under the default path; S3 wording in decision (LR reason, NPV "100.0%"),
decisioncalculator, sequentialtests, agreement (Wilson n, PSA verdict, Gwet SE 0), psychopdaROC (DeLong note
for AUC < 0.5, matrix note erased by .clearTables, Inf matrix, empty subgroup scaffold), decisioncurve
(pointwise band), lassologistic (collinearity), decisioncompare (box names, empty class). Regression file:
`tests/testthat/test-meddecide-release-review-2026-11-07.R` (each block fails on HEAD). Turkish for 22 new
msgids appended to the umbrella tr.po (catalog lags; do not i18nUpdate the umbrella).

- [ ] User decision: AGPL `pander` ships transitively via `epiR` (decision, decisioncalculator,
      decisioncompare call only `epiR::epi.tests`). Ask the jamovi team, or replace epi.tests with
      `binom.test` (identical Clopper-Pearson) + the existing log-LR helpers and drop epiR.
- [ ] agreement S4: "Hierarchical kappa" without a cluster variable raises five identical WARNINGs
      (`.hierarchicalBlankNote`), incl. tables not requested; one notice would do.
- [ ] agreement S4 (UNVERIFIED in GUI): sample-size table integer rows print 74.00 / 2.00; metric row puts ""
      into a number column.
- [ ] psychopdaROC S4: `metric`/`break_ties` stay enabled for oc_youden_kernel/normal (no effect on the cut);
      `missed_target_` note key uses make.names (A B vs A.B collide).
- [ ] enhancedROC S4: min Se/Sp enabled when Youden optimization is off (WARNING already discloses);
      normalized pAUC blank below the diagonal with only an R warning; "Unit of observation" default shown
      without "(default setting)"; preset labels in notices differ from the option titles.
- [ ] decisioncompare S4: originalCrossTab drops missing test results silently (useNA or footnote);
      diffTable rows for a non-computable pair are empty with no text; cTable columns "Gold Positive/Negative"
      do not name the levels.
- [ ] decisioncurve S4: benefit range touching the analysed window edge is not flagged; "analysed"/"analyzed"
      mixed in notices.  lassologistic S4: "Events per variable" label when non-events are the smaller class.
- [ ] Turkish coverage: 6,382 of ~7,900 msgids translated (81%); English fallback for the rest.
- [ ] R wrapper: `agreement(data = df, vars = v)` with `v` a character vector in a variable fails with
      "invalid 'row.names' length" (generic wrapper NSE; literal c(...) works). Not traced.

# meddecide 1.1.1 independent review — fixes applied, follow-ups (2026-10-21; uncommitted)

Done: S1 psychopdaROC NRI/IDI; S2 zero-cell rule (shared `R/utils-diagnostic-ratios.R`, 4 analyses),
enhancedROC constant model, decision negative-level auto-fill, decisioncompare best test, nogoldstandard
penalized-EM dependence check; stale Html notices; kappaSizeCI stale n; S3 wording fixes; Turkish for 124 new
msgids. Verified: full suite vs HEAD baseline (0 new failures, 5 fixed), release gate 0 blocking, installed
smoke PASS, engine harness on the installed build (NRI -0.561 = oracle; LR+ 0; 100/100 lifecycle; 46/46 redraw).
Reports: `development-ideas/*-independent-review-2026-10-21.md`, `independent-review-2026-10-21-summary.md`.

Follow-ups (not fixed in this release):
- [x] Audit scripts updated to today's deliberate fixes (rows marked `# updated 2026-10-21`) and all 16 re-run against
      the fixed sibling: 13 FAIL rows remain, all known unfixed findings or disclosed limitations; none a regression.
- [x] Zero-ratio interval decided and implemented: an exact-0 LR/DOR shows [0, U], U = upper limit of the same
      log-scale interval on the 0.5-corrected table (`.diagZeroRatioUpper()`, R/utils-diagnostic-ratios.R), identical in
      decision, decisioncalculator and decisioncombine (hand oracle |diff| = 0). Audit F02C 0.882 -> 0.925 (PASS).
      Revert by restoring the blank: the helper is the only source of U.
- [x] decisioncurve audit N11 now checks that every null-predictor "range of benefit" carries the in-sample qualifier
      (the fix discloses rather than suppresses); the share shown (0.577) is still recorded.
- [ ] decision S4 not assigned: comparator small-sample guard (D5), discordant table truncation (D6),
      half-even vs half-up rounding (D8), TP*TN integer overflow at n = 1e5 (D9).
- [ ] agreement AR-04: `exct` option description (audit row E03).
- [ ] psychopdaROC defaults (break_ties = mean, linear fixed-sensitivity) stay; now disclosed. Decide.
- [ ] sequentialtests: conditional-dependence input (epiR is already imported); decisioncurve: external
      prevalence input for case-control samples. Both are disclosed limitations, not bugs.
- [x] enhancedROC prevalence columns: the client formats `zto` with toFixed(3), so 0.0004 showed "0.000" (read from
      quill-*.js). `format: zto` removed from imbalanceMetrics/clinicalApplicationMetrics prevalence: default
      significant figures show 0.000400.
- [ ] jsurvival `R/survival.b.R:280-286` blanks Html panels with "" before reject (same pattern as
      decisioncurve, fixed here): the client skips "", so old results stay greyed under the error.
- [x] GUI-substitute checks: no new Html or note markup outside jamovi's allowed subset (30 added notes are plain text);
      theme_safe_html.py 0 hits; all plots export to PDF and SVG from a reopened state without errors or glyph
      warnings; Turkish rendering and reopening of pre-fix states verified in the engine. Dark theme checked
      visually: 11 live Html panels from the installed build (incl. today's new notices) screenshotted in headless
      Chrome on a dark pane (light inherited text, as jamovi's dark theme does) - all legible, translucent tints.
- [ ] epiR -> pander (AGPL-3 or OSL-3.0): library-policy question for the jamovi team (gate advisory).
- [x] Plot text checked by exporting every plot to PDF at default and 3x width (words missing at default = clipped):
      5 plots clipped text (cotest Fagan caption hid "not for clinical use"; decisioncurve relative-utility and
      standardized-NB captions; enhancedROC clinical-utility legend and CROC caption) - all wrapped/stacked. The cotest
      em dash renders correctly in PNG/PDF (the mbcsToSbcs warning is harmless).
- [x] NEWS.md: meddecide 1.0.9 + 1.0.81 backfill; OncoPath 1.0.9; ClinicoPathDescriptives, jjstatsplot,
      jsurvival 1.0.82.03 + 1.0.81; umbrella gap sections; `**Bold.**Text` rendering fixed in all six files.
- [x] `chisqposttest`: "Always Fisher's exact" drives every gate and sentence (`chiSqTest$omnibus_p`); new
      `test-chisqposttest-fisher-omnibus-consistency.R` (red first, 10+ failures on the old code).
- [x] `decision`, `decisioncombine`: `allowNone` on the four positive Levels, INFO pending state with counts;
      new `test-decision-pending-positive-level.R` (91/245 red before, 245/245 after); Turkish for 9 new msgids.
- [x] `survival`, `singlearm`: `SurvivalT` -> `Survival` (gate: no new shipped hit; Title-Case WARN fixed;
      `--dry-run jsurvival` plans 0 deletes).
- [x] Direct `$deleteRows()` -> `.deleteTableRows()` in waterfall, mixedcox, agreementintro (guard test green).
- [x] `agreement.u.yaml` nBoot enable rule bracketed; jjbarstats/jjpiestats seed help corrected.
- [x] Stale pins: agreementintro catalogue (groups/versions), waterfall all-missing test now expects the reject.
- [x] Same GUI-only defect class (shipped jsurvival): `allowNone` on lassocox `outcomeLevel`/`censorLevel`,
      oddsratio `outcomeLevel`/`predictorLevel`, outcomeorganizer `outcomeLevel`/`recurrenceLevel`, survivalcont
      `outcomeLevel`. Every backend already handled NULL (shared coder asks for the level; lassocox censored =
      other value; oddsratio waits / flags auto-detection), so only the schema changed. New
      `test-jsurvival-level-allownone.R` (7 schema failures red first).
- [x] User decision: wait for selection. `venn` var1true..var7true and `agepyramid` female/male got `allowNone`
      plus a waiting state (agepyramid's label/order/partial guessing removed; single-gender cohort still runs);
      oddsratio's empty Predictor Positive Level makes the diagnostic metrics wait (auto-detection removed).
      Tests: test-venn-pending-true-level.R, test-agepyramid-pending-gender-levels.R,
      test-oddsratio-pending-predictor-level.R (each red first). Remaining shipped Levels without `allowNone`
      are cosmetic (lollipop highlight, vartree percvarLevel) or negatives whose collision with the positive is
      already an error (decision goldNegative/testNegative).
- [x] `swimmerplot` was `OncoPathT` in the working tree during another session's work; 3ae261013 committed it
      back as `OncoPath`. That commit postdates OncoPath 1.0.9, so the sibling needs a regeneration to carry it.
- [ ] User: regenerate meddecide (decision, decisioncombine), OncoPath (waterfall) and the other siblings to carry
      these fixes; meddecide/OncoPath 1.0.9 NEWS then need a line each. Edit the v1.0.81 GitHub release bodies
      if wanted (they still read "Release 1.0.81.").

# meddecide 1.0.9 — R CMD check: 1 ERROR (5 audit-test failures), 2 NOTEs (2026-10-17; fixed, uncommitted)

Cause: the sibling's `test-meddecide-library-audit.R` was the 2026-10-01 copy (audit tests never sync); a bare
`combn` and four aes() columns in top-level helpers; `MASS` declared with no call. Acceptance: R CMD check 0/0/0 on
the sibling, and the suite green in the installed AND the source-tree context (the sibling's CI runs the latter).

- [x] Mirror the umbrella audit test (`tools/mirror_to_submodule.R --module meddecide ...`): 5 failures -> 0.
- [x] `R/nogoldstandard-mixture.R`: `utils::combn`.
- [x] `R/utils-diagnostic-comparator.R`: `.data$` in the three aes() calls and a file-local `@importFrom rlang .data`
      (not `globalVariables()`, which is package-wide and ships with `R/utils.R` to every module).
- [x] `MASS` declared where it is used: `@importFrom MASS fitdistr` and a `requireNamespace("MASS")` on the
      `fitdistr` path in `R/psychopdaROC.b.R`; one test runs that smoother. Its old use, `MASS::ginv`, left on
      2026-10-10; the parked clinicalscore's `MASS::polr` is a second reason to keep it.
- [x] Pre-existing, source tree only (hidden on CI while two analyses were absent): `tibble` left the sibling's
      Imports with its stale `rownames_to_column` tag.
- [x] Verify: R CMD check 0 errors / 0 warnings / 0 notes; installed suite 27 tests, FAIL 0, 86 passed, 15 named
      skips; source-tree suite 27 tests, FAIL 0, 118 passed; release gate `Imports: 30 checked, 0 unused`, 0
      blocking; comparator plots build identical to HEAD (heatmap, radar, bar); `fitdistr` reaches
      `MASS::fitdistr` (traced) and the new assertion fails on NULL.
- [ ] User: commit both repos. Umbrella: NAMESPACE, R/psychopdaROC.b.R, R/nogoldstandard-mixture.R,
      R/utils-diagnostic-comparator.R, the audit test, CHANGELOG.md, TODO.md. Sibling: DESCRIPTION, NAMESPACE,
      R/zzz_imports.R, the same three R files, the audit test. A later `_updateModules.R` run reproduces the
      sibling's R files and NAMESPACE from the umbrella.
- [ ] User, before pushing meddecide: `48e04a0` deleted `inst/i18n/en.json` and `tr.json` (prepare() empties that
      folder; `560a661` had refreshed them). R-side installs then lose Turkish silently (jmvcore falls back to
      English); jamovi's .jmo build regenerates them. Restore: `git -C ../meddecide restore --source=48e04a0~1 --
      inst/i18n/en.json inst/i18n/tr.json`, or `Rscript --vanilla tools/i18n_rebuild_json.R ../meddecide`.
- [x] User, before releasing 1.0.9: the sibling NEWS.md has no 1.0.9 heading (newest 1.0.83.03), so the release body
      would be the placeholder (release gate WARN). DONE 2026-10-18: `# meddecide 1.0.9 (2026-10-17)` written (gate
      NEWS check passes); OncoPath 1.0.9 likewise. And `1.0.9` sorts below the published pre-releases v1.0.81 and
      v1.0.52 (R and jamovi compare 9 < 81); it is above v1.0.6, the Latest release.
- [x] Known, not changed: the "empty test" skip is the sibling's `test-decision.R`, disabled on purpose
      (`if (FALSE)`); its file-level `context()` is what testthat counts. The test WARN is pROC built under R 4.6.1
      (session R 4.6.0).
- [ ] Follow-up (psychopdaROC, from the review): every smoothing failure is swallowed silently (`try(silent = TRUE)`,
      no notice; enhancedROC shows one); the binormal/density tests in `test-psychopdaROC-advanced.R` omit
      `run = TRUE`, so they stop at the Run gate and never smooth; smoothing runs with `plotROC` off, though the plot
      is its only consumer; `- MASS` is an analysis-level ref printed on every output for a non-default plot option
      (an item ref on `plotROC` fits); the meta-analysis forest generator/renderer (b.R ~6617/~6669) has no caller.
- [ ] Follow-up (tooling): nothing syncs `test-<module>-library-audit.R`; a `--dry-run` line when the umbrella copy
      differs from a sibling's would have flagged each divergence since early October.
- [ ] Follow-up (low): the audit test's printf-conversion scan dropped the space flag (2026-10-16), so a real `% .2f`
      in a msgid would pass; none exists today. Five bare `combn()` calls in meddecide R6 bodies resolve through
      the attached utils; `utils::` would harden them.

# kappaSizeFixedN — `/fix-function --apply` (2026-10-17, after the release review and security audit; in progress)

Baseline (HEAD 080825f91): suites 19 + 324 + 206 pass, 1 error (release-review "a raters value the option check
rejected..."); gate identical with kappaSizeFixedN counted as shipped; 600 random + 240 extreme designs, 0 errors,
slowest 0.40 s. Codex (static: its sandbox could not start R) confirmed A and B and raised five more; each re-run in R.
Acceptance: each fix has a test that fails without it; suites green; zzz/agreementintro failures as baseline only.

- [ ] F1 (test): `crafted_fn()` builds without `data`, so jmvcore's `run()` calls `readDataset()` (set only by jamovi's
      engine) and dies with "attempt to apply non-function" before `.run()`: the raters backstop was never exercised.
- [ ] F2 (test): validation C23 compares two empty strings - `showExplanations` is off by default, so both
      Study Explanations are "". Turn it on and assert a number before comparing.
- [ ] F3 (i18n): "Number of raters must be 2, 3, 4, 5, or 6." is in no catalog (`i18nUpdate()` on a scratch copy
      adds exactly this entry, 0 other churn). Turkish; a test of every backend `.()` msgid against tr.po.
- [ ] F4 (backstop): the n check accepts 82.5 on the R-caller path - prints "82 subjects" beside the bound for 82.5
      (0.399; 82 gives 0.398) although its own message says "whole number".
- [ ] F5 (wording): with the Summary on, Methodology says kappaSize "can report a value up to about 0.001 lower" when
      its walk stepped past the model floor (props .02, 2 raters, kappa0 .01, n 11, alpha .001: -23.78 vs -0.020) or
      could not run at all. Say it only when kappaSize returned a valid figure.
- [ ] F6 (wording): the planning caveat conditions on kappa0 alone; the bound also assumes the anticipated proportions
      (Codex: two observed tables with kappa 0.6, n 250 give 0.511 at prevalence .5 and 0.489 at .2).
- [ ] F7 (message): a prevalence <= 1e-10 is rejected with "the chi-square does not reach its critical value inside
      the range the model allows" - false (the root exists; the bracket offsets cannot resolve it), and the comment
      called it unreachable from the interface.
- [ ] Verify: suites, zzz + agreementintro vs baseline, `i18nUpdate()` churn + `msgfmt -c`, sweeps re-run.
- [x] Not changed: on the same R-caller path kappa0 outside 0.01-0.99 (but inside (0, 1)) and n above 1e6 compute
      valid numbers, so only the comment that called them backstops of the compiled bounds was corrected.
- [ ] OOS (kappaSizeCI, R-caller path only): no raters backstop. `raters = "7"` set on the option object, then
      `init(noThrow = TRUE)` + `run(noThrow = TRUE)`, ends `complete` with a sample size for 7 raters; "1000" reaches
      kappaSize's "Sorry, this function is designed for between 2 to 6 raters." kappaSizePower shows that vendor
      string for both. jamovi's engine never runs after a failed init, so this is defense in depth; the clause and
      msgid are kappaSizeFixedN's `.validateInputs()` ones (build the test analysis with `data = data.frame()`).
- [ ] OOS (kappaSizeCI): its caveat "The sample size delivers the stated limits only if the study observes the
      anticipated kappa." also assumes the anticipated proportions (F6 above).
- [ ] User: kappaSizeFixedN is still `PowerT`; move it back to `Power`, then `prepare()` and `_updateModules.R`.

# kappaSizeFixedN — `/release-review-function` (2026-10-17; verdict: ready after the user's steps, no code changed)

- [x] Tests 528/528 (19 + 206 + 303), 0 skip; rendering contract 6/6; file naming 7/7; release gate 0 blocking;
      state guards, duplicate u.yaml names, theme-safe HTML, entities, setVisible/warning/set.seed, padded `.()`,
      format tokens: 0 hits; `msgfmt -c tr.po` clean; `.h.R` carries showExplanations/showSummary and the new title.
- [x] Independent oracle (scratchpad, model definitions: ADK mixture for binary, Dirichlet-multinomial via lgamma
      for 3-5 categories; own profile-likelihood restricted ML): 120 random designs (K 2-5, R 2-6, n 11-5000,
      alpha .01-.20), 120/120 shown bound within the display contract of min(fixed, RML); text1 == Study
      Explanation 120/120; RML governed in 77 (up to 0.018 lower); kappaSize's walk 0.000024-0.000994 below the
      fixed root; "exceeds chance" with n*min(p) < 2: 0.
- [ ] User: `PowerT` -> `Power`, `prepare()`, then `_updateModules.R` - while parked the updater DELETES the
      meddecide copy (which still carries the old title and none of today's fixes).
- [ ] Not verified: jamovi app (Html blocks, Additional Output CollapseBox, toggles off/on/off, `.omv` reopen);
      `render_ui.sh` is blind here (events.js).
- [ ] The `.fmtN` Turkish grouping follow-up below now applies to kappaSizeFixedN too (F4 copied it).

# kappaSizeFixedN — apply the `/review-function` action items (2026-10-17; done, uncommitted)

Scope: F1, F2, F3, F4 and the IR-kappaSizeCI-02 carry-over below. Not in scope: F5 (consolidation), shipping to
meddecide, moving `PowerT` back to `Power` (the user's). Plan cross-checked with Codex before coding; adopted its
three refinements (drop the whole exclusion statement under sparsity, "cannot support a dependable conclusion"
rather than impossibility and for 3-5 categories too, Wald and Cohen caveats always visible).

- [x] F1a: under the sparse rule the amber block no longer claims exclusion or "exceeds chance" (new msgid).
- [x] F1b: red "Too few expected subjects in the rarest category." when n * min(p) < 1, any outcome, any bound;
      the amber block and the Rare category block are not repeated under it.
- [x] F1c: kappaSizeCI's "Rare category." block (same msgid, already translated) for a category under 5%; Byrt1993
      in refs.
- [x] F2: `showExplanations` / `showSummary` (Bool, default false, "Additional Output" CollapseBox). Methodology
      Html stays visible: planning expectation, GOF-vs-Wald, re-estimation failure, Cohen equivalence, kappa0 meaning
      always; method detail with showExplanations; Summary-panel cross-references with showSummary. The engine runs
      only with showSummary (proved with a mocked `kappaSize::FixedNBinary`). Builder defaults show everything.
- [x] F3: title "Lowest Expected Kappa for a Fixed Sample Size" (a/r/u yaml, roxygen, 0000.yaml via prepare,
      `R/agreementintro-rules.R`, 4 vignettes); text_summary "Summary by the published formula (kappaSize)".
- [x] F4: text1 "...expected one-sided 95% lower limit..."; N via `.fmtN` (as kappaSizeCI); no Greek kappa left in
      `R/kappaSizeFixedN.b.R`. The old combined rounding / kappaSize-search msgid split in two (second part only with
      the Summary).
- [x] IR-kappaSizeCI-02 sentence, binary 3+ raters, with the method detail (beta-binomial bound >= shown in 180/180).
- [x] Turkish: 13 new msgids filled; `i18nUpdate()` x2; vs HEAD 4 superseded msgids gone, 0 translations changed;
      `msgfmt -c` clean.

Results / verification:
- Tests: test-kappaSizeFixedN 19/19, -validation 206/206, -release-review 303/303 (7 new blocks), kappasizepower
  159/159, kappasizeci 558/558. Each new block fails against HEAD on its own assertions (run in an extracted HEAD
  tree with the toggles removed from the helper; the IR-02 block fails only on the sentence, its oracle passes on
  HEAD as expected). test-agreementintro: 3 failures, the menuGroup mismatches from the T-routing (agreement,
  kappaSizePower, kappaSizeFixedN); HEAD fails 4 there (the same 3 plus one more), none added.
- Rare-finding sweep (180 binary designs): designs under 2 expected positives that claim chance is excluded,
  117 -> 0.
- `prepare()` exit 0, only this `.h.R` and its 0000.yaml entry changed; `document()` exit 0, only the two Rd files;
  NAMESPACE unchanged. Release gate 0 blocking, output identical except the msgid count. lintr 0 bug-linter hits;
  no non-ASCII, no padded or split `.()`.
- Not run: the jamovi app (Html rendering of the new blocks, the CollapseBox, toggle on/off/on).
- [ ] User: `PowerT` -> `Power`, then `prepare()` and `_updateModules.R` (meddecide).
- [ ] Follow-up (F5, trio): `.fmtN` is now a 2nd copy; fold the shared formatters into `R/utils-kappasize.R`.
- [ ] Follow-up (kappaSizeCI): `.fmtN` groups with "," in every locale; in Turkish "1,000" reads as 1.0.

# kappaSizeFixedN — `/review-function` (2026-10-17; review only, nothing applied)

- [ ] F1 (clinical): the amber sentence "These subjects can therefore show that agreement exceeds chance"
      (0 < bound < 0.40) is printed in 117 of 180 binary rare-finding designs (p .02/.05/.10, 2-6 raters,
      kappa0 .4/.6/.8, n 11/20/30/50, alpha .05) in which the study expects fewer than 2 positive subjects
      (n*p 0.22-1.5). The red "cannot demonstrate agreement" fired in 3 of them, all with two raters. Cause: the
      binary model floor -p^(R-1)/(1-p^(R-1)) is ~0 for a rare finding with 3+ raters (p .02, 6 raters: -3.2e-9),
      so the bound cannot fall meaningfully below 0 at any n and the `bound <= 0` gate cannot be reached. Every affected
      design also shows Sparse categories (and Small sample when n < 25), so the panel contradicts itself rather than
      staying silent. Fix: drop or qualify the chance-exclusion clause when the sparse rule fires, and port kappaSizeCI's
      "Rare category" block (min prop < 0.05, expected subjects per rater); consider red when n*min(p) < 1.
      Repro: p 0.05, 3 raters, kappa0 0.6, n 30 (1.5 expected positives) -> bound 0.165, amber
      "can therefore show that agreement exceeds chance" beside Sparse categories.
- [ ] F2 (UX, sibling parity): Summary (the kappaSize printout), Study Explanation and Methodology are always shown.
      kappaSizeCI gates them with `showExplanations` / `showSummary` (default false, "Additional Output" CollapseBox),
      and skips the engine when the Summary is off. Do the same here (yaml change: needs the user's approval).
- [ ] F3 (UX): `text_summary` is titled "Summary" but holds kappaSize's raw printout (kappaSizePower: "Summary by the
      published formula (kappaSize)"). The analysis title "Lowest Expected Value for a fixed sample size" does not
      name kappa and mixes casing; "Lowest Expected Kappa for a Fixed Sample Size"? (rename shows in the menu: user's call)
- [ ] F4 (UX, minor): text1 omits the confidence level ("one-sided 95%"); N is printed without thousands separators
      ("1000000"); "kappa" everywhere except one Methodology sentence that uses the kappa symbol.
- [ ] F5 (maintainability): `.fmtCount` (3 copies), `.parseProps` / `.wrap` / `.reestimationApplies` (2 each) across
      the trio; fold into `R/utils-kappasize.R` with the `.rmlBound` / `.rmlSlopes` consolidation listed below.
- [x] Verified, no change: 3 test files 460/460 expectations, 0 skip; scoped lintr 0 bug-linter hits (15 style);
      hygiene greps clean; release gate output identical with kappaSizeFixedN counted as shipped; tr.po holds all 51
      msgids with matching placeholders; `.h.R` in sync; kappaSize's 0.001 walk always terminates for n >= 11 (its
      statistic tends to -n, beyond every critical value <= 9.55); full run <= 0.5 s over 53 typical/extreme designs.

# kappaSizeFixedN — `/check-function-full` + `/fix-function --apply` (2026-10-17; applied, uncommitted)

Audit: 6/6 options effective, 4/4 outputs populated, 0 grep-gate hits; binary two-rater bound = independent
Donner-Eliasziw oracle in 72/72 designs. Fixes below; results at the end of the list.

- [x] i18n: all 51 `.()` msgids of `R/kappaSizeFixedN.b.R` are now in `catalog.pot`/`tr.po` with Turkish (24 filled:
      19 new + 5 that were empty, among them the shared "Methodology" title). `i18nUpdate()` run twice; vs the session
      snapshot 0 entries lost and 0 existing translations changed module-wide; `msgfmt -c` clean. `PowerT` (menuGroup)
      left untranslated on purpose.
- [x] IR-03: `.rmlFitter()` (shared by `.rmlBound()` and `.liftable()`): fit over the proportions the model allows at
      rho (p = t + (1 - K t) softmax), `nlminb` with restarts instead of BFGS, two cold starts instead of a warm start
      (the warm start made the statistic depend on evaluation order, so uniroot saw no sign change), and the step loop
      halves on a step with no fit. Extreme sweep (160): 18/18 former failures resolved, 0 "could not be re-estimated",
      every changed row agrees with an independent multi-start oracle, all changed rows carry the Sparse block; random
      grid (120): 120/120 unchanged; slowest run 0.34 s (was 4.7 s).
- [x] IR-04: `.liftable()` decides the amber remedy: tests 0.40 against the REPORTED bound (fixed and re-estimated) for
      the current rater count up to 6 at n 1e6, alpha 0.20 (limits pinned to `.a.yaml` by a test). New msgid when out of
      reach for kappa0 > 0.40; kappa0 <= 0.40 keeps its own sentence.
- [x] UX: Methodology is its own Html item (`methodology`) at the foot; `notices` carries the red/amber blocks only.
      `notices` gets `<div></div>` when empty: the jamovi client renders an Html element only when content != "",
      so "" leaves the previous run's warnings on screen.
- [x] UX: the Summary-panel cross-reference is shown only when kappaSize printed its cell-count line (reworded msgid).
- [x] Cleanup: `.buildNotices()` takes `kappa0`/`liftable` as arguments; `.buildMethodology()` uses
      `.reestimationApplies()`; one `.block()` helper for the three panel styles.
- [x] Not changed: the props label "Proportions (comma-separated, sum to 1)" is shared by all three kappaSize
      analyses with its Turkish; it is not wrong for anyone who follows it, and the help text gives the full grammar.
- [x] Stale entries ticked below: the events.js `.validateProportions()` comment, the `.fmtCount()` "below 5"
      contradiction, kappaSizePower VAL-09 for this analysis (the restricted-ML bound, VAL-03).
- [x] Tests: 7 new blocks in `test-kappasizefixedn-release-review.R` (each fails on the pre-session backend except the
      static `.liftable()` limit pin); methodology assertions moved from `notices` to `methodology`; C16's floor
      invariant now uses the equal-proportion floor once proportions are re-estimated (oracle -0.03670 / -0.06190).
      62 tests / 460 expectations pass, 0 skip, against the sourced working tree. `prepare()` clean (only this
      `.h.R`), `document()` wrote only this `.Rd`, NAMESPACE unchanged.
- [ ] Follow-up (all analyses): any warnings-only Html set to `""` after a run keeps showing the previous run's
      content in the jamovi client (`resultsview-*.js` Html `render()`: `e.content!==""&&(...)`). Grep for
      `setContent("")` outside the start-of-run blanking.
- [ ] Follow-up (kappaSizeCI, kappaSizePower): move their Methodology out of the top Notes panel the same way.
- [ ] User: kappaSizeFixedN is `PowerT`; move it back to `Power` after testing, then `prepare()` and `_updateModules.R`.

# kappaSizeFixedN — `/independent-reviewer` follow-ups (2026-10-16; audit only, nothing applied)

Report: `development-ideas/kappaSizeFixedN-independent-review-2026-10-16.md`
(script `development-scripts/audit_kappaSizeFixedN.R`). No S1/S2.

- [ ] IR-01 (S3): the shared Notes msgid "with three or more raters, or three or more categories, plugging in ...
      covers κ less often than stated" is true only with a rare category. Simulated coverage of the plug-in: 0.949
      at 3 raters, p .3, and 0.942 at 3 balanced categories, both in band. Qualify it in kappaSizeFixedN,
      kappaSizeCI (identical msgid) and kappaSizePower (the parallel test sentence); update tr.po.
      **kappaSizeFixedN done** (own msgid, qualified to a category under about a fifth; test IR-kappaSizeFixedN-01).
      Still open: kappaSizeCI (old msgid, which keeps its catalog entry), kappaSizePower, and tr.po for the new msgid.
- [x] IR-02 (S4): `.fmtBound` rounds 0 < bound < 0.001 to nearest at 2 s.f., which contradicts "never
      overstates" (e.g. κ0 .22, n 56 shows 0.0002 for 0.000197). Now rounded down ("0.00019"); the Methodology sentence
      names the 2 s.f. case; the validation contract `vfn_shown_ok` follows; test IR-kappaSizeFixedN-02.
- [x] IR-03 (S4): `.rmlBound` gives up when the warm start is outside the model one 0.01 step down. 18 of 160
      extreme designs (κ0 ≤ 0.2, a category ≤ 0.02) are affected, and a root exists in all 18. Restart from equal
      proportions, and bisect on NA. Fold into the `.rmlBound`/`.rmlSlopes` consolidation below.
- [x] IR-04 (S4): κ0 in (0.40, ~0.4005) shows "Enrol more ..." although 0.40 is unreachable at n 1e6.
- [ ] O3 (kappaSizeCI): it reports n as low as 3 ("Required sample size: 9"), while kappaSizeFixedN refuses
      n ≤ 10. Align them, or explain the floor.
- [ ] O2 (release): meddecide still runs the pre-fix kappaSizeFixedN (VAL-01/02 reproduce there). The umbrella
      menuGroup is `Power` again since 21:23, so it needs `prepare()` and then `_updateModules.R`.
      (`/check-function --profile release` set it to `PowerT` again at ~23:01; move it back first.)

# kappaSizeFixedN — `/check-function --profile release` (2026-10-16; applied, uncommitted)

- [x] menuGroup `Power` -> `PowerT` (JamoviTest routing). User: move it back to `Power` after testing.
- [x] IR-02 fixed; IR-01 fixed for this analysis (above). JS comment named a non-existent `.validateProportions()`.
- [x] N/A: escape vars / labelled logic (no Variable option), defaults_false (no Bool), welcome block (a
      calculator that always has inputs), regroup_ui (six controls, already grouped).
- [x] Verify: `prepare()` 0 errors (its 0000.yaml diff is derived from the `.a.yaml` files only: siblings' T
      suffixes the user had already removed, plus this one's `PowerT`); `document()` exit 0; suites 19 / 198 / 204
      pass, 0 fail; gate 0 blocking, and identical when kappaSizeFixedN is counted as shipped; CRAN kappaSize is
      still 1.2 (2018-11-26), as installed.
- [ ] OOS: `test-zzz-fmt-substitution-loop.R` "no R/ source calls jmvcore::format directly" FAILS on
      `R/agreementintro.b.R:104` (committed 22a96aff5, 2026-10-12; not this change). Route it through `.fmt()`.

# kappaSizeFixedN — `/fix-function --apply` of validation VAL-01..07 (2026-10-16; done, uncommitted)

Source: `development-ideas/kappaSizeFixedN-validation-2026-10-16.md`. VAL-03 mirrors kappaSizeCI (IR-kappaSizeCI-01).
Acceptance: the seven skip-guarded VAL tests go live and pass; every kappaSize suite + zzz guards as before; gate
unchanged; evidence script re-run on the post-fix contract (twice, identical); no non-ASCII code; `prepare()` diff
limited to this analysis's header + 0000.yaml.

- [x] Bound computed directly: minimal admissible root of N X2(rho) = qchisq(1 - 2a, 1) (VAL-01, VAL-04); kappaSize's
      own search kept in the Summary pane with a line explaining any difference (as kappaSizeCI).
- [x] VAL-03: except binary/2 raters, also the restricted-ML bound (prevalences re-estimated at each rho, pooled
      cells, ADE 2001 eqs 8-9); report the lower; Notes recommend ML estimation (sibling msgid, has Turkish).
- [x] Display: positive bounds rounded DOWN to 3 dp (threshold-consistent), |bound| < 0.001 at 2 s.f., negatives to
      3 dp; red iff bound <= 0, amber iff < 0.40 on the unrounded value; remedy branch stays kappa0 <= 0.40 (Codex).
- [x] VAL-02: sparse rule on pooled cells (binary 3+ raters), at the reported bound, fitted proportions when RML
      governs; port kappaSizeCI's `.fmtCount` 4.95-4.99 guard (the "identical" claim in the comment is false).
- [x] VAL-05 small-sample box (< 25); VAL-07 drop "relaxing the significance level"; VAL-06 refs + Methodology names.
- [x] Out-of-model: the engine's walk past the floor no longer decides anything; the in-model root is reported.
- [x] Migrate tests encoding the old contract (release-review: engine parity, refusals, 7-cell wording, pane
      identity; validation C01/C16); example file / dataset quoted bounds if they move.
- [x] menuGroup Power -> PowerT (CLAUDE.md JamoviTest routing); `jmvtools::prepare()` with a generated-file snapshot.
- [x] Verify: suites, gate, ASCII check, evidence script post-fix x2.
- [x] Found by the post-fix evidence run: a restricted-ML fit stopped on its iteration cap near the root (rare category,
      5 raters) and the bound fell back to fixed proportions; maxit 5000 / reltol 1e-12 / warm start; 5.4 s -> 0.46 s.
- [x] i18n: 9 msgids orphaned by this change dropped from catalog.pot/en.po/tr.po (msgfmt -c clean); the new msgids are
      untranslated except the reused kappaSizeCI ML sentence. `jmvtools::i18nUpdate()` not run (module-wide).
- [ ] Follow-up: kappaSizeCI `.rmlSlopes()` and this `.rmlBound()` are two copies of one restricted fit; consolidate in
      `R/utils-kappasize.R` (two users) - and give the CI copy the same maxit / warm start.
      2026-10-17: FixedN's copy is now `.rmlFitter()` (in-model reparametrisation, nlminb, cold starts). The CI copy
      did NOT reproduce the defect: 912 rare-category fits (kappa0 .4-.8, limits +-.1/.2, a 1-10% category, 2-6
      raters) never failed and matched `.rmlFitter()` to 1e-5 relative, so it was left alone.
- [ ] Follow-up: binary 3+ raters model-dependence sentence (IR-kappaSizeCI-02) not carried over to this analysis.
- [ ] User: kappaSizeFixedN is now `PowerT` (with the two siblings); move all three back to `Power` after testing.

# kappaSizeCI — `/fix-function --apply` (2026-10-16, after the trio pass below; uncommitted)

Acceptance: each fix has a test that fails on the pre-fix sources; all kappaSize suites + zzz guards as before;
gate (kappaSizeCI counted as shipped) unchanged; no non-ASCII code.

- [x] PERFORMANCE: kappaSize's brute-force engine ran on every run although the reported n is the closed-form
      `.minimumN()` and the engine only feeds the Summary pane (default off). Measured 10.06 s for n = 90,407
      (5 categories, 6 raters, [0.5975, 0.6025]), discarded. Now `.calculateSampleSize(params, run_engine)` runs it
      only for that pane or when the closed form is NA; the 100,000 ceiling refusal applies either way. 0.16 s now.
      `.formatSampleSizeOutput()` reads the design from `params` (the engine echoed it; text1 byte-identical).
      Supersedes the trio pass's "Not fixing: engine runs with the Summary pane off" (measured only up to n = 17,115).
- [x] ERROR HANDLING (R API): `props = NULL` / `NA` / a vector reached the user as "argument is of length zero" /
      "the condition has length > 1". NULL/NA -> "Proportions cannot be empty"; a vector is read (`c(0.2, 0.8)`).
- [x] INPUT: U+202F (narrow no-break space; French typography before ";") made "0.20 ; 0.80" "not a valid number"
      in kappaSizeCI and kappaSizePower; kappaSizeFixedN already stripped it. Same class in all three now.
- [x] i18n: the removed fallback's msgid "Sample size calculation failed" dropped from catalog.pot/en.po/tr.po.
- [x] Verify: 4 new blocks error on the pre-fix sources and pass now; 16 files (8 kappaSize + 8 zzz) 228 blocks /
      1785 expectations, only failure the pre-existing one below; gate identical to before (msgid count -1);
      `tools:::.check_package_ASCII_code(".")` 0 files; `msgfmt -c` clean. No yaml changed, so no `prepare()`.
- [ ] Residual (Codex note): with the Summary pane ON an engine failure still rejects the analysis, though the n
      does not depend on it. No design is known to trigger one (166 extreme designs searched today).
- [ ] Out of scope (pre-existing): `tests/testthat/test-zzz-fmt-substitution-loop.R:72` fails on
      `R/agreementintro.b.R:104`, a direct `jmvcore::format()` call (file untouched since 22a96aff5).
- [ ] User: kappaSizePower is `PowerT`, kappaSizeCI `PowerT`; move both back to `Power` after testing.

# kappaSize trio + leftovers — "fix detected issues, and in the siblings" (2026-10-16; done, uncommitted)

Acceptance: every confirmed issue below fixed once at its root; each fix has a test that fails on HEAD; all kappaSize
suites + zzz guards green; gate (trio counted as shipped) unchanged; `parse()` of edited files identical in meaning.

- [x] Shared helpers in `R/utils-kappasize.R`: `kappaSizePropsLookDecimalComma(raw)` (every token must parse under the
      comma-as-decimal reading) and `kappaSizeSourcifyOption(option)` (`encodeString` for a non-default String option).
- [x] kappaSizeCI: inline decimal-comma check and `.sourcifyOption` body -> the helpers (behaviour unchanged).
- [x] kappaSizePower, kappaSizeFixedN: decimal-comma check -> helper; add `.sourcifyOption` override (syntax pane).
- [x] "each rated by all 2 raters": a "both raters" sentence when raters == 2 (CI, Power x2); catalog.pot/en.po/tr.po.
- [x] kappaSizeFixedN `.u.yaml`: group label "Alpha" around the "Alpha" box -> "Significance Level" (as kappaSizeCI).
- [x] Non-ASCII code (R CMD check WARNING): 5 en dashes in curemodels.b.R, illnessdeath.b.R, utils-observed-cif.R ->
      `\u2013`; module-wide guard test `tests/testthat/test-zzz-ascii-code.R` (R's own scanner).
- [x] Audit skill: codegen pattern G1 -> round-trip every free-text option through `asSource()` + `parse()`.
- [x] Verify: 8 kappaSize test files + zzz guards + new tests (fail on HEAD), gate, parse, ASCII scanner.
- Not fixing: engine runs with the Summary pane off (measured 0.16-0.48 s; restructuring changes error paths).

Results: Codex (gpt-6-astra, read-only) reviewed the plan first; adopted: props-only helper scope, NULL = delegate
to jmvcore, require a real digit-comma-digit replacement, keep each parser's normalisation, guard the ASCII test.
Every new block fails on HEAD's sources (CI 3, Power 3, FixedN 3; the 3 updated wording assertions too) and passes
now. 14 suites 241 blocks / 1857 expectations, 0 fail/skip/error; gate (trio counted as shipped) identical to the
session baseline; `tools:::.check_package_ASCII_code(".")` 4 files -> 0; `msgfmt -c` clean on en.po and tr.po.
- [ ] User: kappaSizeFixedN is shipped (`Power`): these changes reach meddecide on the next `_updateModules.R` run
      (dry-run first). The `.u.yaml` label shows after the module is rebuilt/installed; no `prepare()` needed.
- [ ] User: Turkish for the two new "both raters" sentences was written by hand; a native read is welcome.
- Changed message: `0,2,0.8` now gets the decimal-comma advice (was the range message); `0,20 0,80,1.2` gets the
  range message (true; was the decimal-comma one). Both accepted (Codex risk note 7).


# kappaSizeCI — `/security-audit-function` (2026-10-16; both findings fixed, uncommitted)

- [x] MEDIUM (codegen): crafted `props` exported a syntax-pane call that ran code when pasted into R; `.sourcifyOption`
      override with `encodeString()`. Test fails on HEAD (injected `alpha`/`citype`; backslash value unparseable).
- [x] LOW (validation): "use a decimal point" shown to `1.2, 0.8` / `2, 0.8`; the comma reading must now parse in full.
- [x] Verify: 5 suites 80 blocks / 749 expectations, 0 fail/skip/error; gate (kappaSizeCI as shipped) unchanged.
- [ ] Out of scope (security): kappaSizePower and kappaSizeFixedN export the same injected arguments (`props`, no
      override). Same 7-line fix. Upstream: jmvcore `sourcify()` should `encodeString()` strings (219 `.a.yaml`
      declare a `type: String`; most rely on the default syntax generation).

# kappaSizeCI — `/release-review-function` (2026-10-16, after 77e3905bd; uncommitted)

Verdict: statistically correct; ready after the user actions below. Independent oracle (dbinom / lgamma
Dirichlet-multinomial cells, stick-breaking + nlminb restricted ML, uniroot expected limits; shares no code with
the module or `development-scripts/audit_kappaSizeCI.R`): n agrees 10/10 designs (K 2-5, raters 2-6, one- and
two-sided, 5 RML-governed); at n the expected limits reach the request under both analyses, at n - 1 one misses;
RD2012 row 306/171/135/119/110 reproduced. Gate with kappaSizeCI counted as shipped: identical to the normal run.

- [x] Portability: three `.()` msgids (`R/kappaSizeCI.b.R:919,922,925`, from 77e3905bd) carried raw kappa, curly
      quotes and an em dash; `tools:::.check_package_ASCII_code()` flagged the file (R CMD check WARNING). Now
      `\uXXXX`; runtime strings and catalog msgids byte-identical. Test: token-level ASCII scan + rendered caveats
      (fails on HEAD, passes now).
- [x] Verify: 5 suites 78 blocks / 737 expectations, 0 fail/skip/error; release gate 0 blocking, unchanged.
- [ ] Out of scope (portability): `tools:::.check_package_ASCII_code(".")` also flags `R/curemodels.b.R`,
      `R/illnessdeath.b.R`, `R/utils-observed-cif.R`. `release_gate.py` has no non-ASCII check.
- [ ] Minor (not fixed): the kappaSize engine runs even with the Summary pane off; it only feeds that pane
      (measured 0.16-0.48 s at n 3,367-17,115, so not worth the restructuring).
- [ ] Minor (wording, shared msgid with kappaSizePower): "each rated by all 2 raters" reads oddly for two.

# kappaSizeCI — `/check-function-full` + fixes (2026-10-16, after a72d024ba; uncommitted)

Audit: arguments 8/8 effective, outputs 4/4 populated, independent oracle (lgamma Dirichlet-multinomial cells,
Nelder-Mead) agrees: RD2012 171/190, 4 cat x 4 raters 19, 5 cat x 6 raters 12. Fixes below; each new test block
fails on HEAD's backend (5 blocks + 2 reworded assertions) and passes now. `prepare()` changed only
`R/kappaSizeCI.h.R` (refs). i18nUpdate x3 (3rd idempotent): +21 msgids, -10 obsolete, 0 other msgstr changed,
`msgfmt -c` clean; 78 msgids filled in Turkish (the analysis had ~60 never translated).

- [x] UX: answer ("Required sample size: <b>n</b> subjects ...", kappaSizePower's msgid) between the warnings and
      the Methodology; the n sat below up to ~410 words.
- [x] Clinical: "Rare category" panel when a category is below 5% (Byrt 1993 added to refs). p = 0.02 / 2 raters
      (n = 855, ~17 per rater) used to show only the Methodology.
- [x] Methodology: n is for the goodness-of-fit interval, not Wald / Fisher-z / bootstrap.
- [x] Display: `.fmtProp` -> `.fmtNum(x, digits)`; refusal said "1e-04 away", Study Explanation printed slopes
      below 1e-04 as "3.84146e-05" (any n above ~38,000).
- [x] Input: percentages ("20, 80", "20%, 80%") get their own message; a leading separator parses.
- [x] Grammar: "the number of cells below 5 is k of m" (was "1 of 4 cells are").
- [x] Time-out handler: the "too narrow ... use more raters" branch was reachable only when n was NA
      (degenerate cells); deleted, that case now reports the engine error.
- [x] `.u.yaml`: group label "Alpha" -> "Significance Level" (the text box is still "Alpha").
- [x] Docs: the three `vignettes/*kappaSizeCI*` files were generator boilerplate (datasets, plots, ggstatsplot).
- [ ] User: `menuGroup: PowerT` -> `Power`, then `Rscript _updateModules.R --dry-run` and the real run. Running the
      updater while it is `PowerT` deletes kappaSizeCI from meddecide. meddecide today ships the 2026-09-23
      backend: 171 for RD2012 (umbrella 190), 56 for binary/4 raters (umbrella 62).
- [ ] User: open it in jamovi - Turkish panel, a rare-category design, `.omv` reopen.
- [ ] Out of scope (agreement): no goodness-of-fit kappa interval anywhere in ClinicoPath, and pooled Fleiss'
      kappa has no interval at all, so the Notes' "report the goodness-of-fit interval" has no tool here.
- [ ] Out of scope (kappaSizePower, kappaSizeFixedN): same "Alpha" group label around an "Alpha" box; same
      possible rare-category / percentage-input gaps - not checked.
- [ ] Skipped: `.validateProportions()` runs twice per run (harmless; removing it loses the combined message).
      The engine-extreme message says "never converges" on a time-out (Codex review: time alone cannot prove it);
      kept, since the measured trigger did hang.

# kappaSizePower — `/release-review-function` (2026-10-15, after 93a7f036a; all findings fixed, uncommitted)

Verdict: ready after minor actions (below). Independent oracle (hand-written DE / ADK-mixture / lgamma
Dirichlet-multinomial cells, raw kappaSize engine, app panes): N agrees 11/11 designs, K 2-5, raters 2-6. Subject-level
`optimize()` simulation: app's simulated power 0.59/0.68/0.64 vs 0.589/0.686/0.641; simulated N reaches 0.808-0.817;
size at it 0.045-0.049. 2-rater size, R = 20000, 9 designs: ML 0.046-0.052, plug-in 0.055-0.066. Sweep of 420 binary
designs: 0 errors, 252 notes all with a simulated N, its power never below target (+0.00 to +0.02), 0.05 s median.
Gate with kappaSizePower counted as shipped: identical to the normal run. Suites: 60 blocks, 496 expectations, 0 fail/skip.

- [x] UX: the bold "Required sample size" closed a 250-400 word "Methodology." paragraph (15 sentences at 6 raters).
      Now its own block between the warnings and the Methodology (same msgids; regression test in
      `test-kappasizepower-release-review.R`, 6 FAIL on HEAD, pass now). No yaml touched, no `prepare()`.
- [x] UX: `.u.yaml` kappa labels now "Null kappa (kappa0)" / "Alternative kappa (kappa1)" (siblings: "Anticipated
      kappa (kappa0)"); closes the optional `/check-function` entry below.
- [x] `.r.yaml`: `text1` / `text_summary` retitled "Result/Summary by the published formula (kappaSize)" - both print
      kappaSize's "A minimum of N subjects", which the Notes can put beside a larger simulated N.
- [x] Cosmetic: stated power printed `nsmall = 2` in the 3-5 category note, "Low power" and the Study Explanation.
- [x] Methodology ranges now the union of both R = 20000 runs: plug-in 0.055-0.066, ML 0.043-0.052.
- [x] i18n: `i18nUpdate()` x3 (3rd idempotent): +5 msgids all in Turkish, -2 obsolete, 0 other msgstr changed,
      `msgfmt -c` clean. Tests: +3 blocks; scratch-compiled header gives 63 blocks / 506 expectations green; HEAD's
      `.b.R` fails 11 of them. Gate as shipped: identical bar the msgid count.
- [ ] User: `jmvtools::prepare()` + `devtools::document()` for the `.r.yaml` titles (the title test is red until
      then; the scratch header differs from `R/kappaSizePower.h.R` in those two titles only).
- [ ] Before promotion: `Rscript _updateModules.R --dry-run` (JamoviTest copy is stale), then open it in jamovi —
      binary 6 raters p .05 (Notes order, seed shown), change an option, reopen the .omv, Turkish panel.

# kappaSizePower — `/review-function` (2026-10-15; all three findings fixed same day, uncommitted)

Result: statistically CORRECT, no code defects. 39 test blocks green; release gate 0 blocking, no kappaSizePower hit;
scoped lintr style-only. N matches `kappaSize` (191/106/241). Independent subject-level oracle (`optimize()` ML, R =
20000) agrees with the in-app simulated power at 8 designs within MC error (e.g. 0.59 vs 0.598, 0.80 vs 0.810); size
under H0 0.046-0.050. Runtime <= 0.14 s including the simulated-N search.

Fix results: `.b.R` (seed reused per step; the note split at its sentence boundary so the usual English is
byte-identical; the bold line carries both figures; NULL simulated N keeps the note); 1 new test block (10
expectations, 6 FAIL on HEAD's `.b.R`, all pass now); all 3 kappaSizePower suites green (59 blocks, 483 expectations,
0 skip); i18nUpdate x2: tr.po +5 translated / -1 obsolete / 0 other msgstr changed, `msgfmt -c` clean, rendered in
Turkish with no English left; release gate identical bar +4 msgids; oracle at the new simulated N 572: 0.813 (module
0.81). No yaml touched, so no `prepare()`.

- [x] UX (clinical): when the simulated power falls short, the bold Methodology line still reads "Required sample
      size: **316** subjects" (`R/kappaSizePower.b.R:428-432`) beside a simulation saying 316 gives power 0.59 and
      ~561 reach 0.80 (binary, 6 raters, p 0.05, kappa 0.4 vs 0.6). Someone copying the bold figure gets an
      underpowered study. Candidate: when `est$type == "sim"`, the bold line names both ("316 by the published
      formula; about 561 by simulation of the recommended test"). New msgid -> Turkish.
- [x] Reproducibility (wording): the notes say "random seed 20261015", but the simulated-N figure comes from seeds
      20261016-20261020 (`seed + step`, `:162`), so rerunning with the stated seed reproduces the 0.59, not the "561 ->
      0.80". Say "seeds 20261015 onwards", or reuse one seed per step.
- [x] Edge (low): `.simulatedN()` returns NULL above 1e9 subjects (`:161`), and `:633` then drops the shortfall note
      although `sim_p < power - 0.03` was measured. Only reachable when the published N is already in the hundreds of
      millions ("Very large sample size" fires); keep a note without the simulated N.

# kappaSizePower — `/check-function-full` (2026-10-15, report only)

Result: FUNCTIONAL, 7/7 options effective, 4/4 outputs populated, 347 expectations green, release gate identical with
kappaSizePower counted as shipped. Two cosmetic follow-ups, both fixed on request (same day): tests C15/C43 moved to
the displayed N, new C44 pins both; 354 expectations green.

- [x] Cosmetic (text): the Sparse / Rare-category counts are computed at the fractional N (`R/kappaSizePower.b.R:673`,
      `:680`, `as.numeric(result$N)`) but the sentence says "At the required sample size", which is the displayed
      ceiling. 4 categories 0.1/0.2/0.3/0.4, 6 raters, kappa 0.3 vs 0.5: N shown 26, note says 0.1 x N = "2.5" (2.6 at
      26). Use `n_required`; grep the tests for the old figures first.
- [x] Cosmetic (text): the stated power goes into the simulated-power sentences raw (`:305-309`, `:653-656`), so they
      read "about 0.75, short of the stated 0.8", the mix `.fmtPower()`'s own comment rules out. Use
      `base::format(power, nsmall = 2)`, not `.fmtPower()`, which would round a typed 0.825 to "0.82".

# kappaSizePower — `/check-function --profile release` (2026-10-15)

Result: no code defects. 57 test blocks green (0 fail/skip/error); release gate unchanged with kappaSizePower counted
as shipped; scratch `prepare()` header byte-identical; kappaSize 1.2 = CRAN. Applied: two comment fixes only
(`.b.R` Notice-serialisation rationale per CLAUDE.md 2026-09-22; `events.js` named a nonexistent `.validateProportions()`).

- [ ] Out of scope (UX/docs): `vignettes/kappaSizePower-documentation.md`, `kappaSizePower_documentation.md` and
      `testing_kappaSizePower.md` are the generic generator output — they describe datasets, missing values, tables and
      plots (TC-02..TC-05 cannot apply to a no-data calculator) and point only at the 5-block `test-kappaSizePower.R`.
      Regenerate with `/document-function kappaSizePower`.
- [x] Out of scope (cleanup): `jamovi/js/kappaSizeFixedN.events.js:25` also cites `.validateProportions()`, which
      `R/kappaSizeFixedN.b.R` does not define (its parser is `.parseProps`).
- [x] Optional (UX, needs approval + Turkish): `.u.yaml` labels kappa0/kappa1 "Null hypothesis" / "Alternative
      hypothesis" while every output says kappa0/kappa1; siblings use "Anticipated kappa (kappa0)". Candidate:
      "Null kappa (kappa0)" / "Alternative kappa (kappa1)".

# kappaSizePower — fixes from the independent review (2026-10-15, committed in 3d672a03a)

Report: `development-ideas/kappaSizePower-independent-review-2026-10-15.md` (KSP-IR-01 S3, KSP-IR-02 S4; addendum).

Acceptance (met):
- the published N is unchanged (A/B blocks of `development-scripts/audit_kappaSizePower.R` all-PASS);
- no projected power figure anywhere; binary outcome: the recommended test is simulated in-app and the note fires
  only when it is more than 0.03 short, with a simulated N that reaches the target (pre-registered block W against an
  independent simulation: 40/40, 40/40, 20/20); 3-5 categories: qualitative note;
- the Methodology states the approximation in both directions; two raters get the ML-estimator sentence;
- new regression tests fail on the pre-fix `.b.R` (26 expectations) and pass now; all kappaSize suites green, 0 skips;
- `tr.po` carries Turkish for all 7 new msgids; `msgfmt -c` clean; rendered in Turkish with no English left.

- [x] KSP-IR-01: first attempt (ratio < 0.85 + "rough guide") rejected by its own held-out check (`-projection-*.csv`)
- [x] KSP-IR-01: in-app simulation for a binary outcome (`.simPowerBinary`, `.simulatedN`), qualitative 3-5 category note
- [x] KSP-IR-01: Methodology sentence (approximation in both directions; what is simulated)
- [x] KSP-IR-02: two-rater binary ML sentence (rates 0.057-0.066 vs 0.043-0.051, no "%" in msgids)
- [x] Tests: `test-kappaSizePower-validation.R` VAL C36 block rewritten, 3 KSP-IR blocks added
- [x] i18n: i18nUpdate, Turkish filled, placeholder check, `msgfmt -c`, normalising second update
- [x] Verify: audit post-fix runs (identical twice), kappaSize suites, release gate unchanged (0 blocking)
- [ ] User: commit; sync JamoviTest (`Rscript _updateModules.R --dry-run` first - its copy predates 2026-10-11);
      open in jamovi: binary 6 raters p .05 (note + seed shown), change an option, reopen the .omv, Turkish panel
- [x] Unrelated, seen in passing: `test-meddecide-library-audit.R` "fixed-row tables" expects a `methodComparison`
      row key `schneeweiss`, the code now has `smallest` (another analysis; not touched). Done: the umbrella test
      expects `smallest`, and the sibling's copy was mirrored on 2026-10-17 (meddecide R CMD check, top of file).

# decisioncurve — `/release-review-function` (2026-10-14 morning, uncommitted)

Acceptance:
- every fix has a regression test that fails on the pre-fix `.b.R` (`scratchpad/backup_pre_rr/`);
- all decisioncurve test files are green with 0 skips;
- the independent oracle (dcurves 0.5.1, pROC, hand formulas; 92 checks) stays all-PASS;
- the release gate adds no FAIL;
- `tr.po` has a Turkish msgstr for every new msgid.

Baseline before any edit: 110 test blocks green with 0 skips. The oracle matched every displayed
quantity to within 5e-10.

- [x] F1 Critical: `outcomePositive` / `decisionRulePositive` had no `allowNone`, so the jamovi client
      pre-selected levels[0] (usually the NON-event / "do not treat"). Fix: `allowNone: true`. An unset
      outcome level gives an INFO pending state that lists the levels. A rule that is ticked but has
      no variable or level gives an INFO and is left out of the run.
- [x] F2 Moderate (§25): fatal input problems use `jmvcore::reject()` (`.fatal()`), not an ERROR
      banner + return
- [x] F3 Moderate (Codex 2): a step that does not divide the range gives a WARNING naming where the
      grid stops
- [x] F4 Minor (Codex 5): a rule that is constant in the analysed rows is a valid strategy, with a WARNING
- [x] F5 Minor (Codex 4): a zero-SE strategy's simultaneous band collapses onto the estimate (was NA)
- [x] F6 Minor (Codex 3): RU denominator computed analytically, `> 0` instead of `> 1e-6`
- [x] Not fixed, Codex 1: trapezoid vs exact integral is 3e-5 at the default step and is the area
      under the drawn curve; recorded as a limitation
- [x] Verify:
      - parse, tests and the oracle;
      - release gate and rendering contract;
      - tr.po entries;
      - NEWS.md and CHANGELOG.md.
- [ ] USER: `prepare()` + `document()`. `allowNone` reaches `decisioncurve.h.R` (OptionLevel) only
      then, and the GUI needs the regenerated module.
- [ ] Out of scope, same class as F1: 116 of 168 `type: Level` options in 67 analyses lack
      `allowNone`.
      - Sweep the ones that name an event, a positive class or a recommendation. Reference levels
        and display choices may keep the auto-fill.
      - List them with `grep -B1 -A4 "type: Level" jamovi/*.a.yaml`.
- Results:
  - Changed files:
    - `R/decisioncurve.b.R`, `jamovi/decisioncurve.a.yaml`;
    - `jamovi/i18n/{catalog.pot,en.po,tr.po}`: +13 msgids with Turkish, -5 retired;
    - `test-decisioncurve-release-review.R` (RR-01..06, 7 blocks), one assertion each in
      `test-decisioncurve-validation.R` and `test-zzz-init-row-structure-runtime.R` (banner -> reject);
    - `vignettes/decisioncurve-documentation.md`, NEWS.md and CHANGELOG.md.
  - Verification:
    - 134 blocks green with 0 skips across the 6 decisioncurve files, the runtime-rows test and the
      rendering contract.
    - All 7 RR blocks are red on `backup_pre_rr/decisioncurve.b.R`.
    - Oracle 75/75 PASS: dcurves NB, treat-all and net interventions avoided; pROC DeLong; hand
      formulas for every table, both bootstraps, the sup-t band, RU and sNB.
    - Gate 0 blocking / 10 advisory (unchanged), 0 unused msgids; `msgfmt -c` OK; 274/274 .()
      literals have Turkish.
    - meddecide audit: only the known lassologistic line-964 failure.

# decisioncurve — `/fix-function --apply` of the `/review-function` findings (2026-10-13 night, uncommitted)

Acceptance:
- each behaviour change has a test that fails on the pre-fix snapshot
  (`scratchpad/backup_pre_fix/`) and passes now;
- all decisioncurve test files are green with 0 skips;
- the dcurves oracle tests are unchanged and green;
- `prepare()` changes only `decisioncurve.h.R`;
- `tr.po` has no empty msgstr for a decisioncurve msgid and passes `msgfmt -c`;
- the release gate adds no FAIL.

- [x] R1 perf: `.calculateNetBenefitsVectorized` as sort + findInterval + cumsum; CI bootstrap calls it
- [x] R3 a11y: clinical impact fill darkgreen/darkred -> Okabe-Ito #0072B2 / #D55E00
- [x] R4 state: publish `prevalence` + `impactData`; no prediction/outcome vectors in any image state
      (+ `.restoreFromState` migration for the 2026-10-08 meddecide slices; Codex plan critique)
- [x] R2 drop the `conclusion` column (p < 0.05 verdict beside the Vickers caution); footnote an NA p
- [x] R5 dcaPlot visible `(showPlot)`; CIs computed/drawn/footnoted only when the plot is on (backend
      gate too: a disabled control keeps its value); u.yaml enables
- [x] R7 payoff labels say "monetary"; CollapseBox "Bootstrap and Resampling"
- [x] R8a `showInterpretation` (default false) gates `summaryText`; procedureNotes stays (caveats)
- [x] R8b interventions-avoided plot: zoom floor -100 per 100 + caption naming cut-off models
- [x] R8c option-determined rows in `.init()`, `setRow()` in `.run()` + runtime rowCount test
- [x] R6 i18n: whole sentences for "(tied)"/"none."; `i18nUpdate()`; Turkish for every new msgid
- [x] Verify: parse; `prepare()` (unset ELECTRON_RUN_AS_NODE); `document()`; tests; gate; rendering
      contract; remove the four review TODO comments; NEWS.md; CHANGELOG.md (benchmark lesson)
- Results:
  - Changed files:
    - `R/decisioncurve.b.R`, the three decisioncurve yaml files;
    - the regenerated `decisioncurve.h.R`/`.Rd` (prepare/document changed no other generated file);
    - `jamovi/i18n/{catalog.pot,en.po,tr.po}`. These are module-wide, so the diff also carries
      other analyses' strings since 2026-10-12;
    - both decisioncurve docs, NEWS.md and CHANGELOG.md;
    - four test files: independent-review (+10 RF blocks), critical-fixes, validation,
      release-review, plus a decisioncurve block in `test-zzz-init-row-structure-runtime.R`.
  - Verification:
    - 110 decisioncurve test blocks + 13 runtime-row blocks green, 0 skips; the dcurves oracles
      are unchanged.
    - 7 RF blocks red on the pre-fix backend. RF-01 and the RF-03 migration block are
      no-change guards, and the static RF-06/07 checks fail against the snapshot files.
    - The bootstrap sweep is bit-identical (ties at thresholds, 0/1 rule, unsorted thresholds):
      2.23 s -> 0.13 s.
    - Release gate 0 blocking (advisories 11 -> 10); rendering contract green; lintr style-only.
    - `tr.po`: 419 decisioncurve entries, 0 empty, `msgfmt -c` OK.
  - Bug found during the pass: `paste0("pair_", seq_len(0))` is `"pair_"`, a phantom row key;
    switched to `sprintf()` (CHANGELOG 2026-10-14).

# decisioncurve — `/release-review-function` after the independent review (2026-10-13, uncommitted)

Source: `development-ideas/decisioncurve-independent-review-2026-10-13.md` (IR-decisioncurve-01..10).
Acceptance: each fixed finding has a test that fails on HEAD's `.b.R` and passes now; all five
decisioncurve test files green; the inverse-discrimination guard's false-alarm rate on correctly coded
uninformative data is at most about 2.5% (one-sided) and it fires on a reversed informative model; its
DeLong AUC/SE equal `pROC` to 1e-10; the audit script's finding rows turn PASS except the two M1
numeric rows (the case-control limitation is disclosed, not removed); scratch-compiled header differs
from HEAD only in refs/roxygen; release gate adds no FAIL.
- [x] IR-01 disclose the sample-prevalence assumption (procedure notes + footnote); warn on an exact
      1:1 event/non-event split with >= 20 per class. Target-prevalence option deferred (below)
- [x] IR-03 "Possible Inversion" guard: DeLong upper bound < 0.5 AND seeded permutation p < 0.025
      (Wald-only and wilcox.test gates were anti-conservative in sparse/tied data - Codex); rule wording
- [x] IR-04 one-row-per-patient disclosure (procedure notes + interval footnote)
- [x] IR-05 y-zoom includes the drawn band
- [x] IR-06 comparison-table note on Vickers 2023; reword the r.yaml refs comment
- [x] IR-07 footnote uses `.ruleStrategyLabel()`; IR-08 population printed without scientific notation
- [x] IR-09 drop the unreproducible example numbers from the weightedAUC description (.a.yaml)
- [x] IR-10 cite Baker 2009 for relative utility (00refs.yaml + r.yaml refs + RU caption)
- [x] caption parts on separate lines; Codex-07 threshold parse notices in plot-only mode (no table text)
- [x] Verify: parse; scratch compile (refs + roxygen only); 89 decisioncurve tests green, 0 skips; new
      tests red on HEAD; guard null simulation; audit post-fix; release gate unchanged; NEWS.md, CHANGELOG.md
- [x] `/check-function decisioncurve --profile release` (2026-10-13 evening):
      - wiring: 43 options and 18 results all reach the backend; the 4 options with no backend read
        are image `visible:` toggles;
      - fix: undefined cells were "NaN" or "." (PPV, NPV, screened per TP, range of benefit), now
        `""` plus a footnote, regression block red before the fix;
      - removed the dead `.escapeVar`, 3 empty `if` stubs and 3 constants;
      - docs: `comparisonMethod` row out and `ciBand` row in, in both decisioncurve docs;
      - external oracle against dcurves 0.5.1: NB within 2e-16, net interventions avoided within 5e-14;
      - `prepare()` clean; it changed only `decisioncurve.h.R` (refs and roxygen).
- [x] Out of scope, found by the same run: `test-meddecide-library-audit.R:964` expects lassologistic's
      `methodComparison` row key `"schneeweiss"`, but the committed backend (5c4dfd582/5b8ade7da) renamed it
      `"smallest"` on purpose (an eponym correction), so the expectation is stale. Fails on HEAD; unrelated
      to decisioncurve. Done: both copies expect `smallest` (sibling mirrored 2026-10-17).
- [ ] User: revert `menuGroup: meddecideT` -> `meddecide`, then `_updateModules.R` for meddecide
      (IR-02: the shipped copy predates every fix). The `i18nUpdate()` + Turkish part of this
      item was done on 2026-10-14 (`/fix-function` pass above).
- Deferred: optional target-population prevalence (dcurves `prevalence=`) applied to NB, treat-all,
  projections, PPV/NPV, sNB/RU, with case/control-stratified bootstrap; optional patient-ID cluster
  bootstrap (IR-04).
- [x] `/check-function-full decisioncurve` (2026-10-13 late, report only, no source edits):
      - all 43 options change output in a differential run;
      - 18/18 results populated;
      - 300 decisioncurve tests and the rendering contract green;
      - gate clean with the analysis counted as shipped;
      - NB/treat-all = dcurves 0.5.1 to 2e-16, net interventions avoided to 5e-13.
      Follow-ups, fixed the same evening (user: "fix detected issues and implement recommendations"; Codex plan critique first):
      Acceptance:
      - each behaviour change has a test that fails on the pre-fix `.b.R`;
      - all decisioncurve test files are green with 0 skips;
      - parse passes, and `prepare()` changes only `decisioncurve.h.R` plus resyncs that were already stale;
      - the release gate adds no FAIL;
      - the dcurves oracle is unchanged.
  - [x] Rule-vs-model pairs are skipped as "no values to resample", but the rule's 0/1 vector sits in
        `.dcaResults[[rule]]$predictions`: resample that instead of `analysis_data[[var]]` (b.R ~2221, ~2547)
  - [x] `.renderNotices()` prints in insertion order (WARNING above STRONG_WARNING at n = 40): sort by severity
  - [x] `ciLevel` is enabled for, and in the clearWith of, `multiModelComparison`, which has no interval column
  - [x] `confidenceIntervals` and `showNetBenefitCI` are byte-identical (measured): fold into one option
  - [x] add `DeLong1988` to r.yaml `refs` (the inversion notice prints a DeLong CI)
  - [x] `.publishPlotStates()` also writes the hidden images (~34 KB each at n = 5000); skip `!img$visible`
  - [x] "apparent, not validated" STRONG_WARNING -> WARNING (fires on every run, data-independent)
  - [x] `highlightMin >= highlightMax`: WARNING notice; the plot skips the rect
  - [x] "Gain vs Default" (note) -> "Gain vs Best Default" (column title)
  - [x] drop the "Projected Tests" column (always equals populationSize)
  - [x] silence ggplot2's "Scale for fill is already present" in the clinical impact plot
  - [x] runnable `usage:` example on `dca_test_data` (it ships with meddecide; `decisioncurve_test_data` does not) -> `\examples` in the .Rd
  - [x] Verify:
        - parse;
        - `prepare()` (snapshot generated files first);
        - `document()`;
        - decisioncurve tests plus new regressions, red on the pre-fix code;
        - release gate;
        - dcurves oracle;
        - NEWS.md and CHANGELOG.md
  - Results:
    - Changed files: `R/decisioncurve.b.R`, the three decisioncurve yaml files, the regenerated
      `.h.R`/`.Rd` (`prepare()` and `document()` changed nothing else), both decisioncurve vignettes,
      `test-decisioncurve-independent-review.R` (CF-decisioncurve-01..11),
      `test-decisioncurve-validation.R`, three local development scripts, NEWS.md and CHANGELOG.md.
    - The CF tests fail on the pre-fix snapshot (all except the ciLevel invariance guard) and pass
      after the fix.
    - The dcurves oracle is unchanged, and hidden plots now store 0 bytes of state.
    - The gate adds no FAIL; it now lists 12 more unused catalog msgids (the retired strings),
      which `i18nUpdate()` will clear.
    - **Breaking:** `showNetBenefitCI` is removed (see NEWS).

# lassologistic — `/release-review-function` (2026-10-12 evening, uncommitted)

Acceptance: every lassologistic test file green with 0 skips; the new test red on HEAD's `.b.R`; an
independent oracle (own FISTA solver, Mann-Whitney AUC, DeLong, Youden, scoring, Harrell loop) agrees
with HEAD; the bootstrap cache survives a real protobuf save/load; gate with lassologistic as shipped
unchanged; `msgfmt -c` clean.
- [x] R-01 a predictor with one value among the complete cases aborted the run ("Design matrix error:
      contrasts ...", a regression from today's `droplevels()`); now dropped, reported, rows recounted
- [x] R-02 Patient ID accepts jamovi's ID measure type (`permitted: [factor, numeric, id]`) - needs
      `jmvtools::prepare()` to reach `R/lassologistic.h.R`
- [x] NEWS.md 1.0.84 entry: Max-scaled default, >2-level refusal and the rest of the 21:12 commit
- [ ] User: `jmvtools::prepare()` + `devtools::document()` for R-02, then the in-jamovi checks below
- Not fixed (minor, msgid churn): suitability row "p = N predictors" counts model terms; clinical
  guidance "negative points for the reference class" means features favouring it; CV-plot subtitle
  uses the codes lambda.min / lambda.1se.

# lassologistic — fixes from `/check-function-full` (2026-10-12, done, uncommitted)

Acceptance: each finding has a test that fails on HEAD's `.b.R`/`.h.R` and passes now; every lassologistic test
file green with 0 skips; the bootstrap oracle still exact; `prepare()` changes only `lassologistic.h.R`; release
gate with lassologistic counted as shipped unchanged; lassologistic Turkish restored (`msgfmt -c` clean).
- [x] M1 default `scoringMethod` = maxscaled (also the compare-mode primary); wide-scale guard at 20 points/factor
- [x] M2 notices sorted most severe first (`.renderNotices`)
- [x] M3 bootstrap summary cached in `validationTable` state with an input key; rows and notes rebuilt each run
- [x] L4 outcome listed as a predictor is refused (R API)
- [x] L5 >2 observed outcome levels refused (was: reference inferred from level order); dead accounting removed
- [x] L6 ROC caveat moved to the subtitle; the legend keeps the short AUC line at bottom-right
- [x] L7/L8 column titles "Relative AUC Loss vs Full Model (%)" and "N Terms"
- [x] L9 note when the slope optimism rests on a subset of replicates (common: 20 of 24 small fixtures)
- [x] L10 `i18nUpdate()` + Turkish for the 121 untranslated lassologistic msgids (45 lost to rewording today)
- [x] L11 spurious `showModelComparison` in coefficients clearWith; unreachable `.computePoints` branch
- Not done, by decision: guarding the predictions Output with `enabled` - R's OptionOutput is FALSE and the
  wrapper cannot set it, so 5 oracle tests (C17/C55 filtered rows) would lose the values they check.
- [x] Verify: tests, old-vs-new, oracle, gate, `document()`, PNG

**Results.** Code: `R/lassologistic.b.R` (`.renderNotices` sort; `.bootstrapValidation` now caches
`.bootstrapSummary()` in `validationTable` state keyed on options + data fingerprint; two `reject()`s in
`.cleanData`; scoring default/guard; ROC caveat as `plot(sub=)`), `jamovi/lassologistic.a.yaml` (default),
`jamovi/lassologistic.r.yaml` (two titles, one clearWith entry). Regenerated: `R/lassologistic.h.R` (8 lines,
only file `prepare()` changed), `man/lassologistic.Rd`. i18n: lassologistic 394/394 in Turkish (was 325/366;
121 new via three translation batches, terms harmonised: tekrar, görünürdeki, Puan Başvuru Tablosu, PPD),
`msgfmt -c` clean on tr/en, no other analysis's Turkish changed. Tests: new
`test-lassologistic-fix-2026-10-12.R` (6 blocks, all red on HEAD's `.b.R`/`.h.R`); four existing blocks in
`test-lassologistic.R` moved to the new >2-level refusal and wide-scale threshold. 7 files, 123 blocks,
0 failures/skips. Bootstrap still matches an independent Harrell replication (2.8e-17); a cached re-run
takes 0.39 s instead of 25.6 s (n = 1500, p = 30, B = 200) with an identical table; state is 961 bytes.
- [ ] Before promotion: open in jamovi and toggle a checkbox with bootstrap on (expect instant, notes intact);
      change a row filter (expect a recompute); check the Turkish panels.

## lassologistic — `/review-function` follow-ups (2026-10-12, done, uncommitted)

Acceptance: each of R1-R8 has a test that fails before the change and passes after; every lassologistic test
file green with 0 skips; `prepare()` clean; release gate with lassologistic counted as shipped unchanged; new
msgids translated, `msgfmt -c` clean; the regenerated `lassologistic_pannen` gives apparent AUC < 1 and an
estimable calibration slope under the defaults and lambda.min.
- [x] R1 `slope_low_auc` caution note when the corrected AUC is in the poor band; `calibration_note` qualified
- [x] R2 `lassologistic_pannen` regenerated (n = 200, overlapping classes): apparent AUC 0.961 (1SE) / 0.974
      (min), ~0.94 in new data, corrected slope 1.64 / 1.06, every bootstrap slope finite, EPV not red
- [x] R3 `reference_note` names each selected factor's reference level
- [x] R4 lambda printed `%.4g`
- [x] R5 data-derived cuts printed and applied as the shortest decimal with identical awards (`.niceCut`),
      disclosed in a `cut_rounded` note; typed cuts untouched
- [x] R6 character/logical predictors become factors (R API)
- [x] R7 eleven option titles sentence case; backend sentences quote the new labels
- [x] R8 CV plot top axis "Non-zero terms", counted with the coefficient table's zero rule (`.pathKept`, shared
      with Variable Importance)
- [x] Codex plan critique adopted: complete-case `droplevels()` + contrasts attribute stripped (an unused
      first level left the dummies collinear against an empty reference), `rlang::hash()` bootstrap cache key
      (sums + index-weighted sums collided), softer R1 wording, WHO grading wording in the generator.
      Declined: an exact 1074-digit grid search for subnormal cuts (marked `ponytail:`), versioning the CV state.
- [x] Verify: tests, red-on-backup, prepare(), document(), gate, i18n, PNG, oracle script

**Results.** Code: `R/lassologistic.b.R`; `jamovi/lassologistic.a.yaml` (titles only); data:
`data-raw/create_lassologistic_test_data.R`, `data/lassologistic_pannen.rda`, `data-raw/non-rda/lassologistic_pannen.{csv,omv}`,
`R/data-datasets.R` → `man/lassologistic_pannen-data.Rd` (the only file `document()` changed). `prepare()` changed no
file (titles are not in `.h.R`). i18n: 14 msgids added, 10 obsolete pruned, all Turkish (299/299 backend msgids),
no other translation changed, `msgfmt -c` clean. Tests: new `test-lassologistic-review-2026-10-12.R` (9 blocks,
all red on the backed-up code and data); five existing tests moved off old behaviour (separation fixture made
synthetic; mean/median/fallback cut tests assert identical awards; M2 serious-warning fixture; M3 hash tamper;
lambda format). 6 lassologistic files + rendering contract + file naming: 132 blocks, 622 expectations, 0
failures/skips. Gate with lassologistic as shipped identical to the normal run (0 blocking). Oracle script
`development-scripts/validate_lassologistic.R` (untracked): cut and lambda rules updated; versus a baseline run on
the pre-change code it has 0 new FAILs and 1 fewer.
- [ ] Oracle script is stale: 31 FAILs predate these fixes (C58 ROC state schema, C20/C27 wording, C18 scale
      note, C14 scaling assumptions, section D 3-level fixture) - refresh it against today's intended behaviour.
- [x] Stale `.git/index.lock` (0 bytes, 15:05) blocked git writes; no git process was running. Removed.
- [ ] Before promotion: the in-jamovi check above, plus the CV plot top axis and the new notes in Turkish.

# enhancedROC — `/fix-function --apply` (2026-10-11, done, uncommitted)

Fresh diagnosis after the release review: wiring script (90 options, 44 results, clearWith, u.yaml enables,
column formats), 14-case edge harness with every output on and every plot rendered, re-run idempotence, timing
(1.7 s all-on, 200 resamples), frozen panel with bootstrap/patient/site. Everything else clean. Three defects;
acceptance: each has a test in `tests/testthat/test-enhancedROC-fix-2026-10-11.R` that fails on the backup
(session scratchpad `backup/`), every enhancedROC test file passes, new msgids translated, `msgfmt -c` clean.
- [x] X-01 Detailed Cutoff Analysis lists pROC's -Inf/+Inf sentinels as "Sampled" cut-offs (every predictor)
- [x] X-02 (F-51) an invalid Partial AUC range is an ERROR that empties every table; make it a WARNING that
      skips only the partial AUC (as impactCutoffs / prevalenceScenarios already do)
- [x] X-03 frozen-panel input errors (`R/enhancedROC-validation.R` stop()s; default empty negative level or model
      version reaches them) put the whole analysis in jamovi's error state in English; show a translated ERROR
      notice instead, like every main-path error
- [x] Verify: new tests red on backup, green after; all enhancedROC tests; i18n; release gate
- Stale TODO item found: frozen context already prints "Not stated" for an empty reference standard.

**Results.** Code: `R/enhancedROC.b.R` only (finite filter before the cut-off sampling; `.partialRangeValues()`
shared by the validation WARNING, `.populatePartialAUC()` and the Methods text; frozen helper errors caught
into an ERROR notice through `.frozenError()`). No yaml changed, so no `prepare()`. i18n: 18 new msgids with
Turkish (`i18nUpdate()` x3, nothing removed, `msgfmt -c` clean on tr/en); one msgid reworded to avoid the
` [0,1]` context-suffix truncation. Tests: new `test-enhancedROC-fix-2026-10-11.R` (3 blocks, all red on the
backup, 36 expectations green); `test-enhancedROC-smoothing-and-pr.R` "fatal validation error" test moved to a
still-fatal input (wrong positive class). Verification: 18 enhancedROC files + gaspath x2 + file-naming +
rendering contract = 22 files, 1799 expectations, 0 failures/errors/skips; release gate with enhancedROC
counted as shipped identical to the normal run (0 blocking, same 10 advisories).

# enhancedROC — `/release-review-function` (2026-10-11, done, uncommitted)

Verdict: ready after minor actions (see the session report). Fixed: frozen-panel AUC-PR now the interpolated
area (`.dvAuprc()` in `R/utils-diagnostic-validation.R`, shared with the main path); frozen tables show labels,
not keys (`.frozenRow()`); INFO notice when Calibration analysis has no measure ticked; mis-cased test file
renamed to `test-enhancedROC-pr-clinical.R` (it had never run under the case-sensitive filter). No yaml changed,
so no regeneration needed. Independent verification script (25/25 against hand formulas / pROC / PRROC / glm) in
the session scratchpad. Release gate with enhancedROC counted as shipped: 0 blocking.
- [ ] Before promotion out of `meddecideT`: check in the jamovi app (notices panel hiding, Turkish panels, the
      two new Reporting checkboxes, Clinical-theme grid on the dark theme); run the updater and
      `Rscript --vanilla tools/submodule_smoke.R` on meddecide; bump `.a.yaml` `version:` (1.0.85 is unreleased
      and carries every 2026-10-11 change).
- [ ] Known limitations kept: F-02 (patient-cluster inference only on the frozen panel; main path WARNs), F-50
      (Youden tie-break convention), F-32/F-52 (documented no-op options), exact McNemar at few discordant
      pairs (blanked below 10), logit DeLong near AUC 1 (WARNs).

# enhancedROC — `/fix-function` of the `/review-function` findings (2026-10-11, done, uncommitted)

Goal: fix every item of the review below, plus (user decision) opt-in checkboxes for Analysis Summary and
Clinical Report, default off. Acceptance: each fix has a regression test in
`tests/testthat/test-enhancedROC-review-2026-10-11.R` that fails on the backup (session scratchpad
`backup-prefix/`); every enhancedROC test file passes; `jmvtools::prepare()` clean; release gate with enhancedROC
counted as shipped identical to the normal run; new msgids extracted and translated to Turkish; `msgfmt -c` clean.
Constraint: `R/enhancedROC-errors.R` keeps an enhancedROC caller (the file-naming test ties it to its owner, and
`enhanced_wrapper_example.R` removal is a recorded API decision), so the handler is fixed, not orphaned.
- [x] Slice 1 (numbers): finite constrained cut-off; constant predictor skipped in the cut-point tables, the
      Detailed comparison cut-point rows and the plots' optimal points (Codex review); two perfect curves
      (DeLong/bootstrap) not tested; NaN cells blanked with reasons (impact, decision, workload, frozen tables)
- [x] Slice 2 (disclosure): blank-cell footnotes survive notes-off; empty notices panel hidden; Rows Excluded
      kept where it was but says "can be analysed" (moving it lost it on ERROR runs - CHANGELOG); seed note on
      Detailed comparison and frozen metrics; HL Methods wording
- [x] Slice 3 (options/UI): `showAnalysisSummary` / `showClinicalReport` (default false; summary also shown with
      Internal validation, which writes there); imbalance `enable:` lines removed; `prepare()`
- [x] Slice 4 (plots, errors.R, cleanup): minor-grid overrides and darkblue annotation; handler drops
      `sys.calls()`/`sessionInfo()`, enhancedROC stops calling it; stale seed comment
- [x] Slice 5 (i18n): wrapped strings; `.choiceLabel()` for option keys; `.metricLabel()`; 80 new + 481 backlog
      msgids translated (enhancedROC untranslated 485 -> 0); `msgfmt -c` clean; 137 sprintf msgstrs run in R
- [x] Verify: see Results

**Results.** Code: `R/enhancedROC.b.R`, `R/enhancedROC-errors.R`; yaml: `.a.yaml` (2 options), `.u.yaml` (2
checkboxes, 2 `enable:` removed), `.r.yaml` (2 visible/clearWith); generated `R/enhancedROC.h.R`,
`man/enhancedROC.Rd`; `jamovi/i18n/*`. Tests: new `test-enhancedROC-review-2026-10-11.R` (13 blocks, 13/13 red on
the backup, green now); narrative-reading helpers opt in (validation, release-2026-10-11, review-fixes,
independent-review-fixes); table-notes helper skips blank-cell footnotes; C29 and the constant-marker test
updated; production pin "can be analysed"; `development-scripts/validate_enhancedROC.R` labels updated.
Verification: 20 enhancedROC/contract/naming/gaspath files, 1721 expectations, 0 failures/errors/skips;
`test-meddecide-library-audit.R` keeps its 9 pre-existing non-enhancedROC failures (psychopdaROC, sequentialtests,
decisioncalculator, MASS); `prepare()` clean (only `enhancedROC.h.R` changed); scoped lintr unchanged (style only);
release gate with enhancedROC counted as shipped identical to the normal run (0 blocking, same 10 advisories).
- [ ] Follow-ups: Turkish backlog uses "AUC" where some yaml titles say "EAA" (catalogue was already mixed); check
      "- None -" and the Turkish panels in the jamovi app; `development-scripts/audit_enhancedROC.R` reads the
      narrative panels with default options (opt in before re-running). Frozen-panel labels: fixed in the
      release review (`.frozenRow()` translates the helper's fixed strings); its `stop()` messages
      (R/enhancedROC-validation.R) still reach the user in English as the analysis error.

## `/review-function` findings (2026-10-11)

Review only, run on the uncommitted 1.0.85 tree after the production pass below. Baseline: 1539 enhancedROC +
rendering-contract expectations pass (0 failed/errors/skips); release gate with enhancedROC counted as shipped is
identical to the normal run (0 blocking); scoped lintr has only style hits; hygiene greps clean. Every item below was
reproduced in R (scripts in the session scratchpad) or read off the code. Line numbers are `R/enhancedROC.b.R`.
- [ ] **Constrained cut-off can be ±Inf** (~1938-1955): with one minimum set, the +Inf row (Sp 1) or the -Inf row
      (Se 1) always qualifies, so the "no cutoff meets your minimums" fallback never fires. aSAH wfns with
      specificityThreshold 0.95 reports cutoff Inf, J 0, Se 0, and the "Clinical Report Withheld" notice then says
      no usable cut-point exists (unconstrained optimum is 3.5, J 0.467). Fix: `& is.finite(cr$threshold)` when any
      minimum > 0.
- [ ] **Notes-off strips the reason for a blank cell** (`.applyTableNotesOption` ~1373-1390): with
      `showTableNotes` off (default) every cell footnote goes, including the one `.blankCells()` adds (McClish pAUC
      ~2972-2980): an empty cell with no explanation. Keep footnotes on cells whose value is "".
- [ ] **Empty notices panel keeps the previous run's content** (`.renderNotices` ~118-120): `setContent("")` does
      not clear jamovi's Html view (see the file's own comment ~419-421). A frozen-model report run ends with no
      notices and still shows the last run's "Analysis Complete" and warnings. Add `setVisible(FALSE)` there.
- [ ] **Imbalance controls greyed out while in use** (`enhancedROC.u.yaml` ~265-272): `imbalanceThreshold` and
      `recommendPRC` have `enable: (detectImbalance)`, but `.checkClassImbalance()` runs every time (~649) and reads
      both (threshold 1.5 raises the WARNING with detectImbalance off). Remove the two `enable:` lines.
- [ ] **NaN cells in the impact tables** (~6164-6178): `nnt`/`nnd` (NB <= 0, Se+Sp <= 1) and `.dvWorkload()` ppv/npv
      (nobody / everybody flagged) are numeric NA, which jamovi prints "NaN". Blank them with `.blankCells()` + note.
- [ ] Two AUC = 1 curves: `roc.test` returns a hard-coded Z 0 / p 1 (pROC warns, jamovi never shows it), printed as
      "Not significantly different" in ROC Comparisons, Statistical Summary and Detailed comparison (~2622, ~2809,
      ~4243). Blank statistic and p with one note when both curves are separated.
- [ ] Constant predictor: the ERROR says no cut-point exists (~1660) but Optimal Cutoffs / Diagnostic Performance
      still print a -Inf row with Se 1, Sp 0. Skip or blank those rows.
- [ ] Seed missing beside seed-dependent results: Detailed comparison AUC p (bootstrap/Venkatraman, ~2667-2676) and
      frozen-model bootstrap intervals (`R/enhancedROC-validation.R:98`, note ~513).
- [ ] "Rows Excluded ... N rows were analysed" is written (~991) before the early returns (~997-1093), so it shows
      beside "Nothing is computed until you do". Move the call to just before `return(data)` (~1097).
- [ ] Methods sentence quotes the requested Hosmer-Lemeshow groups (~3396), not the merged count the HL table shows.
- [ ] Comparative ROC, CROC and hull plots force `panel.grid.minor = "gray95"` after `.plotThemeFor()` (~4616, ~5037,
      ~5132): Classic gets a grid, dark theme a glaring one. Annotation `color = "darkblue"` (~4661).
- [ ] `R/enhancedROC-errors.R`: `clinicopath_error_handler` stores `sys.calls()` and `sessionInfo()` in a
      package-global log (73, 76) and `cat()`s to the console; `validate_clinical_data` warnings are discarded
      (~925). Only three helpers are called (behind `exists()`, ~215/871/1809); the rest are exported but unused.
      Drop the calls (notices already cover each case) and the dead exports.
- [ ] Strings never extracted for translation (separate from the pending Turkish): ~2305, ~2546-2555, ~2727,
      ~2904/2910, ~3272/3276 (raw option keys shown), ~3451-3523, ~4092, ~4324-4385, `.plotMessage` titles/bodies
      (~4537 to ~6076). About 487 enhancedROC references in `tr.po` are still untranslated.
- [ ] Analysis Summary and Clinical Report are `visible: true` with no option (playbook: narrative panels are
      opt-in). Decide whether to add a checkbox; the report also names the highest-AUC predictor without saying it
      was selected from several.
- [ ] Cleanup: stale "one stream" seed comment (~462-467) and the defensive `tryCatch(self$options$seed)` (~471),
      both outdated since per-call `.withSeed()`.

# enhancedROC — `/fix-function` production pass (2026-10-11, done, uncommitted)

Goal: fix every item of the `/check-function-full` audit below. Acceptance: each fix has a regression test in
`tests/testthat/test-enhancedROC-production-2026-10-11.R` that fails on the pre-fix code (backup in the session
scratchpad); every enhancedROC test file passes; `jmvtools::prepare()` clean; release gate (enhancedROC counted as
shipped) 0 blocking; differential harness re-run shows no option regressed to NO-CHANGE.
- [x] Slice 1 (numbers): Venkatraman p floored at (b+1)/(B+1); every resampling call re-seeded (`.withSeed()`)
- [x] Slice 2 (disclosure): one "Rows Excluded" notice; constant-predictor ERROR; class-count / small-n notices once
      per run; all predictors failed -> ERROR; "Analysis Finished with Warnings"; notices sorted by severity with a
      text label; instructions-panel warning channel removed (screening note + user prevalence are notices)
- [x] Slice 3 (wiring): u.yaml enables (bootstrap controls live; comparisonMethod on any comparison; prevalence
      gated; workloadPopulationSize left live - the scenarios use it); `stratifiedBootstrap` in 4 clearWith;
      bad `impactCutoffs`/`prevalenceScenarios` -> WARNING, the three impact tables empty, run continues
- [x] Slice 4 (wording): kept notes `rule`, `cutpoint_optimism`, `venkatraman`, `multiplicity` (plus `seed`);
      the 95% simulation sentence only at 95%; UI labels not option keys; Insufficient Predictors once for all
      three comparison tables; p-value-failure wording; "no interval" not "interval crosses 0.5"; zero-width
      bootstrap interval treated as no interval
- [x] Slice 5 (plots): `clinical` grid in `.plotThemeFor()` for all 12 plots (translucent, no white panel); a
      failed or all-NA band keeps the ROC curve, captioned, with a WARNING raised in `.run()`
- [x] Slice 6 (docs): every option described; seed UI help; bootstrapSamples scope; research preset renamed
      'Research (Youden with Your Minimums)'; runnable `pROC::aSAH` example; stale r.yaml comment
- [x] Verify: see Results

**Decisions for the maintainer.** (1) Kept-with-notes-off list widened from `seed` to five keys - revert in
`.keptTableNotes` if the opt-in decision should stay absolute. (2) Default `clinical` plot theme now draws a light
grid on all 12 plots (it drew a white panel + grid on 3, nothing on 9). (3) Constant predictor is an ERROR.

**Results.** Code: `R/enhancedROC.b.R`; yaml: `jamovi/enhancedROC.a.yaml` (descriptions, example, preset title),
`.u.yaml` (enables), `.r.yaml` (clearWith, comment); generated `R/enhancedROC.h.R`, `R/00jmv.R`;
`jamovi/i18n/*` (58 new msgids + 'Important', all with Turkish; 23 stale dropped). Tests: new
`test-enhancedROC-production-2026-10-11.R` (15 blocks, all red before the fix); updated pins in
`test-enhancedROC-release-2026-10-11.R` (renamed notices; CV oracle seeded per step),
`test-enhancedROC-validation.R` (notice wording), `test-enhancedROC-table-notes.R` (kept keys).
Verification: every enhancedROC test file + rendering contract + gaspath under `load_all()`: 1615 expectations,
0 failures (`test-meddecide-library-audit.R` keeps its 9 pre-existing non-enhancedROC failures, listed below);
new file 15/15 red on the backup code; `prepare()` clean (only `enhancedROC.h.R`, `00jmv.R` changed); release gate
with enhancedROC as shipped identical to the pre-fix run (0 blocking); differential harness 96 specs, NO-CHANGE only
for the documented no-ops and context-bound options; `msgfmt -c` clean; R usage example runs (s100b AUC 0.731).
- [ ] Follow-ups: Venkatraman pair order is not canonical (swapping two predictors changes the permutation draw);
      F-02/F-05/F-50 below are untouched; check the notice panel, the Clinical grid and the
      'Research (Youden with Your Minimums)' label in the jamovi app (JamoviTest after the updater runs).

## `/check-function-full` audit (2026-10-11) — findings the pass above fixes

Differential runs: 86/88 options change output (the two no-ops are the documented F-32/F-52). 9 oracle checks
(pROC, boot, closed forms) all match. Release gate with enhancedROC counted as shipped: 0 blocking. New items only;
F-02/F-05/F-50/F-51 are tracked below. Line numbers are `R/enhancedROC.b.R` unless named.
- [ ] **Venkatraman p = 0.** `.pairTest` (~1380) passes pROC's raw permutation p through; with 200 permutations
      the Statistical Summary says "Highly significant difference (p < 0.001)" (~2738). Floor at (b+1)/(B+1).
- [ ] **Seed does not reproduce a result.** One RNG stream seeded once (~453) feeds every predictor's bootstrap,
      pAUC, comparisons and validation: imaging_score's CI (seed 123) is 0.7810-0.8718 listed second, 0.7794-0.8714
      alone. Re-seed per resampling call.
- [ ] **Excluded rows not disclosed.** "Missing Outcome Values Excluded" (~938) counts only blank/NA-level values
      (2) while Outcome coding shows (missing) 7; with one predictor, rows missing it vanish (400 -> 390) and the
      only statement is a table note stripped by default (`showTableNotes`).
- [ ] **Bootstrap controls greyed out while in use** (`enhancedROC.u.yaml` ~187-196): `bootstrapSamples`,
      `bootstrapMethod`, `stratifiedBootstrap` need `useBootstrap`, yet drive the bands, roc.test bootstrap,
      Venkatraman permutations, the pAUC bootstrap and internal validation. Same shape: `comparisonMethod` enabled
      by `pairwiseComparisons` only; `plotTheme` by `rocCurve` only; `workloadPopulationSize`/`prevalence` live
      while `useObservedPrevalence` makes them inert.
- [ ] **Stale band plot:** `rocCurvePlot` clearWith lacks `stratifiedBootstrap` (bands use it, ~269-271).
- [ ] Notices: rendered in insertion order, severity by colour only (every icon "", type never printed,
      ~115-140); "completed successfully" beside STRONG_WARNINGs and for a constant marker (no constant-predictor
      notice); Low Per-Class Count / Small Sample Size repeated per predictor (~1576/1586); a second, untranslated
      warning channel in `instructions` (~870-876, ~2386-2391).
- [ ] Wording: cut-off rule (>= for higher, pROC midpoint thresholds) never stated, Methods says "observed
      thresholds" (~3253/3261); "95%" hard-coded in the backwards-marker text (~1653); `.()` splices of English
      fragments (~702, ~739, ~1611, ~1816, ~3965, ~5957); option keys shown instead of UI labels (~663, ~1829).
- [ ] `plotTheme` Classic renders identically to Clinical on every plot except the ROC curve (it strips grid and
      border that jamovi's ggtheme already omits, ~3766).
- [ ] Docs: 11 options have no `description:` (utilityThreshold, workloadPopulationSize, prevalenceScenarios,
      validationPanel, validationNegative, referenceDescription, modelVersion, siteID, partitionID,
      validationBootstrap, validationDraws); no `@examples`; two near-duplicate developer docs
      (`vignettes/enhancedROC-documentation.md`, `vignettes/enhancedROC_documentation.md`); stale
      `enhancedROC.r.yaml:11` comment blaming serialization for the HTML notices.

# enhancedROC — `/independent-reviewer` findings: release-review fix pass (2026-10-11, uncommitted)

Report: `development-ideas/enhancedROC-independent-review-2026-10-09.md`. Fixed earlier at `9fc5a9b48`: F-01, F-11,
F-13, F-33, F-35, F-40. Fixed in this pass (analysis 1.0.85; tests `tests/testthat/test-enhancedROC-release-2026-10-11.R`,
37 blocks, each failing on the pre-fix code): F-02 (WARNING only), F-03, F-04, F-05, F-06 to F-10, F-12, F-14 to F-31,
F-34, F-36 to F-48, F-53, plus the Analysis Summary band splice. Decisions taken by the maintainer: Stratified bootstrap
stays off by default (now also governs the comparison test and bands); Sampling design default = Other / unknown;
no-op options documented, not removed.
- [ ] **F-02 follow-up:** patient-cluster inference on the main path (Obuchowski 1997 clustered AUC variance for the
      AUC row and paired comparisons). Today repeated patient IDs only raise a WARNING.
- [x] **F-05 for enhancedROC (2026-10-11 release review):** the interpolated AUC-PR is now `.dvAuprc()` in
      `R/utils-diagnostic-validation.R`, used by the main path and the frozen panel (`.dvScoreMetrics()`).
- [ ] **F-05 for psychopdaROC and precisionrecall:** both still report `.dvPR()`'s PR-space trapezoid
      (`tests/testthat/test-gaspath-validation.R:11` pins .75 for `.dvPR()` itself). Switch them to `.dvAuprc()`
      in their own review passes (their numbers change).
- [ ] F-32/F-52: decide whether to remove analysisType 'comprehensive' and multiClassAveraging (documented as no-op).
- [ ] F-50 (Youden tie-break sign-dependent): optional. F-51 fixed 2026-10-11 (`/fix-function --apply`, X-02/X-03;
      empty/bad impactCutoffs already warned).
- [x] Frozen-model context prints 'Reference standard' as NA when referenceDescription is empty: already
      prints "Not stated" (checked 2026-10-11, `/fix-function --apply`).
- [x] Table notes opt-in (2026-10-11): `showTableNotes` (Output Options > Tables, default off). With it off,
      `.applyTableNotesOption()` (on.exit in `.run()`) strips every table note except `seed` and every cell footnote.
      Tests: `test-enhancedROC-table-notes.R`; note-reading tests pass `showTableNotes = TRUE`. 1474 enhancedROC
      expectations pass; release gate identical with enhancedROC counted as shipped; rendering contract passes.
- [ ] Turkish for the new/changed enhancedROC msgids (incl. the "Table notes" option title/description); check the notices and the Outcome coding table in the jamovi app
      (JamoviTest after the updater runs).
- [ ] `development-scripts/validate_enhancedROC.R` and `audit_enhancedROC.R` pin pre-1.0.85 behaviour in places
      (AUC-PR trapezoid, OVR band, bootstrap limits with one case): refresh before re-running them.
- [x] `test-meddecide-library-audit.R` (9 failing blocks) and `test-zzz-meddecide-release-20260921.R` (2) fixed
      2026-10-11. Code: psychopdaROC checkbox title "Show interpretation and procedure notes" -> "Interpretation
      and procedure notes" (+ Turkish); stale `@importFrom MASS ginv` removed from `R/psychopdaROC.b.R` (NAMESPACE
      loses `importFrom(MASS,ginv)`; crosstable calls `MASS::ginv`, MASS stays in Imports). Tests (behaviour
      changed on purpose, pins were stale): sequentialtests agrepl helper; psychopdaROC AUC clearWith (+4 real
      inputs); meta-analysis refusal instead of a forest-plot redraw; `run = TRUE` (+ `negativeClass`) for
      intensive psychopdaROC options; decisioncalculator bal.acc/F1 in advancedMetricsTable; msgid conversion
      regex without the space flag ("95% interval"); explicit positive/negative pair with an exclusion notice
      instead of one-vs-rest; a Cell kept whole for its footnotes. Both files: 251 expectations, 0 failures.
- [ ] Pre-existing, unrelated (same failure with the old NAMESPACE): `test-crosstable2.R` "object 'NAgroup' not
      found" inside `crosstable2()` (a third-party table call). Not investigated.
- [ ] meddecide sibling: MASS stays in its DESCRIPTION Imports. Do NOT add a `prune_imports` entry: parked
      `clinicalscore` (meddecide[TPD]) uses MASS, so it is needed on promotion.

# enhancedROC + psychopdaROC — fix all `/validate-function` findings (2026-10-09, done, uncommitted)

Source: `development-ideas/enhancedROC-validation-2026-10-09.md` (verdict NOT VALIDATED, VAL-enhancedROC-01..26).
Acceptance: every VAL finding fixed or answered; the positive class is never taken from level order in either
analysis (only a numeric 0/1 outcome defaults to 1); a new **Outcome coding** table in both analyses shows which
level is positive, the counts, and how each predictor was read; `tests/testthat/test-enhancedROC-validation.R` has
no open-defect skips; `development-scripts/validate_enhancedROC.R` exits 0 twice; ROC test files pass.

- [x] Schema: yaml (both analyses), `00refs.yaml`, shared `.rocOutcomeCoding()`/`.rocLabel()` in `R/utils.R`, `prepare()`
      (two clean runs; only `enhancedROC.h.R`, `psychopdaROC.h.R` and `00jmv.R` regenerated)
- [x] enhancedROC backend E1-E16 (positive class, CROC, plot paths, intervals, comparisons, narrative, Youden ties,
      calibration scale, decision/impact curves, internal validation, ties note, imbalance, multi-class CIs, hull)
      (5 agents; plan amended after an independent Codex review: `predictionScale` replaces the planned
      `calibrationScale`, blank cells are "" + footnote, LR bands per Jaeschke 1994, exact Youden ties)
- [x] psychopdaROC parity PS1-PS8 (no guessing, Outcome coding table, notes that point to Positive class, plot paths)
- [x] Tests: existing ROC tests updated, validation tests unskipped, psychopdaROC pins rewritten (0 failures/0 skips
      in every ROC file; 4 pre-existing failures in test-meddecide-library-audit.R belong to sequentialtests/decisioncalculator)
- [x] Adversarial review: 96-agent workflow (42 findings, 41 confirmed and fixed) + a targeted second round
      (5 more, fixed); every fix has a regression test that fails on the code before it
- [x] Release gate with both analyses counted as shipped: 0 blocking, no new advisory for either analysis
- [x] Validation script run A: 411 checks, 411 PASS, 0 FAIL (Python oracle available)
- [x] Validation script run B: 411/411 PASS, matrix identical to run A; `devtools::document()` (only the two Rd
      pages changed); `jmvtools::i18nUpdate()` (66 Turkish strings of removed/reworded enhancedROC text dropped;
      563 ROC msgids untranslated)
- [x] CHANGELOG.md lessons (6 entries); vignettes (enhancedROC/psychopdaROC developer docs) updated

**Results.** Code: `R/enhancedROC.b.R`, `R/psychopdaROC.b.R`, `R/utils.R` (`.rocOutcomeCoding()`, `.rocLabel()`),
`R/enhancedROC-errors.R`; yaml for both analyses + `jamovi/00refs.yaml` (+11 references); generated `.h.R`/`00jmv.R`.
Tests: every ROC test file 0 failures / 0 errors / 0 skips (`test-enhancedROC-validation.R` 304 expectations,
`test-psychopdaROC-release-review.R` 240); the only failures in the run are 4 pre-existing ones in
`test-meddecide-library-audit.R` (sequentialtests, decisioncalculator - not ROC). Not done: Turkish translations of
the new msgids; viewing the Outcome coding table in the jamovi app itself (the options panels of both analyses
render cleanly in jamovi's client via `tools/ui_harness/render_ui.sh`).

Follow-ups found on the way (not in this task's scope):
- [ ] **Sawtooth ROC lines elsewhere (VAL-02 shape).** aivalidation, clinicalprediction, clinicalvalidation,
      classification, modelperformance, mlpathology, stagemigration, timeroc, treeadvanced, treemedical,
      multiclassdiagnostics and nogoldstandard draw pROC `$specificities` order; wherever that reaches
      `geom_line()` (which sorts by x only) the curve zig-zags inside tied runs. Order by (FPR, TPR) or use
      `geom_path()` on an ordered path. Check each.
- [ ] **enhancedROC McNemar with few discordant pairs** uses the asymptotic test (guard at 10 pairs); an exact
      (mid-p) McNemar is preferable at small counts (Fagerland, Lydersen & Laake 2013).
- [x] `jamovi/enhancedROC.r.yaml`: clinicalImpactTable and decisionImpactSummary listed `prevalence` and
      `useObservedPrevalence` twice in `clearWith` (tidied 2026-10-09).
- [ ] **timeroc (draft) Venkatraman comparison ignores direction** (`R/timeroc.b.R` ~440): pROC's paired
      Venkatraman test ranks the raw predictor and only warns about mixed directions; enhancedROC now hands it
      the same curve read '<' (`.pairTest`). Apply the same before promoting timeroc.
- [ ] **`.dvScoreMetrics` separation check** (`R/utils-diagnostic-validation.R` ~126) uses a fitted-value
      tolerance (1e-8), the heuristic enhancedROC's calibration slope dropped for an exact overlap test on the
      fitted logits (Albert & Anderson 1984). Not reviewed here; check the frozen-model panel.
- [ ] **decisioncurve `setContent('')`** (~1084) resets an Html item the same way enhancedROC used to; check
      whether a stale panel survives a run that returns early.
- [ ] **Logit-transformed DeLong interval** for a single AUC near 1 (better small-sample coverage than the
      plain DeLong interval). enhancedROC now warns instead (n_min < 30 or n_min * (1 - AUC) < 6); an
      alternative interval is a feature, not a fix.
- [ ] **Docs disagree on setNote() bold.** CLAUDE.md and `vignettes/jamovi_tables_guide.md` say `b`/`strong`
      are honoured in table notes; the installed jamovi 28.3.0 client (`resultsview` renderFooter -> allow-list
      em/i/sub/sup) unwraps them (text kept, bold lost). The ROC notes now use `<i>`. Check in the app, then
      correct whichever is wrong (CLAUDE.md is maintainer-owned).

# sequentialtests (meddecide) — `/release-review-function` (2026-10-08)

Verdict: ready after minor actions. Fixed: `pc` table cells that jamovi rounds to 100.0 %/0.0 % now carry a
footnote with the value (COVID/HIV examples' combined specificity 0.9995); formulas panel no longer prints
`1e-04`. 827 expectations, 0 failures (baseline 814); 1,260/1,260 enumeration-oracle checks; epiR agrees to
6 dp; 96/96 Turkish runs; release gate adds 0 hits with the analysis counted as shipped.

- [x] **`/security-audit-function` (same day):** syntax-pane break-out through the free-text test names fixed
  with a `.sourcifyOption` override (cotest idiom); regression test SEC-01. No other finding.
- [x] **`/fix-function --apply` (same day):** flow-diagram test names longer than the 12-character wrap width
  ("Immunohistochemistry") ran out of their box and across the arrows; now drawn proportionally smaller
  (`.labelSize`), regression test FF-01. 843 expectations, 0 failures; 400 renders (4 themes) clean.
- [ ] **Run `jmvtools::i18nUpdate()`**: new msgid "Rounded for display: the value is {value}, not {bound}."
  is in `tr.po` (translated) but not yet in `catalog.pot`/`en.po`.
- [ ] **Run the updater, then test in jamovi** (JamoviTest copy predates today's fixes). The options panel
  could not be rendered headlessly (`render_ui.sh`: `require is not defined`, the events.js blind spot), so
  check the Cost Analysis box and the table footnotes in the app.
- [ ] **NEWS.md** has none of today's user-visible changes (test-order notice, schematic axes, cost options
  moved into their own box, rounding footnotes). Add them with the version bump.
- [x] **DELETED 2026-10-08 at the maintainer's request.** **`inst/examples/sequentialtests_example.R` is broken and contradicts the analysis.** 8 of its 22 calls
  pass `show_nomogram = TRUE` (error: unused argument); one passes `prevalence = 0.0001` and
  `test2_spec = 0.999` (out of bounds); it says the presets are "based on published test characteristics"
  and describes a Fagan nomogram; its arithmetic is wrong ("99.5%" for 0.9995, "~95%" saving for 86%).
  Unreferenced and not shipped to meddecide. Delete it or rewrite it.
- [ ] **Sensitivity/specificity are capped at 0.99.** Real assays (HIV Ag/Ab specificity about 99.5-99.8%)
  cannot be entered, and at low prevalence PPV depends heavily on that third decimal. Raising `max:` is a
  design decision: it touches the ">= 99%" notices, the "within 1e-4 of the ends" invariants and the
  bounds tests.
- [ ] Plot colours are fixed Okabe-Ito with no "jamovi (follow global)" choice (review guide §23). Advisory.

# jamovi submission/update process (dev.jamovi.org) — follow-ups from the docs update (2026-10-08)

Docs done: review guide §30, patterns guide (datasets, distributing), vendored `tuts0110`/`tuts0111`/`submit.md`,
gate (`check_license` AGPL, `check_artifacts` build/dist, `check_dataset_descriptions` contract) +
`tools/test_release_gate.py`. Measured, not fixed — each is a user decision:

- [ ] **Transitive AGPL-3 in shipped builds**: meddecide ships `pander` (via `epiR`), ClinicoPathDescriptives
      ships `RhpcBLASctl` (via `bigutilsr`). The library rejects AGPL-3 as a module licence. Ask the jamovi
      team whether a transitive AGPL package blocks a listing, or replace the importer.
- [ ] **`.gitignore` lacks `dist/`** in all five submodules (official requirement: `build/`, `dist/`, `*.jmo`).
      Nothing is committed today; one line per sibling.
- [ ] **Version scheme is not SemVer**: `1.0.83.06` has four components and a zero-padded part. The docs
      ask for SemVer, and how jamovi orders four-part versions is unmeasured. A change touches the updater
      and all five modules.
- [ ] **`document_module_omv()` derives `name` from the file stem**, so two `.omv` sharing a stem get one
      `name`, which must be unique. The gate now FAILs it; the generator still produces it.
- [ ] **PII audit of the 17 shipped example datasets** (they are public downloads); not done.
- [x] **Licence strings disagree.** FIXED 2026-10-08: all six repos now `GPL (>= 2)` / `GPL-2.0-or-later`
      (umbrella DESCRIPTION, CITATION.cff, codemeta.json, three tutorial pages; four sibling CITATION.cff). The five `DESCRIPTION`s say `GPL (>= 2)`, but `CITATION.cff` says `GPL-2.0`
      (the deprecated SPDX id, which means *only*) in jjstatsplot, jsurvival, meddecide and OncoPath;
      only ClinicoPathDescriptives has the correct `GPL-2.0-or-later`. The umbrella is `GPL-2` /
      `GPL-2.0-only` since 2025-06-15 (dfa2f872d), which conflicts with the 176 GPL-3/LGPL-3/Apache-2.0
      packages it imports. It is not submitted, but `GPL (>= 2)` there would match the submodules.

# decisioncalculator — `/fix-function decisioncalculator --apply` (2026-10-08)

Acceptance: the in-house interval rows survive an epiR failure; an empty target-prevalence list raises
a notice; no displayed fallback is a literal 0; normal output is byte-identical to HEAD.

- [x] LR+/LR-/DOR/Youden/NNDx intervals filled from the in-house computation, not via epiR's row names
- [x] INFO notice when `prevalenceScenarios` is empty
- [x] Unreachable `else 0` fallbacks (Sens, Spec, accuracy, prevalence) are `NA_real_`
- [x] Regression tests FF-01 (epiR mocked to fail) and FF-02, in `test-decisioncalculator-validation.R`
- [x] Verify: parse; 7 test files; differential against HEAD; release gate
- [ ] **Translations:** 2 new and 4 reworded msgids (epiR-missing, epiR-error, could-not-be-matched,
  some-could-not-be-matched notices; "No target prevalences" notice). Run `/prepare-translation decisioncalculator`.
- [ ] Run the updater before testing in jamovi (JamoviTest copy predates this fix).

**Results.** `R/decisioncalculator.b.R` only (no YAML change, so no `prepare()` needed). The interval block
now fills `epirTable_number` from `own` whenever counts are integers. epiR feeds only `epirTable_ratio`,
which removed the label lookup, both subset frames and the copy loop (two TODOs cleared). Verified:
1,746 expectations, 0 failures (baseline 1,735). FF-01 and FF-02 failed before the fix. A differential over
56 tables × ci × pp with every display option on found 0 differences from HEAD. The same harness does
detect the new notice. Release gate run with decisioncalculator counted as shipped: output identical to
the normal run (0 blocking), so it adds 0 hits.

# decisioncalculator — `/release-review-function` (2026-10-07)

Verdict: ready after minor actions. Fixed: counts in the sparse-group and cohort notices printed "1e+05"
(cohort one from GUI integer input too). 1,729 expectations, 0 failures; 90/90 independent oracle checks;
release gate adds 0 hits with the analysis counted as shipped; options panel renders in the jamovi client.

- [ ] **Run the updater before testing in jamovi:** `../JamoviTest/R/decisioncalculator.b.R` predates
  today's fixes (degenerate-row LR rule, inversion guard, this fix). Then `Rscript --vanilla
  tools/submodule_smoke.R ../JamoviTest`.
- [ ] **Sample prevalence < 5% is a STRONG WARNING at any n** (`R/decisioncalculator.b.R`, ~line 508; same in
  `R/decision.b.R:1113`). At 300 positives in 10,000 it says the predictive values "may be unstable".
  Decide for both analyses together: gate STRONG on a small positive or negative group (or the PPV
  interval width), else WARNING. Pinned by `test-decisioncalculator-validation.R` ("stays a STRONG WARNING").
- [ ] **CIs are off by default** (`ci: false`, as in `decision`); STARD 2015 item 24 asks for them. User call.
- [ ] Developer doc `vignettes/decisioncalculator-documentation.md` (2026-08-29) lacks the workload options
  and the `screeningWorkload` result.

# decisioncalculator — `/review-function` action items (2026-10-07)

Acceptance: a never-positive (TP = FP = 0) or never-negative (TN = FN = 0) table shows no LR+/LR-/DOR value and
draws no nomogram, with the reason on screen; regression tests use UNEQUAL groups (n1 != n0), which the old code
fails; the five minor TODOs are cleared; all decisioncalculator tests pass; parse + prepare() clean.

- [x] Codex plan review of the degenerate-row fix (core rule confirmed; four refinements taken)
- [x] Degenerate test row: LR/DOR not estimable, Fagan declines with the right reason, summary sentence, notices
- [x] Regression tests (0/0/10/100 and 10/100/0/0; old code gives 9.18)
- [x] Minor: pp extreme prevalence -> INFO; counts printed without "1e+05"; drop unused tibble step;
      invalid cut-off scenario keeps the computable rows; stale Fagan comment
- [x] `.u.yaml` group headings in Title Case
- [x] Sibling check: decision NOT AFFECTED, cotest / screeningcalculator NOT APPLICABLE (bounded inputs)
- [x] Verify: parse, all test-decisioncalculator* files, probe script, prepare()
- [x] `/prepare-translation decisioncalculator`
- [x] CHANGELOG entry (balanced degenerate fixtures hid the artifact)
- [ ] **screeningcalculator (latent, unreachable today):** `R/screeningcalculator.b.R:141-143` sets LR+ to Inf
  whenever spec == 1, footnoted "Infinite (perfect specificity)"; with sens == 0 that is 0/0. Inputs are bounded
  to 0.01-0.99, so it only matters if the bounds are ever widened. Return NA + "not estimable" then.
- [ ] Turkish in-app review under the Turkish locale (85 machine-drafted entries).

**Results.** `R/decisioncalculator.b.R`: degenerate-row rule after the DOR, every LR consumer (footnotes,
interval rows, both Fagan explanations, summary, notices); INFO grading for a supplied prevalence (notice and
about panel); `base::format` for counts; unused tibble step removed; partial cut-off table. `.u.yaml`: four
headings in Title Case. Tests: 4 new blocks in `test-decisioncalculator-validation.R`, 3 pinned expectations
updated (supplied-prevalence grade and two reworded sentences). Catalogs: 63 added / 26 removed msgids, all
decisioncalculator-only, 85 Turkish entries filled. Verified: 7 test files, 1,727 expectations, 0 failures;
probe of the fixed cases; nomogram renders for normal, zero-cell and J = 0 tables; lintr unchanged (3 style
hits); `msgfmt -c`; `prepare()` exit 0 with no generated-file change.

# decisioncalculator (meddecide) — `/fix-function decisioncalculator --apply` (2026-10-07)

VAL-decisioncalculator-01..11 from `development-ideas/decisioncalculator-validation-2026-10-06.md` are fixed;
post-fix evidence in `development-ideas/decisioncalculator-validation-2026-10-07-postfix-matrix.csv`.
Deferred, with reasons:

- [ ] **Zero-cell correction rule differs from `decision`.** Here every ratio is computed on the all-cells
  +0.5 table when any cell is zero. `decision.b.R` corrects only the ratio whose own formula holds the zero.
  So TP 10, FP 10, FN 0, TN 10 gives LR+ 1.909 here and 2.0 there. This is an estimator choice, not a defect,
  and changing it moves the nomogram inputs (the plot passes corrected Sens/Spec), so it needs its own pass.
  Raised by the Codex plan review.
- [ ] **Translations:** reworded `.()` strings (zero-cell notice and notes, cut-off sentences and notes, the
  new method and design notes, `.pct` callers) have no `tr.po` entry. The release gate lists the stale
  msgids. Run `/prepare-translation decisioncalculator`. The catalogs were already dirty from other work, so
  they were not touched here.
- [ ] **Possible enhancement:** for genuinely nested thresholds on one marker, the marginal counts identify
  the discordant counts, so a paired (McNemar-type) comparison of the scenarios' sensitivities and
  specificities is computable. The table now says that no paired test is performed.

# Cure-model article implementation follow-ups (2026-10-04)

The supported P0–P4 estimation paths and verification are described in
[the implementation guide](literature/putter-andersen-2026-implementation.md).
Unsupported legacy options are hidden or explicitly rejected; no substitute statistics are reported.

- [ ] Design and independently validate a joint likelihood for interval-censored recurrence with competing death.
- [ ] Add validated life-table matching and future population-hazard integration before reporting expected and observed all-cause survival from relative-survival fits.
- [ ] Treat semi-Markov/clock-reset, shared transition effects, frailty, and predictive cross-validation as separate extensions with statistical reference checks.
- [ ] Complete interactive jamovi/OMV persistence and installed-submodule release checks before promoting these testing/draft routes.

# syntax pane: Variable options exported unquoted, module-wide (2026-10-05)

jmvcore's `OptionVariable$valueAsSource` returns the bare name, so `asSource()` emits `x = HPV DNA`
(does not parse; a crafted column name becomes live code in a snippet users copy). Fixed by a
`.sourcifyOption` override (`encodeString(value, quote = '"')`) in decisioncombine, decisioncompare,
tableone and nogoldstandard only; 369 `.a.yaml` declare a Variable option.
- [ ] Sweep: for each analysis with Variable/Variables/Level options, `parse(text = analysis$asSource())`
      with a column named `HPV DNA`; add the override where it fails (Variables need `vars()` handling)
- [ ] Consider asking jamovi to quote in `OptionVariable$valueAsSource` upstream instead

# allowNone multi-test slots: is a variable without its level dropped silently? (2026-10-05)

Found in `nogoldstandard` (`/release-review-function`, CHANGELOG 2026-10-05): with `allowNone`, a test
variable whose positive level is unset was skipped without a word, so the analysis ran on fewer tests than
the user selected. Out of scope there; same multi-slot shape here:
- [ ] `decisioncompare` (8 allowNone Levels): run with one test variable selected and its positive/negative
      level unset; expect a notice naming the slot, not a silent smaller comparison
- [ ] `decisioncombine` (2 allowNone Levels): same probe

# decisioncompare (meddecide) — `/check-function decisioncompare --profile release` (2026-10-04, session `clinicopathjamovimodule-b2`)

Target: the working tree, including the uncommitted "explicit binary mapping" pass (analysis 1.1.0,
`referenceType`, shared untracked `R/utils-diagnostic-comparator.R`). menuGroup already `meddecideT`.
Supersedes the unfinished 2026-10-02 block below. Acceptance: every decisioncompare suite and the
meddecide audit green; `prepare()`/`document()` clean; release gate with decisioncompare as shipped
identical to the normal run; every decisioncompare msgid has Turkish.
- [x] Baseline: parse OK; 13 decisioncompare suites 1416 expectations green; wiring map (36 options,
      33 results) all used; static library greps clean
- [x] Codex read-only review of the diff (`codex exec`, scratchpad `codex_review.txt`)
- [x] F1 stale `pp` leaks into consensus/method: false "Prevalence Source" notice, CI box stuck
      disabled; a pp+ci pair can deadlock both checkboxes (`.validateInputs`, `.u.yaml`)
- [x] F2 comparatorDifferences `p`/`adjusted` lack `format: zto,pvalue`
- [x] F3 `test-meddecide-library-audit.R` decisioncompare block calls without negative levels
- [x] F4 119 decisioncompare msgids without Turkish (59 backend from the IR-01 pass and this pass,
      plus yaml strings) - filled, `msgfmt -c` OK
- [x] F5 developer docs (`vignettes/decisioncompare*-documentation.md`) predate referenceType/levels
- [x] F6 CollapseBox `Reference interpretation` not Title Case (gate, decisioncompare as shipped)
- [x] F7 R6-method strings in the comparator/level-mapping code bypassed `.()` (Codex P3)
- [x] Regression tests (`test-decisioncompare-release-check.R`); `prepare()` (only decisioncompare.h.R
      changed); `i18nUpdate()` x2; `document()` (no man/NAMESPACE change)
- [x] Verify. At 18:34, before the external edits: all 13 earlier decisioncompare suites, the meddecide
      audit, comparator and decisioncombine suites green. Isolated copy of the 18:39 tree with prepare():
      release-check 37/37 green; 3 failures, none from this pass (below).
- [x] Second pass (after the other agent finished, 18:59): review workflow (109 agents: 5 finder
      dimensions, dedup, 3-lens adversarial verify, critic) - 30 confirmed / 3 refuted. All fixed
      except #25 (hand-set analysis version 1.1.0 vs updater stamping - user decision).
      Documentation agent fixed the 14 help-page examples, Example 6, docs and the testing doc.
      Fix-verification workflow (71 agents) - 18 confirmed, all fixed except #16 (accepted: the
      pp+ci error after a mode round-trip is actionable and both boxes can be unticked).
      Shared helpers gained optional translated `text`; decision/pathagreement keep English.
      `decision` touched only for 2 labels (audit/gate). Verify: prepare (decisioncompare.h.R +
      derived 0000.yaml only), i18nUpdate + Turkish (635/635), msgfmt, document, suites, gate.
- [ ] Follow-ups: `decision`/`pathagreement` could pass translated `text` to the shared
      helpers too; `diagnosticsamplesize.b.R:454` entity FAIL; analysis version policy (#25).
- [x] RESOLVED - external agent finished; its work is reviewed above. Original note: from 18:35 an agent outside Claude Code (Antigravity IDE Codex; not in
      ListAgents; session `-da` confirmed it is not the writer) is adding "validation provenance" to
      decisioncompare and sibling analyses: 6 options (`showValidationContext`, `cohortRole`,
      `samplingDesign`, `thresholdSource`, `modelVersion`, `analysisUnit`), `validationContext` table,
      `R/utils-diagnostic-validation.R`. In the shared tree `.h.R` lacks `validationContext`, so every
      run errors until it runs prepare(). In the copy:
      - `pprob` bounds widened to 1e-9..1-1e-9, which breaks edge-cases "validates prevalence bounds".
      - Its Bool label fails the meddecide audit "state labels rather than action labels".
      - CollapseBox "Validation provenance" is not Title Case.
      - `validationContext` rows are built in `.run()`.
      Re-run this check once that work settles.
- [x] NEWS.md, CHANGELOG.md
- Follow-ups (not this pass): shared helper `R/utils-diagnostic-comparator.R` text is English-only
  (file-level helper cannot call `.()`, so the three callers must pass translated labels);
  `diagnosticsamplesize.b.R:444` `&minus;`/`&times;` fails the entity contract (other in-flight work).

# decisioncompare (meddecide) — `/check-function decisioncompare --profile release` (2026-10-02)

Release profile: every production flag plus external comparison, comprehensive validation, all tests,
documentation completeness and a release checklist. menuGroup is already `meddecideT` (no change).
Inputs: the independent review `development-ideas/decisioncompare-independent-review-2026-10-02.md`
(IR-01 S2, IR-02 S3, IR-03..07 S4, all open) and the follow-ups below. Baseline (before any edit):
`development-scripts/audit_decisioncompare.R` 344 checks, 332 PASS / 9 FAIL / 3 BLOCKED, identical to
the review's matrix (run from a scratchpad copy, so the review's matrix file is untouched).
Acceptance: the audit's 9 FAILs pass; the validation script and every decisioncompare suite are green;
`prepare()` and `document()` are clean; the release gate with decisioncompare counted as shipped
matches the normal run; every new msgid has Turkish.
- [ ] Check workflow: 11 dimensions (args, outputs, variable safety, labelled, validation, UI,
      placeholders/welcome/gate, i18n, docs/data/tests, external, narrative), two verifiers each
- [ ] Split agreed 19:55 with peer session `clinicopathjamovimodule-cf`: by the user's request it runs
      `/fix-function` for IR-01..IR-07 (with t1, t6 and t8) and extends
      `test-decisioncompare-validation.R`. It owns the narrative, comparison, CI-label, level-handling and
      heatmap functions until it says "done". This pass keeps the check dimensions plus t3 (Cochran glossary),
      t4 (liberal-Q disclosure), t5 (Cochran sapply drop) and t7 (strata order), and keeps
      `prepare()`/`document()`/`i18nUpdate()`/Turkish. No writes to `decisioncompare.b.R`/`.a.yaml`/`.r.yaml`
      before the handoff.
- [ ] Fix confirmed in-scope check findings outside the peer's functions
- [ ] Regression tests for every fix (`test-decisioncompare-release-check.R`)
- [ ] `i18nUpdate()` + Turkish for new msgids; `prepare()`; `document()`
- [ ] Verify: audit script, validation script, decisioncompare suites + meddecide audit + zzz contracts,
      release gate (decisioncompare as shipped), parse
- [ ] NEWS.md, CHANGELOG.md, release checklist and verdict

# decisioncompare (meddecide) — `/fix-function decisioncompare --apply` for IR-01..IR-07 (2026-10-02, session `clinicopathjamovimodule-cf`)

Source: `development-ideas/decisioncompare-independent-review-2026-10-02.md`. Ownership (agreed with
`clinicopathjamovimodule-c0`): the narrative, comparison, CI-label, level-handling and heatmap functions
in `decisioncompare.b.R`, the diffTable `p` column in `.r.yaml`, and the `mcnemarMethod` help in
`.a.yaml`. No `prepare()`/`document()`/`i18nUpdate()`/`.po` edits in the shared tree: verification runs
in an isolated scratchpad copy where `prepare()` is run. Backups: scratchpad `backups_20261002_1952`.
Acceptance: the audit script's 9 FAILs pass and its other 335 checks stay unchanged; every
decisioncompare suite is green in the isolated copy; new regression tests are in
`test-decisioncompare-validation.R`.
- [x] Codex plan (CLAUDE.md step 1); reconcile with the audit's proposed fixes
- [x] IR-01 (S2) direction of significant pairs + ranking-conflict sentence (Summary, Report, Descriptive)
- [x] IR-02 (S3) per-class McNemar p in diffTable (`p` column, Accuracy row blank) + prevalence caveat
- [x] IR-03 (S4) Clopper-Pearson named in Methods and in an epirTable note
- [x] IR-04 (S4) half-up rounding in every copy-ready number (1 dp %, 2 dp LR)
- [x] IR-05 (S4) epiR labels: false positive rate / false negative rate
- [x] IR-06 (S4) NA level (`addNA`) treated as missing in level counts and missing counts
- [x] IR-07 (S4) heatmap reference row keyed by a reserved key; label translated at draw time
- [x] t1 tie wording; t6 Differences footnote wording; t8 `mcnemarMethod` help (10-100 pairs)
- [x] Update other decisioncompare test assertions broken by wording changes (list them in the handoff)
- [x] Verify in the isolated copy: parse, `prepare()`, audit script, all decisioncompare suites
- [x] NEWS.md + CHANGELOG.md entries
- [x] Adversarial review of the diff (4 lenses + refuters); its S2 (unscoped "not significant" in the
      Descriptive report beside significant per-class tests) fixed. Handoff overtaken: peer `c0` ended and the
      user committed both passes (c70e5f5ef, b063b98b0, 2026-10-03)
- [x] Re-verified against committed HEAD 0ec8e446e (2026-10-04, clean `git archive` copy): audit 346 PASS / 0 FAIL /
      3 BLOCKED after re-basing 7 Cochran expectations on the exact conditional p the Oct 3 pass introduced
      (module helper = brute force over 3^m and an independent multinomial oracle); validation script FAILs were
      stale expectations (footnote wording, heatmap keys, "Q =" wording, M6 exact p) - updated, 1151/1151 PASS
- [x] `/validate-function decisioncompare tests=write` - report `development-ideas/decisioncompare-validation-2026-10-04.md`;
      10 new regression tests in `test-decisioncompare-validation.R` (each fails on the pre-fix source)

# decisioncompare (meddecide) — `/fix-function decisioncompare --apply` (2026-10-01)

Source: `development-ideas/decisioncompare-validation-2026-10-01.md` (NOT VALIDATED: 1 S1, 1 S2, 7 S3, 5 S4).
menuGroup `meddecide` -> `meddecideT` for this pass (move it back after testing). Backups: scratchpad
`backup-fix-decisioncompare-20261001-181600`. Acceptance: every skip-guarded test in
`tests/testthat/test-decisioncompare-validation.R` live and green; the validation script ends with 0 FAIL;
existing decisioncompare suites and the meddecide audit test green; `prepare()` clean with only
`decisioncompare.h.R` changed.
- [x] VAL-01 (S1) winner sentence from the paired cells, paired accuracies and n (Summary + Report)
- [x] VAL-02 (S2) LR+ / LR- not estimable at 0/0 (never positive / never negative)
- [x] VAL-03 `.sourcifyOption`: Variable and Level options as escaped string literals
- [x] VAL-04 one p formatter for copy-ready text ("< 0.001")
- [x] VAL-05 Methods names Cochran's Q, Holm, continuity correction, Newcombe; sentences carry n and the difference CI
- [x] VAL-06 logit OPA row at 0% / 100%: footnote the Clopper-Pearson fallback
- [x] VAL-07 Bayes formula footnotes when a prevalence is supplied
- [x] VAL-08 no ranking sentence when no balanced accuracy is estimable
- [x] VAL-09 LR from counts, band comparisons with tolerance
- [x] VAL-10 radar LR axes continuous and symmetric
- [x] VAL-11 difference table states first-minus-second
- [x] VAL-12 multi-level checks count observed levels
- [x] VAL-13 heatmap fill scale after `ggtheme`
- [x] VAL-14 `ciMethod` description; sparse-class notice when `pp` is on
- [x] menuGroup T suffix; `prepare()`; `document()`
- [x] Verify: validation tests unskipped, validation script, decisioncompare suites, meddecide audit, release gate
- [x] NEWS.md entry; CHANGELOG.md lesson
- **Results.**
  - **Regression tests.** `test-decisioncompare-validation.R` has 30 tests and 168 expectations,
    all green. With the pre-fix class swapped into the namespace in memory, exactly the 13 defect
    tests fail and the 17 baseline tests pass.
  - **Suites.** All seven `test-decisioncompare*.R` files, `test-meddecide-library-audit.R` and the
    three zzz contracts: 142 tests, 542 expectations, green.
  - **Validation script.** The post-fix run (R = 2000) gives 896 of 896 PASS. Against the pre-fix
    matrix, 24 rows went FAIL -> PASS and no PASS row changed value.
  - **Generation.** `prepare()` changed only `decisioncompare.h.R` and `0000.yaml`; `document()`
    changed only `decisioncompare.Rd`.
  - **Release gate.** With decisioncompare counted as shipped: identical to the normal run,
    0 blocking.
  - **Codex plan review.** Six refinements were applied (see the report's "Fix status").
- [x] `/prepare-translation decisioncompare` (tr). Plan: `i18n-plans/decisioncompare-tr-translation-plan.md`.
  - **Wrapped.** Wrapped the comparison label `{first} vs {second}` (row keys stay English), the
    heatmap "Gold Standard" label (state key unchanged), the 3-test Cochran summary as two complete
    msgids, and `fmt_pct()` as `.("%.1f%%")` so Turkish gets `%85.0`. The Edit tool had decoded a
    typed backslash-u escape for the chi-squared sign into the literal character; the escape was
    restored, and `showNonASCIIfile()` gives 0. The tool layer does the same in Bash heredocs,
    raw strings included, so build such escapes from code points (`chr(92) + 'u03C7'`).
  - **Catalog.** Filled 282 Turkish msgstr, so decisioncompare is 472/472 (was 190/471).
    `i18nUpdate()` changed decisioncompare entries only, and `msgfmt -c` is OK.
  - **Release gate.** With decisioncompare gated as shipped, the output is identical to the normal
    run.
  - **Turkish runtime smoke.** 11 fixtures with every panel on: 0 errors, 0 English R-side
    fragments, 0 sprintf residue.
  - **Tests.** 139 tests and 631 expectations, all green.
- [x] `/update-refs decisioncompare` and `/reference-verifier decisioncompare`. Report:
  `development-ideas/decisioncompare_refs_audit.md`; BibTeX: `decisioncompare_refs.bib`.
  - **Refs.** Added `edwards1948` (retired later the same day, see below), `ClopperPearson1934`,
    `BrownCaiDasGupta2001`, `haldane1956` and `anscombe1956` to the r.yaml. Two new `00refs.yaml` entries; the shared `knitr` (placeholder
    title) and `ggplot2` (2018, partial author list) entries corrected.
  - **`--validate`.** 18/18 keys resolve.
  - **Worker.** The `/update-refs` worker's only addition (`jmvtools`, from a comment) was not
    applied.
  - **Fagerland 2014 not added at first.** Its recommended McNemar tests were not the ones reported
    then, so the citation would have misled. It was added once the analysis switched to those
    tests (next item).
  - **Level 4 fix.** "Strong positive/negative evidence" now needs LR+ > 10 / LR- < 0.1, so exactly
    10 and 0.1 are Moderate, as in Jaeschke 1994 and `decision`. The VAL-09 test and three
    evidence-script checks now take their oracle from the source.
  - **Generation.** `prepare()` changed only `decisioncompare.h.R` (refs) and `R/00jmv.R`
    (metadata).
  - **Verification.**
    - 139 tests and 635 expectations: green.
    - Validation script: 896/896 PASS; the post-fix matrix is refreshed.
    - Release gate: with decisioncompare gated as shipped, identical to the normal run (0
      blocking).
- [x] Use the recommended McNemar tests (user, 2026-10-01).
  - **What changed.**
    - The default is the mid-p test, Fagerland et al. 2013 eqs. 5-6: the tie rule is 1 - f/2, and
      b + c = 0 gives p = 1 with a footnote.
    - A new option, `mcnemarMethod`, offers the asymptotic test without continuity correction.
    - The exact-conditional (< 25 discordant pairs) and continuity-corrected tests are gone.
    - `edwards1948` was retired, and `Fagerland2013` and `Fagerland2014` are cited.
  - **Evidence.**
    - Fagerland 2013 full text and the 2017 book (Table 8.15) were read in full; there is no
      cut-off rule.
    - Fagerland's Table 6 is reproduced through the full analysis: Bentur mid-p 0.0391 and
      asymptotic 0.0339; Cavo 0.0347 and 0.0330.
  - **Process.** A 6-agent research workflow, then an implementation-and-review workflow. That
    second workflow covered tests, the evidence script, Turkish and the playbook, followed by
    4-lens review with 2 skeptics per finding: 31 findings survived, all S3/S4.
  - **Round-2 text fixes.**
    - Per-variant report sentences.
    - A disagreement sentence when p and the Newcombe CI disagree.
    - Zero-discordant narrative.
    - Singular footnote.
    - Note explaining the empty statistic cells under mid-p.
    - The 3-test report names the test.
    - "complete enumeration" instead of "simulated".
    - `note: >-`, so the McNemar table note is translated.
  - **Round 3, from the second review.**
    - The Cochran row is matched by its exact key. A test named "Cochrane" crashed the 3-test panels
      (S1), or under the asymptotic option showed a pairwise result as Cochran's Q (S2).
    - The disagreement wording is "includes/excludes 0, the value of no difference".
    - The Summary carries the same disclosure as the Report.
    - Zero discordant pairs: "Not informative" in the interpretation cell, the footnote and the
      Results section.
    - CI limits near 0 print with more decimals.
  - **Round 4, from the final review.**
    - The Holm family now holds only the pairs that were tested; zero-discordant pairs are left
      out, with a note (S2).
    - `mcnemar_cache[i] <- list(mc)`: a trailing uncomputable pair raised a spurious warning.
    - The Caution paragraph is gated when the comparison was not informative.
    - One number formatter for the difference and the CI limits, so a nonzero value never prints
      as 0.0 and zero never as -0.0.
    - `.formatP` rounds half up, as the jamovi table does (0.0625 is 0.063 in both).
    - Footnote when no split can reach p < 0.05: m <= 4 for mid-p, m <= 3 for the asymptotic test.
    - Cochran error notice; Differences footnote relabelled.
  - **Round 5, from the round-4 review.**
    - The significance state counts only tests that ran, and is NA when none did. The "not
      informative" sentence no longer claims all tests agreed, and the Methods still name the
      test.
    - The multiplicity notes say "tested", and the exclusion note appears only when Holm was
      applied.
    - Paired accuracies and the difference round half away from zero, as the jamovi table does
      (56.25 is 56.3).
  - **Final verification.**
    - Tests: 163 tests, 1097 expectations, 0 failed, errors, skips or warnings.
    - Release gate: 0 blocking; identical with decisioncompare gated as shipped.
    - Turkish: 490/490 and `msgfmt -c` OK; the runtime smoke ends with 0 problems.
    - Evidence script: see the validation report addendum.
  - **Records.** NEWS, CHANGELOG, validation report addendum, refs audit addendum and bib,
    translation plan, vignette row, validate-function playbook, memory notes.
- [ ] (user) Move `menuGroup` back to `meddecide` after testing in JamoviTest.
- [ ] Follow-up, out of scope. 11 Turkish msgstr in other analyses reorder unnumbered `%s`/`%d`, so
  `sprintf()` fails for Turkish users. Analyses: `chisqposttest` (5), `crosstable` (3),
  `singlearm`, `venn` and `survivalcont` (1 each). The release gate WARNs "11 translations do not
  keep their sprintf conversions". Fix with positional `%n$` msgids or restore the order.
- [ ] Follow-up. Decide module-wide whether the shared `PPV`/`NPV` column-title msgstr become
  `PÖD`/`NÖD`, as the prose already uses.
- [x] Follow-up (shipped JJStatsPlot; Fagerland 2013): retire "exact binomial below 25 discordant
  pairs" in jjpiestats and jjbarstats. Done 2026-10-02 as a plain fix request (no slash command), so
  `menuGroup` stays `JJStatsPlot`.
  - **Design.** Keep ggstatsplot's asymptotic McNemar without continuity correction (a Fagerland
    recommended test); no exact swap, no new option. Notices at b + c = 0, <= 3 (cannot reach
    p < 0.05) and < 10 (little power). The total n < 10 gate stays because Fagerland evaluated
    10-100 pairs; only its advice changed. jjpiestats' false "non-zero marginal totals" gate is gone.
    Bayes + paired is no longer labelled McNemar: statsExpressions ignores `paired` there.
  - **Review fixes.** These come from 3 reviewers with 2 skeptics per finding: 9 findings confirmed
    (de-duplicating to 5), 4 refuted.
    - jjbarstats Assumptions no longer gives paired data the expected-count rule and Fisher advice.
    - The jjbarstats setup panel and its notices no longer call Bayes runs McNemar.
    - The jjpiestats Interpretation panel no longer points to a removed exact p.
  - **Verify.**
    - Tests: jj pie 166 tests (353 expectations), bar 142 (282), module 34 (93), 0 failures.
    - On HEAD code the new tests fail with 45 (pie) and 21 (bar) failed expectations.
    - Release gate: 0 blocking. `msgfmt -c` OK.
    - `prepare()`: refs line only in the two `.h.R`.
    - i18n: 12 new jjpiestats msgids (untranslated, as all its McNemar text was); 8 retired, none
      of which had Turkish.
  - **Records.** NEWS, CHANGELOG 2026-10-02, memory (`reference_mcnemar_guard...`,
    `reference_ggstatsplot_palette...`).
- [ ] (user) `Rscript _updateModules.R --dry-run`, then sync jjstatsplot. Its copies of
  `R/jjpiestats.b.R` and `R/jjbarstats.b.R` predate the McNemar fix.
- [ ] Follow-ups to the jj McNemar fix (out of scope, found by the 2026-10-02 review):
  - **Split By.** Paired notices use the pooled table. A panel with b + c = 0 loses its subtitle
    with no note (both analyses).
  - **Level order.** statsExpressions reads b and c by position (`xtab[1,2]`, `xtab[2,1]`). If dep
    and group order their levels differently, the concordant cells get tested: measured p 0.0896
    with matched levels vs 0.742 with the group levels reversed. Relevel group to dep's levels, or
    reject.
  - **Paired wording.** The interpretation guides and the report still describe Cramer's V and
    "association" for paired runs, where the chart shows Cohen's g and a test of change.
  - **Seed caption.** `captionSeedMatters()` (`R/utils-ggstatsplot.R:124`) ignores `paired`, so
    paired frequentist charts with the BF message on get a spurious "Random seed" caption.
  - **jjbarstats, one outcome with b + c = 0.** It rejects every outcome. Consider drawing with a
    p = 1 note, as jjpiestats does.
  - **Bayes + paired with an invalid design** (n < 10, or b + c = 0) is refused for a McNemar
    reason in both analyses.
  - **jjbarstats, unpaired Bayes runs.** Assumptions still says "the chart reports an uncorrected
    Pearson chi-squared ... quote Fisher" and lists the expected-count rule, but the chart is a Bayes
    factor. Gate it like `.emitDataQualityNotices()`.
  - **jjpiestats Methods** still names McNemar when the chart is blank (the table is not 2x2, or
    n < 10).
  - **Optional `mcnemarMethod` (mid-p)** for parity with decisioncompare.
  - **Turkish.** `/prepare-translation jjpiestats` (25/224 translated). jjbarstats notices are
    unwrapped English.
  - **Parked analyses on retired variants.**
    - modalitycomparison: exact test on discordant pairs (`R/modalitycomparison.b.R:410`).
    - Edwards' correction: mlpathology, treecompare, multiclassdiagnostics, nonparametric,
      cohenskappa, decisionpanel, contTablesPaired, and exacttests when that option is set.
- [ ] Follow-up. Give decisioncombine the shared mid-p.
  - **The mismatch.** `R/decisioncombine.b.R:2306-2313` computes the McNemar mid-p inline. At a
    tie it returns 1, where Fagerland eq. 6 (used by decisioncompare) gives 1 - f/2. Both cite
    Fagerland2013.
  - **Fix.** Move one pure helper, with no `.()` and no options, into
    `R/utils-paired-proportions.R`; both analyses already share that file. Then update
    decisioncombine's RF-05c oracle.
  - **Scope.** decisioncombine has uncommitted work from another session, so do this as its own
    change.
- [ ] Follow-up (pre-existing, statistics). Cochran's Q compares to a chi-squared reference on 2 df. That is too
  liberal when the three tests' correctness is unequally correlated, even in large samples: the
  type I error rate is about 0.076 at nominal 0.05 when two tests agree closely. The source is
  Bhapkar & Somes 1977, JASA 72:658. Consider an exact or permutation Q, or disclose it; do not
  describe Q as holding the nominal level.
- [ ] Follow-up (i18n). Translatable results-yaml strings with edge whitespace are never matched by
  the catalog: the compiler trims the msgid, but the runtime string keeps the whitespace. Hits:
  - shipped: `jamovi/multisurvival.r.yaml:287` `title: ' Statistical Glossary'`, also in jsurvival;
  - draft: `jamovi/precisionrecall.r.yaml:10` `content: >`.

  decisioncompare's two notes were fixed with `>-`. Consider a release-gate check for title,
  superTitle, notes and content strings that differ from their trim.
- [ ] Follow-up (i18n). The lowercase msgid `McNemar test` (contTablesPaired) has no Turkish.
- [ ] Follow-up (decisioncompare, low). Other percentages in the copy-ready text still round exact
  binary ties half-to-even (sprintf), where jamovi's `pc` columns round half up. Examples: the
  sensitivity and specificity in the Results section (`fmt_pct`) and the per-test summaries. Use
  `private$.halfUp1()` there as well. The McNemar-related numbers were aligned on 2026-10-02.
- [ ] Follow-up (decisioncompare, tests). The Cochran's Q error branch (R4-7 notice) has no
  regression test, because no valid fixture reaches it. Reviewers reached it with a one-row 3-test
  dataset, where `sapply()` drops to a vector.
- [ ] Follow-up (decisioncompare, pre-existing). When the balanced accuracies are exactly tied,
  the copy-ready text still names one test as having "the highest observed balanced accuracy". This
  happens in the Results lead, the Caution paragraph, and the 3-test Summary and Report. The tie
  appears only in the "Tied Descriptive Ranking" notice. Use tie sentences when
  `length(private$.best_test_tied) > 1` (new msgids plus Turkish). Final review 2026-10-02, A5.
- [ ] Follow-up (decisioncompare, pre-existing). The 3-test Summary and Report never read the
  pairwise McNemar rows, so their wording about pairwise comparisons can contradict the table.
  State the pairwise outcome from the table instead: either the Holm-adjusted pairs with p < 0.05,
  or that none was significant after adjustment. Also reword the Cochran glossary to "the tests do
  not all have the same accuracy". Final review 2026-10-02, LB-4.

# agreement (meddecide) — deferred from the 2026-09-23 correctness pass

Everything the independent audit found is fixed and verified (audit harness 29/29, suites 616 pass).
These are the items deliberately NOT done, each with the reason and what it would take.

**2026-09-25 `/fix-function agreement --apply` (second pass, afternoon) — DONE.**
Scope: the defects the earlier passes deferred, plus the regeneration step they left to the user.
menuGroup already `meddecideT`. Peer session (security audit) handed the files over.
- [x] Baseline: 27 files, 1961 pass / 4 fail (stale zzz) / 1 err (FIX-18: no `LANG` in the Bash tool, κ in r.yaml) / 1 skip; release gate 0 agreement hits
- [x] Bland-Altman exact fit (B = 2A): slope p printed 3e-283 with no note; now a relative residual-SD check
- [x] Hierarchical ICC(2,k): k = harmonic mean of ratings per case, not the number of rater columns
- [x] Lin's CCC fallback: full Lin (2000) asymptotic variance on n - 2; point estimate on n divisors (matched DescTools to 1e-10)
- [x] B7 remainder: subgroup and inter/intra ICC labels say "(CI spans X to Y)" (`.iccBandWithCI`); the hierarchical ICC table has no CI, so nothing to span
- [x] Heatmap colour keys (agreement, rater and case similarity) via `.drawHeatmapKey`; truncation caption moved to the top. Rendered and inspected
- [x] Empty rater column named in the grading section (pathologist and design tables)
- [x] PABAK guide: PI/BI marked 2x2 only (the q-category PABAK row was already right; example re-derived: 0.640 / 0.85 / 0.90)
- [x] Continuous-data panel lists all 11 analyses the gate counts (6 were missing)
- [x] Dead locals (codetools): 11 deleted; per-class F1 note corrected (F1 empty only when TP = FP = FN = 0)
- [x] All-Pairs footnote strings (4) wrapped in `.()`
- [x] Stale zzz assertions (4) rewritten to pin the plain-mean decision and `.orderedLevelsInfo`
- [x] Verify (see Results)
- **Results.** New `test-agreement-fixes-2026-09-25-pm.R`: 7 tests, 25 expectations; the 6 fix tests fail on a pre-fix copy (swapped in and restored), the noisy-slope control passes on both. `notes-and-labels` updated for the CI suffix. Full suite (27 files, `LANG=en_US.UTF-8`): 2008 pass / 0 fail / 0 err / 1 known skip. `prepare()`: only `agreement.h.R` (version back to 1.0.83 = `.a.yaml`) and `00jmv.R` (Light1971, Lin2000 refs). `document()`: `agreement.Rd` already current. Release gate: identical to baseline except one more orphaned msgid (advisory, i18n pass). Theme/state-guard/duplicate-name checks: no agreement hits.
- **Codex review (CLI 0.155.1, gpt-6-astra) of this pass's hunks:** 5 of 7 clean. P3 fixed: the CCC fallback's u overflowed near 1e80 (now sqrt(sd_x sd_y (n-1)/n); test red on the previous form). P2 kept by decision: the exact-fit guard treats relative scatter below 1.5e-8 (all.equal's tolerance, same as the constant-difference check) as exact; the comment says so. Suite after: new file 8 tests / 26 expectations, green.
- **For the user:** the header said `version = c(1,0,84)` but `jamovi/agreement.a.yaml` says `1.0.83` (as at HEAD); `prepare()` followed the yaml. If 1.0.84 was intended, bump `version:` in the `.a.yaml` and re-run `prepare()`.
- Still open from the lists below: D10 i18n (`/prepare-translation agreement`), numeric-coded grades in the hierarchical section, sibling defects (`modalitycomparison`, `pathagreement`), Proportional Bland-Altman slope construction caveat stays as disclosed.

**2026-09-25 `/release-review-function agreement` — DONE: ready after the regeneration step (see Results).** Four read-only verifiers
settled the 178 unjudged leads of `development-ideas/agreement-check-function-release-2026-09-24.md`
(about 80 confirmed, the rest already fixed or i18n). Plan:
- [x] Baseline: 18 agreement files + 5 zzz contracts, 1559 pass / 0 fail / 1 known skip
- [x] Oracle check of the headline estimators (vcd, psych, irrCAC, DescTools, kappaSize, hand)
- [x] Root fix: `.run()` blanks every rows: 1 table and clears every table's notes (stale-output class)
- [x] Critical: contingency `make.names` merge (L476); Krippendorff single category + bootstrap coding + irr complete-data bias (L482, R1, R5); tie-break scale order (L458/L437); LoA quantile bands (L349)
- [x] Group plots/clustering/subgroup (L326, L395, L325, L329, L332, L331, L403, L402, L404, L406, L400, L399) - merged, 12 tests red on base; plus heatmapColorScheme wording, case self-correlation diagonal, case-cluster guide
- [x] Group coefficients (L380, L320, L379, L377, L388, L385, L386, L410, L333, L411, L408/9, L337, L417, L419, L420, L422, L423, L427, L407, L373-5) - merged, 20 tests red on base; plus the ICC-table guard call
- [x] Group panels (L436, L441, L443, L442, L444, L445, L447, L462, L463, L466, L467, L472, L471, L484/5, R8) - merged, 16 tests red on base; includes the CRITICAL caseIdVariable (1|case_id:condition) term (p 0.0084 -> 0.2072 = paired t) and the model note case count
- [x] yaml descriptions/refs (L489, L491, L492, R7, TDI text, L493, L497 + Light1971/Lin2000 in 00refs); L459; L477; L439/L440
- [x] Statistics review of the fix pass: #5 partial-full band, #6 Stuart-Maxwell generalized inverse, per-class order; #4 slice scale (All-Pairs, institutions done; subgroup after merge)
- [x] Routed to fixer agents: Critical caseIdVariable case:condition term (panels); Fisher-z mean, Kendall negative band, TDI text (coef)
- [x] Verify: red on pre-fix snapshot, green now; full agreement suite; gates
- **Results.** 4 new test files, 72 blocks / 333 expectations: 69 blocks red on the pre-fix file, the other 3 are value-parity tests of behaviour that was already right (L500). Full suite: 22 agreement files + 5 zzz contracts, 1892 pass / 0 fail / 0 err / 1 known skip (baseline 1559). release_gate `--root .`: output identical before and after (3 pre-existing FAILs in other analyses, 0 agreement hits). lintr: 21 style lints, 0 bug-class. Static gates (state guards, duplicate names, theme, entities, warning/set.seed/insert, `.()` padding and brackets, underscored placeholders): clean.
- **Needs the user:** `jmvtools::prepare()` then `devtools::document()` - `.a.yaml` (version 1.0.84, descriptions, colour-scheme titles), `.r.yaml` (refs) and `00refs.yaml` (Light1971, Lin2000) changed; `man/agreement.Rd` was already stale (no `caseIdVariable`). The analysis stays in `meddecideT` until you move it.
- Deferred: i18n (D10) to `/prepare-translation agreement` (this pass added about 40 msgids and orphaned about 15)
- Deferred (Minor, found by the fixers, not fixed) - ALL DONE in the afternoon `/fix-function` pass above: hierarchical ICC(2,k) uses k = ncol(ratings) when raters are missing per case; an exact proportional Bland-Altman relation (B = 2A) prints slope p = 0 with no exact-fit note; the PABAK guide gives 2x2-only prevalence/bias formulas (check what the table computes for q > 2); the continuous-data panel's Recommended Analyses list omits Kendall's W, Robinson's A, mean Spearman, hierarchical and mixed-effects; B7 (Koo & Li bands on the CI) reached only the main ICC table - subgroup, intra-rater and hierarchical ICC labels still band the point estimate; the heatmaps have no colour key (the guides now spell out the mapping).

**2026-09-25 `/security-audit-function agreement` — done (0 HIGH, 0 MEDIUM; 5 LOW + 1 hygiene fixed).**
No code-execution sink: no eval/parse/get/system/deserialization, and every model formula is a
literal over internal column names. Tests: `test-agreement-security-2026-09-25.R` (7 tests, fail on
the pre-fix file); full agreement suite 23 files, 0 fail / 1 known skip.
- [x] `.noteSafe()` now HTML-escapes; the 45 callers that escaped first were unwrapped, 26 that did
  not are now escaped (rater names, category labels, `specificPositiveCategory`, `interIntraSeparator`)
- [x] Case clustering refuses more than 5000 cases (dense n x n matrix in an R double loop)
- [x] Deleted the false "TODO (security, forward-looking)" in `.calculateSpecificAgreement`
- [x] Found by the verification sweep, then approved: `jmvcore::htmlEscape(e$message)` went to sinks
  that show plain text (jamovi's client renders `setError` with `textContent`), so a `<` or `&` printed
  as `&lt;` / `&amp;`. Now passed unescaped: `agreementHeatmapPlot$setError` (L4724),
  `raterProfilePlot$setError` (L5062), `homogeneityTestTable` cell `conclusion` (L12474).
- ~~Open (i18n): the All-Pairs footnote strings at L9460, L9476, L9495, L9497 have no `.()`.~~ - done.
- Open (forward-looking): L15228 clears jmvcore's private `.rowNames` through `.__enclos_env__`;
  re-check it on each jmvcore upgrade.
- Open (unverified): column titles set from rater names and labels (L15982, L15987, L16050) are not
  escaped; check how jamovi renders column titles before changing them.
- ~~Pre-existing, not caused by this pass: `test-zzz-meddecide-release-20260921.R` has 4 stale source~~ (done, afternoon fix pass)
  assertions (expects `.orderedLevels = function` and two `tanh(mean(atanh(` lines; the source now has
  `.orderedLevelsInfo` and plain `mean(pairwise_r)`). Same result on the pre-fix file.

**2026-09-24 `/review-function` (read-only): NOT_READY. All seven blocking and most major findings fixed 2026-09-25 (below).** Seven blocking defects (irr Stuart-Maxwell
drops equal-marginal categories; `kappa2` without `sort.levels`; intra-rater `union()` level order;
subgroup/institution weighted kappa on the observed scale; paired comparison on continuous data;
macro-F1 drops TP = 0 classes; Robinson's A banded like an ICC), plus 21 major findings, each with
evidence and a one-line fix, in `development-ideas/agreement-review-function-2026-09-24.md`. It also
settles about 40 of the 180 unverified leads below.

**2026-09-25 `/fix-function agreement --apply`: done.** 31 regression tests in
`test-agreement-fixes-2026-09-25.R`. Each fails on the pre-fix files (checked by swapping them
back in) and passes now.
- [x] S1 category order: A1 `sort.levels`, B1 intra-rater merge, C2 declared scale, A12 nominal weights, A15 note tokens, D7 (no `reject()`)
- [x] S2 marginal homogeneity: A2/A3 Stuart-Maxwell and A4 Bhapkar on the square table (`.marginalHomogeneity`)
- [x] S3 continuous routing: C1, A6, D2, D3, D4 (frequency tables, LoA, consensus, bootstrap proportion), B14
- [x] S4 bands: B2 and B3 chance-corrected, B4 perfect pair, B5 negative mean, B7 CI span, B8
- [x] S5 other majors: A5, A7, A8, A9, A10/A11, C3 (disclosed), C4, D1, D5, D6, B6 (order-statistic TDI bound)
- [x] S6 minors: A17, A18, B9, B10, B12, B13, B15, C5, C6, C7, C8/D13, D8, D16, D17, D18, D19
- [x] Verify: `prepare()` (only `agreement.h.R` changed), agreement suite plus zzz contracts
  (21 files, 1471+ pass, 0 fail, 1 known skip), lintr (style only), release gate (0 agreement hits)

**Codex review of this pass (2026-09-25, via `npx -y codex-mcp-server`): 4 P2 findings, all fixed**
with tests CX1-CX4. (1) Consensus and level-of-agreement columns went stale when the ratings
turned continuous. (2) Bland-Altman kept the previous limits and plot after the new
under-3-pairs return. (3) The intra-rater table still weighted a nominal time point. (4) Kendall's
W label used (mW - 1)/(m - 1), which is wrong with tied grades.

**Codex review, round 2: 3 P2 findings on this pass's own code, all fixed** (CX5-CX7).
(5) A constant rater made Kendall's mean correlation skip pairs. (6) Refusing nominal
Krippendorff left the previous bootstrap interval and seed. (7) Numeric grade codes lost their
weights in the test-retest table.

**Codex review, round 3: 1 P2 finding, fixed (CX8).** The test-retest statistic was chosen
after dropping incomplete pairs, so a measurement whose only fractional value sat in an
incomplete row was read as category codes.

**Codex review, round 4: 2 P2 findings, both fixed** (CX9, CX10). (9) The paired comparison
dropped the weights for numeric grade codes; `private$.hasOrder()` is now shared with the
intra-rater table. (10) A rerun on measurements kept the previous dataset's consensus and
agreement-level notes.

**Codex review, round 5: 2 P2 findings with one root cause, fixed** (CX11-CX13).
`.orderedLevelsInfo()` merged each NUMERIC column's observed values as if they were declared
scales, so {0,2,3} against {0,1,3} was "ambiguous" and the weights were dropped. That hit the
headline interval, the paired bootstrap resamples, and the test-retest merge, which had the same
flaw. Numeric columns now take the sorted union of their values and are never ambiguous.

**Maintainer decisions (2026-09-25), all implemented, with tests in the Round 2 block and the
NEWS.md entry. Breaking changes were accepted.**
- [x] C3: new `caseIdVariable` option. Rows sharing an ID are one case in the mixed model; the note
  says whether the comparison is within or between cases.
- [x] B11: Lin's CCC is pairwise-complete, like TDI.
- [x] A13/A14: Gwet's q is the declared scale; ratings are recoded to positions (no upper-case merge).
- [x] C9: "ICC(2,1), within institution" and "Latent ICC(2,1), across institutions".
- [x] A16: the "first" tie-break follows rater order; item-modal and per-class rows use declared order.
- [x] D9: the heatmap and profile plots use declared order; NA is dropped; the heatmap state holds
  the pair tables.
- [x] D14: the categorical hierarchical route hides the three linear-model tables, and one note sits
  on the overall table. `.run()` resets their visibility each run.

**Still open:**
- **D10: i18n.** 38 guide panels, the welcome, About and weighted-kappa panels, and the plot
  labels have no `.()`. Use `/prepare-translation agreement`, which also refreshes
  `catalog.pot`: 13 msgids replaced in this pass are orphaned (release_gate advisory).
- ~~**Unused locals:** 6, found by codetools (listed in the review).~~ - done (11 deleted, afternoon fix pass).
- **Sibling, `modalitycomparison.b.R:248` (menuGroup `meddecideExtraD`).** Calls
  `irr::kappa2(weight = "equal")` on factors, so the linear weights sit on the alphabetical
  order. Same defect and fix as A1.
- **Sibling, `pathagreement.b.R:712`.** Numeric position codes are safe below 10 categories;
  from 10, irr's character sort misorders them (1, 10, 2, ...).

## 2026-09-24 `/check-function-full` pass — decisions taken and items deferred

Fixed and verified in this pass: hierarchical ICC(2,1)/ICC(2,k) now condition on institution and
the G-coefficient row and fabricated "Shrinkage Kappa" column are gone; a new categorical
hierarchical route (per-cluster kappa, stratified kappa per Barlow, Lai & Azen 1991, and a probit
GLMM latent-scale decomposition for binary ratings with 5+ raters); Krippendorff, Gwet AC2 and
Robinson's A scale ordering; four missing `.checkpoint()`s and two handlers that swallowed the
restart; bootstrap attrition disclosure; BCa acceleration rescaled for the subsampled jackknife;
strict simple majority; per-class 0/0 as NA; zero-width item-modal CI; 3 factor-code sites; Finn
two-sided scale disclosure; 12 `clearWith` gaps; 3 `enable:` drifts; sample-size calculator
reachable with no raters; the sparse-table rule; positional rowKeys. 18 new regression tests in
`test-agreement-fixes-2026-09-24.R`, each confirmed to FAIL on the unfixed code.

### Decisions taken with the maintainer (2026-09-24)

- **Wald stays the default kappa interval** (VAL-agreement-13 stays open, its test skipped). The
  small-sample note now quotes the coverage of the method actually in use and names Fisher z as
  the remedy. Revisit the default at the next breaking change: it changes every saved analysis
  and the tests that pin `psych::cohen.kappa` limits.
- **icc1 changed value**: sigma2_case / (case + rater + residual), within institution, replacing
  sigma2_case / sigma2_total. Accepted because the analysis is parked (`meddecideT`).

### Deferred

- ~~Ordinal ratings get no hierarchical decomposition~~ - done: Model-based agreement in the
  Pathologist Grading Analysis (`ordinal::clmm`, case/pathologist/institution variances).
- ~~Binary latent-scale decomposition below 5 raters~~ - superseded: the binary glmer route is
  withdrawn; binary latent models are never shown (see the grading-analysis list below).
- **`multipleTestCorrection` sits in the Mixed-Effects box** but now also serves All-Pairs Kappa
  (its `enable:` was fixed); the control is hard to find from the All-Pairs box.
- ~~**Lin's CCC fallback variance** (used only if `DescTools::CCC()` errors) keeps only the first
  term of Lin's asymptotic variance and divides by n, not n - 2.~~ - done (afternoon fix pass).
- **Subgroup table, 3+ raters**: the interval uses the null-hypothesis SE (disclosed, too narrow at
  high kappa).
- **Test-retest uses the first two time points** and pooled inter-rater treats reads as raters -
  both now disclosed; averaging over all timepoint pairs, or restricting to one read per rater,
  would change the statistic.
- **Plot palettes**: none of the 8 renderers offers jamovi's global palette
  (`jmvcore::colorPalette`, review guide §23) - a module-wide design decision.
- **Smoke-only suites remain**: `test-agreement-comprehensive.R`, `-integration.R`, `-basic.R`
  and `test-agreement.R` assert only that the analysis ran (`test-agreement-edge-cases.R` now
  checks kappa = 1, -1, ICC = 1 and an `irr` oracle).

## 2026-09-24 Pathologist Grading Analysis — deferred

Shipped in this pass, parked under `menuGroup: meddecideT`: the grading section, the all-ratings
Fleiss/Conger headline and its bootstrap and hierarchical siblings. Simulation limits are in
`AGREEMENT_LATENT_GATES` (`R/agreement-latent.R`).

- **Skewed data get no latent model.** When one category holds 50% or more, κ_m and the latent
  ICC are refused. The ICC is biased at 58% and at 70%; κ_m only at 70%, so 50% is a conservative
  cutoff for κ_m. A skew-robust estimator (adaptive quadrature, or a Bayesian fit) would be needed.
  The grid did not test shares between 58% and 70%.
- **Binary calls get no latent model** (bias -0.028 to -0.053 in every tested design, which is the
  Laplace approximation). The same estimator change would fix it.
- **Interval coverage was simulated at 95% only and without an institution term.** Both cases are
  disclosed in notes (`ci_level`, `ci_cluster`). Extend `validate_agreement_ordinal_grid.R` to
  cover them.
- **Numeric-coded grades in the hierarchical section** (1-5 stored as numbers) still go to the
  linear mixed model, while the grading section reads them as ordinal codes. This predates the
  pass. Route whole-number codes up to 10 the same way `.gradingScale()` does.
- **Shipping `agreement_grading`**: uncomment `agreement_grading.rda` under meddecide
  `data_files` in `_updateModules_config.yaml` when agreement leaves `meddecideT`. Make the `.omv`
  example in the meddecide repo, not the umbrella.
- **Grading-tendency runtime ceiling** (`AGREEMENT_SEVERITY_MAX_WORK` = 100,000 ratings x
  pathologists; about a minute on the dev Mac). Warm starts, ucminf and quadrature did not speed
  up `clmm` with one fixed effect per rater. An opt-in "fit anyway" option, or a faster
  estimator validated against the grid, would lift it.
- ~~**Empty rater column**: the headline says 5 raters while the grading section says 4
  pathologists, and the empty rater's per-pathologist row is blank with no note.~~ - done: a note names it (afternoon fix pass).
- **Cluster variable with some missing values**: the latent model drops the institution term
  entirely (a note says so) instead of fitting it on the cases that have one.
- **Severity non-convergence on ordinary data**: 2 of 25 simulated 120 x 4 datasets were refused
  as "did not converge". `.agreement_convergence` is what keeps their near-zero SEs off screen,
  so keep it as a hard gate.
- **Severity at 4 pathologists on skewed data** failed narrowly (400-replicate rerun: borderline).
  It stays at 6 because the failure is in the harmful direction (false flags). Revisit with more
  replicates if 4-reader panels ask for it.

## Feature decisions, not defects

- **Multivariate iota.** The feature was rescoped to the single-variable coefficient because nothing
  in the 153-option schema can name a second variable. Building it properly means a rater x variable
  input (one `Variables` group per variable) and `ratings_list` with one element each — then
  `irr::iota` reproduces Janson & Olsson (2001) Table 1 = 0.7550. Decide whether the feature is
  wanted before building it; the coefficient the module computes today is legitimate and now
  honestly labelled.
- **`iotaStandardize` is a measured no-op** for a single variable (verified over 5 seeds; irr divides
  each LIST ELEMENT by its own sd, which for one element is an affine rescale that iota is invariant
  to). Kept, with the UI and a note saying so, because removing it would strand saved `.omv` files.
  At the next breaking change: remove it, or keep it as the hook for the multivariate feature.
- **`clusterDistance` default stays `correlation`.** Correlation distance is blind to systematic
  offsets, which in an agreement module is arguably the wrong default — two readers 25 Ki-67 points
  apart cluster together at similarity 0.98. Changing a default silently re-clusters every saved
  analysis, so this pass added a computed disclosure naming the raters and the gap instead. The
  alternative (default to a metric that sees offsets) is a product call.
- **No Cochran Q for subgroup heterogeneity.** Specified but deliberately not shipped: a usable ASE
  exists only on the two-rater `vcd` rows, so a Q would either drop rows silently or mislabel its
  coverage; and because kappa is prevalence-dependent, a significant Q is fully producible by case
  mix — the exact inference the new note exists to block. Full spec is in the round-1 design brief
  if it is ever wanted, and it should be gated behind a simulation of its size at n = 20–50 per
  subgroup first.

## Known ceilings, recorded not fixed

- **Clustered pathology data.** The whole analysis treats one row as one independent case. Multiple
  blocks, cores, slides or lesions per patient are analysed as independent, so every kappa, ICC and
  bootstrap interval is too narrow. No guard, no note. Module-wide, pre-existing.
- **Bracketed values in notes.** Fixed inside `agreement` with a value-sanitising helper, but the
  root cause is `jmvcore`: `Table$setNote()` re-translates the already-composed string and the
  Translator's msgctxt regex is unanchored, so any bracket in an interpolated value truncates the
  note. Other analyses in this module have the same exposure. Either sweep them or raise it upstream.
- ~~**`$setError()` and `$addFootnote()`**~~ **SETTLED 2026-09-23 by measurement against jmvcore
  2.7.38 — they do NOT truncate.** Only `Table$setNote()` calls `options$translate()`;
  `ResultsElement$setError()`, `Cell$addFootnote()` and `Table$setRow()`/`Cell$setValue()` store the
  string verbatim. Verified end to end with a bracketed payload on all four paths, with `setNote()`
  as a positive control on the same live table (it truncated, they did not). No sanitiser is needed
  there and adding one would mislead the next reader — the scope is now recorded in a comment above
  the helper. What those sites DID have wrong was bare English outside `.()`; that is fixed.
- ~~**`.run()`-level `influential_case` notes never cleared**~~ **FIXED 2026-09-23.** It was worse
  than recorded: measured on one analysis object run twice with the data swapped (what the jamovi
  engine does), the note survived onto clean data still quoting ratings of `99999, 99999`, and the
  same pattern left the headline table asserting kappa was not computed for continuous measurements
  over a printed kappa of 0.069. One clear block at the top of `.run()`, placed where nothing can
  race a later write.
- **Bootstrap resamples re-derive the weighted-kappa scale**, so a resample missing a category is
  scored on a collapsed scale. Same in `irr::kappa2` itself; fixing it needs a scale argument on the
  shared helper.
- ~~**Label vocabulary split**~~ **FIXED 2026-09-23.** One `private$.kappaLabel()` authority now
  feeds every displayed kappa label (headline, intra/inter-rater, paired, bootstrap, subgroup,
  sample size). Note the trap that had to be handled: `subgroupAgreementTable`'s `stat_type` was
  both displayed AND branched on to choose Koo & Li versus Landis & Koch bands, so the label had to
  be decoupled from the branch key first — otherwise an ICC would be graded on the kappa scale in
  every non-English locale.
- **`clusterSpecificTable` / `mixedEffectsTable`** now honour `confLevel`; the rest of the
  hierarchical / mixed-effects family is still owned by the open VAL-agreement-06/-07 findings in
  `development-ideas/agreement-validation-2026-09-23.md`.

- **Release gate: option-to-`clearWith` dependency check.** `kappaCIMethod` reached five tables
  through `.pairKappaWithCI()` and sat in none of their `clearWith` lists (found by
  `/check-function agreement --profile release`, 2026-09-23; fixed). testthat cannot see this
  class at all. Add a `release_gate.py` check: for each `.r.yaml` item, the options read by the
  method(s) that write it (following `private$` calls) minus the item's `clearWith` should be
  empty, or the difference listed as a WARN. The unit must be the item that DISPLAYS the value,
  not the caller of the helper: the adversarial review found the subgroup forest plot and the
  summary panel drawing the same interval without calling `.pairKappaWithCI()` at all.
- **Adversarial review of the release pass (2026-09-24): 180 findings still unverified.** Full
  record, with the claim, evidence and proposed fix for each, in
  `development-ideas/agreement-check-function-release-2026-09-24.md`. 35 were confirmed by
  refutation votes before the account hit its weekly limit; the rest were never judged. The
  confirmed ones in the release pass's own work are fixed; the parallel `/check-function-full`
  session of the same morning took several others (consensus majority, per-class F1, item-modal
  CI, shrinkage, Krippendorff bootstrap scale, clearWith lists). Triage the remainder with
  `/validate-function agreement` before the next release; do not treat them as defects unread.
- **Release profile: `defaults_false` deliberately not applied, `align_labelled_logic` not
  applicable.** 15 Bool options stay `default: true`, and none computes anything on a fresh
  analysis. Eleven sit behind a parent that defaults to false in their `visible:` rule
  (`clusterSpecificKappa`, `varianceDecomposition`, `testClusterHomogeneity` behind
  `hierarchicalKappa`; `showLoaTable` behind `loaVariable`; `subgroupForestPlot` behind
  `agreementBySubgroup`; the four dendrogram and heatmap toggles behind the two clustering
  options; `allPairsCI` only shows columns of the `allPairsKappa` table). The other four are read
  only inside their parent's branch (`heatmapShowPercentages`, `heatmapShowCounts` under
  `agreementHeatmap`; `specificAllCategories`, `specificConfidenceIntervals` under
  `specificAgreement`), and `iotaStandardize` is a measured no-op. Flipping them would strip
  output from saved analyses for no compute saved. Labelled parity with `oddsratio` does not
  apply: `agreement` never cleans or renames variables, so there is no label map to restore.
- **Release profile: `check_external` scope.** Compared against installed signatures, help pages
  and CRAN NEWS or source (2026-09-23): `irr` 0.85, `irrCAC` 1.4 (and the 1.0 source), `vcd`
  1.4-14, `DescTools` 0.99.60, `kappaSize` 1.2, `lme4` 2.0-6, `lmerTest` 3.2-1, `withr` 3.0.3.
  Not compared: `psych` (every mention is a comment or a string), the plotting stack. Calls match
  their signatures. What is still missing is a value-parity test for five displayed cells that
  come straight from upstream: the `DescTools::CCC` interval, the `kappaSize::Power*` sample size,
  the `irr::kappam.light` value, and the `irr::bhapkar` and `irr::stuart.maxwell.mh` statistics.
  Add one test each.
- **About panel and weighted-kappa guide are untranslated.** `.createAboutPanel()` and
  `.createWeightedKappaGuide()` hold about sixty bare English sentences, headings and cells, and
  none is in the catalog. Confirmed by the adversarial review; left for `/prepare-translation
  agreement` because it is a mechanical i18n pass over two large HTML literals, not a check fix.

## Module-wide, surfaced by this pass but not caused by it

- ~~**29 `.b.R` files still call `jmvcore::format()` directly**~~ **SWEPT 2026-09-23.** 430 call
  sites in 34 files converted to the guarded `.fmt()`; `tests/testthat/test-zzz-fmt-substitution-loop.R`
  is green and its glob was widened from `R/*.b.R` to `R/*.R`, which had been blind to 13 live calls
  in `R/stagemigration-part*.R`. Two live bugs were found inside the sweep: `survivalPower`'s
  `do.call(jmvcore::format, ...)` would have ERRORED under a token swap, and `singlearm` was passing
  `context =`, which is a real formal of `jmvcore::format`, so the value was consumed instead of
  substituted. Byte-identity of every other changed line was proven against a pre-sweep snapshot.
- **STILL OPEN, and deliberately not shipped: a module-wide `.fmt` AST guard.** Promoting the
  benford-style AST walk (placeholder with no argument, argument with no placeholder) to run over
  every file reports **20 pre-existing findings** in analyses outside that pass's remit, so shipping
  it would land a permanently RED test. The check is written and was measured; it needs those 20
  fixed first. Until then `test-benford-release-review.R` carries the retargeted single-file
  version — note it was about to go green-but-empty, because its AST walk matched only
  `jmvcore::format` and the sweep removed every one of them.

## Pre-existing module failures, measured 2026-09-23 (NOT caused by the .fmt sweep)

Established by swapping the pre-sweep sources back in and re-running the identical harness. All
counts are identical before and after, so none of these is a regression from that work.

- `test-multisurvival-render-without-data.R` — "adjusted curves redraw from state alone" (1 fail)
- `test-outcomeorganizer-guidance-notices.R` — 2 fails, both "expected not to throw"
- `test-singlearm-release-review.R` — "the Kaplan-Meier median path is untouched by the guard" (1)
- `test-survivalcont-verification.R` — 2 fails (minimum-p exhaustiveness; small-sample cut-offs)
- `test-waterfall-edge-cases.R` — 1 ERROR, "an all-missing cohort says why nothing was produced";
  note `waterfall` was being edited by someone else throughout, so check with them first.
- `test-pathagreement-wiring.R` — **not a failure: batch-order pollution.** 37 pass / 0 fail in
  isolation and in a six-file harness, both pre- and post-sweep; fails only inside a 231-file
  `test_dir` batch. Whatever it is, it is order-dependent, not source-dependent.

FIXED in the same pass, and previously red: the two unsubstituted-`{placeholder}` leaks in
`oddsratio` and `outcomeorganizer` (see the underscore note below).

- **Underscored placeholders — swept exhaustively 2026-09-23.** `jmvcore::format()` (and therefore
  `.fmt()`) silently leaves `{a_b}` unreplaced, so literal braces ship to the user. A 2026-08-22
  sweep for this was explicitly recorded as incomplete. A parser-based sweep (not a grep — a brace
  in a comment or a `glue()` call is not a bug) found **7 call sites in 5 files**: `dataquality`,
  `oddsratio` (2), `outcomeorganizer`, `pathagreement`, `survivalcont` (2). All renamed to
  underscore-free placeholders. The detector is
  `development-scripts/`-adjacent and worth keeping: parse every `R/*.R`, walk for `.fmt` calls,
  and flag any `{name_with_underscore}` in the template.

## Documentation drift

- **Iota multivariate claim - FULLY CLOSED 2026-09-23, both repos.** Umbrella: `docs/reference/
  agreement.{html,md}`, `docs/reference/index.{html,md}`, `docs/search.json` and `docs/llms.txt`
  regenerated with a TARGETED pkgdown build (`build_reference(topics="agreement")` +
  `build_llm_docs()` + `build_search()`), deliberately NOT a full site rebuild, so `docs/index.html`
  was not re-rendered from the in-flight `README.Rmd`. meddecide: regenerated with
  `Rscript _updateModules.R meddecide` (naming the module keeps OncoPath/JamoviTest, where the
  unfinished work lives, untouched), which fixed the SHIPPED module code - the claim was live there,
  not just in a vignette. Its pkgdown artefacts got the same targeted treatment, and
  `vignettes/clinicopath-descriptives-agreement-comprehensive.html` was re-knitted.
  NOTE for whoever maintains that vignette: it cannot be knitted inside meddecide, because it reads
  `../data-raw/non-rda/*.csv` (20 files, 216 KB) and does `devtools::load_all("../")` - both resolve
  only from the UMBRELLA's `vignettes/`. It was knitted there and the HTML copied across. Either
  vendor those CSVs into meddecide or keep knitting it from the umbrella; today it is silently
  un-reproducible in the repo that ships it.

- **`jamovi/i18n/tr.po`: 377 agreement msgids are untranslated.** Measured: 1,003 msgids reference
  `R/agreement.b.R` / `agreement/options/*` / `agreement/results/*` / `agreement/ui*`, of which 377
  have no translation (`msgattrib`/`msggrep` count; a raw parse of `tr.po` says 379, the 2 extra
  being entries `msgattrib --no-obsolete` drops). 133 msgids are new in this pass and all 133 are
  untranslated. The earlier "~80 new msgids" undercounted by roughly a factor of two - size the job
  from these numbers.
  Runtime falls back to English, which is correct behaviour, not a defect. No owner is documented for
  Turkish: `vignettes/jamovi_i18n_guide.md` section 9 points at jamovi's community Weblate, and
  `i18n-plans/agreement-tr-translation-plan.md` is a template whose "Suggested Turkish" column is
  still the English identity string. Hand-off recipe - GNU gettext lives in `/opt/homebrew/bin` and
  is NOT on the default PATH:

  ```bash
  export PATH=/opt/homebrew/bin:$PATH
  msgattrib --untranslated --no-obsolete jamovi/i18n/tr.po \
    | msggrep -N 'R/agreement.b.R' -N 'agreement/options/*' -N 'agreement/results/*' -N 'agreement/ui*' - \
    > i18n-plans/agreement-tr-missing.po     # measured 2026-09-23: 377 entries, 2347 lines, ~77 KB
  # after translation, merge back (measured: 34,145 entries preserved, 0 existing translations lost)
  msgcat --use-first i18n-plans/agreement-tr-filled.po jamovi/i18n/tr.po -o /tmp/tr.merged.po \
    && mv /tmp/tr.merged.po jamovi/i18n/tr.po
  msgfmt -c -o /dev/null jamovi/i18n/tr.po
  python3 tools/release_gate.py              # check_i18n_po_formats must stay PASS
  ```

  Then run `jmvtools::i18nUpdate()` to renormalise ordering and references.

# ClinicoPathDescriptives

```text
/check-module ClinicoPathDescriptives
/check-module ClinicoPathDescriptives --profile release
/audit-module ClinicoPathDescriptives
/library-audit learn '2026-09-16 ClinicoPathDescriptives.md'
/library-audit implement '2026-09-16 ClinicoPathDescriptives.md'
/library-audit status '2026-09-16 ClinicoPathDescriptives.md'
```

## Descriptives

### reportcat

```text
/fix-function reportcat --apply

/validate-function reportcat depth=exhaustive
/independent-reviewer reportcat
/check-function reportcat --profile release
/check-function-full reportcat
/review-function reportcat
/release-review-function reportcat
/security-audit-function reportcat
```

### summarydata

```text
/fix-function summarydata --apply

/validate-function summarydata depth=exhaustive
/independent-reviewer summarydata
/check-function summarydata --profile release
/check-function-full summarydata
/review-function summarydata
/release-review-function summarydata
/security-audit-function summarydata
```

### tableone

```text
/fix-function tableone --apply

/validate-function tableone depth=exhaustive
/independent-reviewer tableone
/check-function tableone --profile release
/check-function-full tableone
/review-function tableone
/release-review-function tableone
/security-audit-function tableone
```

## Data Quality

### benford

```text
/fix-function benford --apply

/validate-function benford depth=exhaustive
/independent-reviewer benford
/check-function benford --profile release
/check-function-full benford
/review-function benford
/release-review-function benford
/security-audit-function benford
```

### checkdata

```text
/fix-function checkdata --apply

/validate-function checkdata depth=exhaustive
/independent-reviewer checkdata
/check-function checkdata --profile release
/check-function-full checkdata
/review-function checkdata
/release-review-function checkdata
/security-audit-function checkdata
```

### dataquality

```text
/fix-function dataquality --apply

/validate-function dataquality depth=exhaustive
/independent-reviewer dataquality
/check-function dataquality --profile release
/check-function-full dataquality
/review-function dataquality
/release-review-function dataquality
/security-audit-function dataquality
```

### outlierdetection

```text
/fix-function outlierdetection --apply

/validate-function outlierdetection depth=exhaustive
/independent-reviewer outlierdetection
/check-function outlierdetection --profile release
/check-function-full outlierdetection
/review-function outlierdetection
/release-review-function outlierdetection
/security-audit-function outlierdetection
```

## Descriptive Plots

### agepyramid

```text
/fix-function agepyramid --apply

/validate-function agepyramid depth=exhaustive
/independent-reviewer agepyramid
/check-function agepyramid --profile release
/check-function-full agepyramid
/review-function agepyramid
/release-review-function agepyramid
/security-audit-function agepyramid
```

### alluvial

```text
/fix-function alluvial --apply

/validate-function alluvial depth=exhaustive
/independent-reviewer alluvial
/check-function alluvial --profile release
/check-function-full alluvial
/review-function alluvial
/release-review-function alluvial
/security-audit-function alluvial
```

### vartree

```text
/fix-function vartree --apply

/validate-function vartree depth=exhaustive
/independent-reviewer vartree
/check-function vartree --profile release
/check-function-full vartree
/review-function vartree
/release-review-function vartree
/security-audit-function vartree
```

### venn

```text
/fix-function venn --apply

/validate-function venn depth=exhaustive
/independent-reviewer venn
/check-function venn --profile release
/check-function-full venn
/review-function venn
/release-review-function venn
/security-audit-function venn
```

## Comparisons

### chisqposttest

```text
/fix-function chisqposttest --apply

/validate-function chisqposttest depth=exhaustive
/independent-reviewer chisqposttest
/check-function chisqposttest --profile release
/check-function-full chisqposttest
/review-function chisqposttest
/release-review-function chisqposttest
/security-audit-function chisqposttest
```

### crosstable

```text
/fix-function crosstable --apply

/validate-function crosstable depth=exhaustive
/independent-reviewer crosstable
/check-function crosstable --profile release
/check-function-full crosstable
/review-function crosstable
/release-review-function crosstable
/security-audit-function crosstable
```

## Data Preparation

### categorize

```text
/fix-function categorize --apply

/validate-function categorize depth=exhaustive
/independent-reviewer categorize
/check-function categorize --profile release
/check-function-full categorize
/review-function categorize
/release-review-function categorize
/security-audit-function categorize
```

# jjstatsplot

```text
/check-module jjstatsplot
/check-module jjstatsplot --profile release
/audit-module jjstatsplot
/library-audit learn '2026-09-16 jjstatsplot.md'
/library-audit implement '2026-09-16 jjstatsplot.md'
/library-audit status '2026-09-16 jjstatsplot.md'
```

## All-In-One

### statsplot2

```text
/fix-function statsplot2 --apply

/validate-function statsplot2 depth=exhaustive
/independent-reviewer statsplot2
/check-function statsplot2 --profile release
/check-function-full statsplot2
/review-function statsplot2
/release-review-function statsplot2
/security-audit-function statsplot2
```

## Categorical × Categorical

### jjbarstats

```text
/fix-function jjbarstats --apply

/validate-function jjbarstats depth=exhaustive
/independent-reviewer jjbarstats
/check-function jjbarstats --profile release
/check-function-full jjbarstats
/review-function jjbarstats
/release-review-function jjbarstats
/security-audit-function jjbarstats
```

### jjpiestats

```text
/fix-function jjpiestats --apply

/validate-function jjpiestats depth=exhaustive
/independent-reviewer jjpiestats
/check-function jjpiestats --profile release
/check-function-full jjpiestats
/review-function jjpiestats
/release-review-function jjpiestats
/security-audit-function jjpiestats
```

### jjsegmentedtotalbar

```text
/fix-function jjsegmentedtotalbar --apply

/validate-function jjsegmentedtotalbar depth=exhaustive
/independent-reviewer jjsegmentedtotalbar
/check-function jjsegmentedtotalbar --profile release
/check-function-full jjsegmentedtotalbar
/review-function jjsegmentedtotalbar
/release-review-function jjsegmentedtotalbar
/security-audit-function jjsegmentedtotalbar
```

## Categorical × Continuous

### advancedraincloud

```text
/fix-function advancedraincloud --apply

/validate-function advancedraincloud depth=exhaustive
/independent-reviewer advancedraincloud
/check-function advancedraincloud --profile release
/check-function-full advancedraincloud
/review-function advancedraincloud
/release-review-function advancedraincloud
/security-audit-function advancedraincloud
```

### jjbetweenstats

```text
/fix-function jjbetweenstats --apply

/validate-function jjbetweenstats depth=exhaustive
/independent-reviewer jjbetweenstats
/check-function jjbetweenstats --profile release
/check-function-full jjbetweenstats
/review-function jjbetweenstats
/release-review-function jjbetweenstats
/security-audit-function jjbetweenstats
```

### jjdotchart

```text
/fix-function jjdotchart --apply

/validate-function jjdotchart depth=exhaustive
/independent-reviewer jjdotchart
/check-function jjdotchart --profile release
/check-function-full jjdotchart
/review-function jjdotchart
/release-review-function jjdotchart
/security-audit-function jjdotchart
```

### jjdotplotstats

```text
/fix-function jjdotplotstats --apply

/validate-function jjdotplotstats depth=exhaustive
/independent-reviewer jjdotplotstats
/check-function jjdotplotstats --profile release
/check-function-full jjdotplotstats
/review-function jjdotplotstats
/release-review-function jjdotplotstats
/security-audit-function jjdotplotstats
```

### jjwithinstats

```text
/fix-function jjwithinstats --apply

/validate-function jjwithinstats depth=exhaustive
/independent-reviewer jjwithinstats
/check-function jjwithinstats --profile release
/check-function-full jjwithinstats
/review-function jjwithinstats
/release-review-function jjwithinstats
/security-audit-function jjwithinstats
```

### lollipop

```text
/fix-function lollipop --apply

/validate-function lollipop depth=exhaustive
/independent-reviewer lollipop
/check-function lollipop --profile release
/check-function-full lollipop
/review-function lollipop
/release-review-function lollipop
/security-audit-function lollipop
```

### raincloud

```text
/fix-function raincloud --apply

/validate-function raincloud depth=exhaustive
/independent-reviewer raincloud
/check-function raincloud --profile release
/check-function-full raincloud
/review-function raincloud
/release-review-function raincloud
/security-audit-function raincloud
```

## Continuous × Continuous

### hullplot

```text
/fix-function hullplot --apply

/validate-function hullplot depth=exhaustive
/independent-reviewer hullplot
/check-function hullplot --profile release
/check-function-full hullplot
/review-function hullplot
/release-review-function hullplot
/security-audit-function hullplot
```

### jjcorrmat

```text
/fix-function jjcorrmat --apply

/validate-function jjcorrmat depth=exhaustive
/independent-reviewer jjcorrmat
/check-function jjcorrmat --profile release
/check-function-full jjcorrmat
/review-function jjcorrmat
/release-review-function jjcorrmat
/security-audit-function jjcorrmat
```

### jjscatterstats

```text
/fix-function jjscatterstats --apply

/validate-function jjscatterstats depth=exhaustive
/independent-reviewer jjscatterstats
/check-function jjscatterstats --profile release
/check-function-full jjscatterstats
/review-function jjscatterstats
/release-review-function jjscatterstats
/security-audit-function jjscatterstats
```

## Distribution

### jjhistostats

```text
/fix-function jjhistostats --apply

/validate-function jjhistostats depth=exhaustive
/independent-reviewer jjhistostats
/check-function jjhistostats --profile release
/check-function-full jjhistostats
/review-function jjhistostats
/release-review-function jjhistostats
/security-audit-function jjhistostats
```

### jjridges

```text
/fix-function jjridges --apply

/validate-function jjridges depth=exhaustive
/independent-reviewer jjridges
/check-function jjridges --profile release
/check-function-full jjridges
/review-function jjridges
/release-review-function jjridges
/security-audit-function jjridges
```

### jwaffle

```text
/fix-function jwaffle --apply

/validate-function jwaffle depth=exhaustive
/independent-reviewer jwaffle
/check-function jwaffle --profile release
/check-function-full jwaffle
/review-function jwaffle
/release-review-function jwaffle
/security-audit-function jwaffle
```

## Lines / Network

### linechart

```text
/fix-function linechart --apply

/validate-function linechart depth=exhaustive
/independent-reviewer linechart
/check-function linechart --profile release
/check-function-full linechart
/review-function linechart
/release-review-function linechart
/security-audit-function linechart
```

### jjarcdiagram

```text
/fix-function jjarcdiagram --apply

/validate-function jjarcdiagram depth=exhaustive
/independent-reviewer jjarcdiagram
/check-function jjarcdiagram --profile release
/check-function-full jjarcdiagram
/review-function jjarcdiagram
/release-review-function jjarcdiagram
/security-audit-function jjarcdiagram
```

# jsurvival

```text
/check-module jsurvival
/check-module jsurvival --profile release
/audit-module jsurvival
/library-audit learn '2026-09-15 jsurvival.md'
/library-audit implement '2026-09-15 jsurvival.md'
/library-audit status '2026-09-15 jsurvival.md'
```

## ClinicoPath Survival

### multisurvival

```text
/fix-function multisurvival --apply

/validate-function multisurvival depth=exhaustive
/independent-reviewer multisurvival
/check-function multisurvival --profile release
/check-function-full multisurvival
/review-function multisurvival
/release-review-function multisurvival
/security-audit-function multisurvival
```

### singlearm

```text
/fix-function singlearm --apply

/validate-function singlearm depth=exhaustive
/independent-reviewer singlearm
/check-function singlearm --profile release
/check-function-full singlearm
/review-function singlearm
/release-review-function singlearm
/security-audit-function singlearm
```

### survival

```text
/fix-function survival --apply

/validate-function survival depth=exhaustive
/independent-reviewer survival
/check-function survival --profile release
/check-function-full survival
/review-function survival
/release-review-function survival
/security-audit-function survival
```

### survivalcont

```text
/fix-function survivalcont --apply

/validate-function survivalcont depth=exhaustive
/independent-reviewer survivalcont
/check-function survivalcont --profile release
/check-function-full survivalcont
/review-function survivalcont
/release-review-function survivalcont
/security-audit-function survivalcont
```

## Data Preparation

### datetimeconverter

```text
/fix-function datetimeconverter --apply

/validate-function datetimeconverter depth=exhaustive
/independent-reviewer datetimeconverter
/check-function datetimeconverter --profile release
/check-function-full datetimeconverter
/review-function datetimeconverter
/release-review-function datetimeconverter
/security-audit-function datetimeconverter
```

### outcomeorganizer

```text
/fix-function outcomeorganizer --apply

/validate-function outcomeorganizer depth=exhaustive
/independent-reviewer outcomeorganizer
/check-function outcomeorganizer --profile release
/check-function-full outcomeorganizer
/review-function outcomeorganizer
/release-review-function outcomeorganizer
/security-audit-function outcomeorganizer
```

### timeinterval

```text
/fix-function timeinterval --apply

/validate-function timeinterval depth=exhaustive
/independent-reviewer timeinterval
/check-function timeinterval --profile release
/check-function-full timeinterval
/review-function timeinterval
/release-review-function timeinterval
/security-audit-function timeinterval
```

## General Statistics

### oddsratio

```text
/fix-function oddsratio --apply

/validate-function oddsratio depth=exhaustive
/independent-reviewer oddsratio
/check-function oddsratio --profile release
/check-function-full oddsratio
/review-function oddsratio
/release-review-function oddsratio
/security-audit-function oddsratio
```

## Penalized Cox-Regression

### lassocox

```text
/fix-function lassocox --apply

/validate-function lassocox depth=exhaustive
/independent-reviewer lassocox
/check-function lassocox --profile release
/check-function-full lassocox
/review-function lassocox
/release-review-function lassocox
/security-audit-function lassocox
```

# meddecide

```text
/check-module meddecide
/check-module meddecide --profile release
/audit-module meddecide
/library-audit learn '2026-09-16 meddecide.md'
/library-audit implement '2026-09-16 meddecide.md'
/library-audit status '2026-09-16 meddecide.md'
```

## Agreement

### agreement

```text
/fix-function agreement --apply

/validate-function agreement depth=exhaustive
/independent-reviewer agreement
/check-function agreement --profile release
/check-function-full agreement
/review-function agreement
/release-review-function agreement
/security-audit-function agreement
```

## Decision

### decision

```text
/fix-function decision --apply

/validate-function decision depth=exhaustive
/independent-reviewer decision
/check-function decision --profile release
/check-function-full decision
/review-function decision
/release-review-function decision
/security-audit-function decision
```

- [x] (cleanup) `R/decision.b.R` L2766/L2773 and L2793/L2800: `falsePositiveTable` / `falseNegativeTable`
  call `try(...$deleteRows(), silent = TRUE)` twice each (before and inside `if (n_fp > 0)` / `if (n_fn > 0)`);
  the inner call is redundant. Filed from the 2026-09-27 security audit (meddecide carries no inline TODOs).
  Done by `/fix-function decision --apply` (2026-09-27).

**`/fix-function decision --apply` (2026-09-27) — results.** The gate with `decision` counted as shipped
matched the normal run exactly (0 blocking), and the baseline suite was green (121 tests). Fixed:

- `jamovi/decision.a.yaml` `version: '1.0.83'` → `'1.0.84'`. The release review's bump reached
  `R/decision.h.R` and NEWS.md, but the yaml was rewritten 3 minutes after `prepare()` and lost it, so the next
  `prepare()` would have rolled the header back. A one-analysis scratch module compiled with jamovi 28.3 gives
  a header byte-identical to the committed one. A scan of all analyses finds no other yaml/header version drift.
- The three `addRow` loops (rawCounts, FP, FN) call `private$.checkpoint(flush = FALSE)`. The default
  `flush = TRUE` serialised the whole results tree on every row (up to 500 per table) just to poll for a restart.
- The redundant inner `deleteRows()` is removed (item above).
- New regression test in `test-decision-misclassified.R`: a restart at a table checkpoint escapes `.run()` and
  raises no "Error in misclassified cases analysis" notice. It fails (2 failures) when the handler's re-raise is
  removed. Before this there was no restart test for decision: a flushing checkpoint needs RProtoBuf, which
  this dev library lacks.
- Verify: all 10 `test-decision*.R` files green (122 tests, 0 fail/error/skip/warn);
  `test-meddecide-library-audit.R` green (22 tests).

- [ ] (follow-up, gate) `tools/release_gate.py` has no check that `jamovi/<fn>.a.yaml` `version:` equals
  `version = c(...)` in `R/<fn>.h.R`. `decision` drifted (yaml 1.0.83, header 1.0.84) and the gate stayed green.
  The check is a dozen lines (regex both files, compare integer tuples); 0 hits module-wide after this fix.
- [ ] (cosmetic) `rawCounts` sorts rows alphabetically (`Neg` before `Pos`), while `rawContingency` lists the
  positive level first. The 200-row cap there cannot trigger: the analysed data holds at most 4 level combinations.

### decisioncombine

```text
/fix-function decisioncombine --apply

/validate-function decisioncombine depth=exhaustive
/independent-reviewer decisioncombine
/check-function decisioncombine --profile release
/check-function-full decisioncombine
/review-function decisioncombine
/release-review-function decisioncombine
/security-audit-function decisioncombine
```

Independent review 2026-09-29 (`development-ideas/decisioncombine-independent-review-2026-09-29.md`;
pre-fix evidence: `development-scripts/audit_decisioncombine.R`, 197 checks, 12 FAIL). Fixed the same day in the
working tree (uncommitted; `menuGroup: meddecideT`, analysis 1.0.84); the script now verifies the fixes
(`-postfix-matrix.csv`, 0 FAIL). A 22-agent adversarial review of the fixes found 18 more problems, all fixed.
- [x] IR-03 (S3): sparse-cell notice now says the log-scale intervals are approximate and can fall below 95%.
  Kept the Simel/Woolf intervals (module-wide convention); Koopman for LR is a separate, module-wide decision.
- [x] IR-01 (S2): "Test k alone" rows (2-3 tests) and pairwise Serial/Parallel rows (3 tests) in the table and the
  ranking; ties go to the rule with fewer tests; a sentence reports the J-optimal pattern union when it beats
  every listed rule. About text no longer claims "every way". Youden's J was NOT added to the individual-test
  tables: the "alone" rows show it with intervals, and the tables' `pc` column format would print J as a percent.
- [x] IR-02 (S3): per-test guard graded by the Agresti-Caffo 95% CI of J (STRONG only when wholly below 0; INFO
  "Test Performs at Chance Level" inside the CI). The first ungraded version false-alarmed on ~45% of useless tests.
- [x] IR-04 (S3), IR-05 (S4), IR-06 (S4), IR-07 (S4).
- [ ] Commit, then `Rscript _updateModules.R --dry-run` and sync to meddecide (shipped 1.0.83.05 is still the
  pre-09-28 code); re-run `AUDIT_PKG=../meddecide AUDIT_SCOPE=headline` expecting 0 FAIL; move `menuGroup` back
  from `meddecideT` when satisfied.
- [x] (pre-existing drift, not this fix) `jamovi/decision.a.yaml` says version 1.0.83 while the committed
  `R/decision.h.R` says 1.0.84: the next `jmvtools::prepare()` DOWNGRADES decision's header (seen 2026-09-29,
  reverted). ~~Bump `decision.a.yaml` to 1.0.84.~~ A hand bump cannot hold: `_updateModules.R` stamps
  `new_version`[1:3] (now 1.0.83) into the umbrella's own `.a.yaml` of every analysis it ships, T-parked ones
  included. The user's 18:49 prepare left decision at yaml 1.0.83 = header 1.0.83. Raise `new_version` in
  `_updateModules_config.yaml` if these analyses should ship as 1.0.84.

**`/check-function decisioncombine --profile release` (2026-09-29) — results.**
- Wiring: all 20 options read by the backend; every results item has a setter (4 images from `setState()`
  state only, no `requiresData` needed); all 9 checkboxes default `false`; no File/Text/vector; `menuGroup`
  was already `meddecideT`.
- Added a `welcome` "Getting Started" panel (`style_welcome`). A new analysis showed three empty tables and
  nothing else, and `.validateInputs()` said it returned quietly "to let the instructions panel speak" -- no
  such panel existed. Same `visible: (length(gold) == 0 || ...)` form as `decision.r.yaml`; the static content
  is set in `.init()` from 14 existing, translated msgids, so the i18n catalogs needed no change (IR-R2-8b).
- Variable safety: new test -- punctuation, quotes and non-ASCII in column names and in a level label give the
  plain-name table exactly, and the exported syntax parses and reproduces it (VAL-03 covered spaces only).
  Labelled parity: N/A (the wrapper `as.factor()`s every variable; the backend never renames columns).
- Version: the user's `_updateModules.R` run set `decisioncombine.a.yaml` back to 1.0.83 at 18:49 (see the
  decision item above), leaving the header at 1.0.84. Header regenerated from a one-analysis scratch compile
  (jamovi 28.3.0): the diff was the welcome item plus 84 -> 83. "analysis 1.0.84" above and in NEWS.md holds
  only if `new_version` is raised.
- Refs: `AgrestiCaffo2000` and `DescTools` added to the `.r.yaml` refs. The inversion-guard notices name the
  Agresti-Caffo interval, which `DescTools::BinomDiffCI(method = "ac")` computes; both keys already existed.
- Gates: `release_gate.py` 0 blocking, and byte-identical output with `decisioncombine` counted as shipped;
  `check_state_guards.py` 0; `theme_safe_html.py` 0 for this file; library-review greps clean.
- Verify: the 8 `test-decisioncombine*.R` files plus `test-zzz-results-rendering-contract.R`: 198 tests,
  798 expectations, 0 failed / error / skip / warning. The final welcome test, run against the pre-change copy
  in JamoviTest (synced 18:51, no `welcome` item), fails at its first expectation: "'welcome' does not exist in
  this results element". Its first draft had called the wrapper with no variable at all and failed inside
  `jmvcore::select()` instead, a path jamovi never takes.
- [ ] (advisory, reviewer class) the option-determined rows of `combinationTable`, `combinationTableCI`,
  `combinationTableCIRatios` and `crossTabTable` are built with `addRow()` in `.run()`, so they appear only after
  the run. Moving them to `.init()` changes the "no rows on an early return" contract that 9 `rowCount == 0L`
  assertions pin; `release_gate.py`'s `init_row_structure` detector does not flag this analysis.
- [ ] (docs) `vignettes/decisioncombine-documentation.md`, `decisioncombine_documentation.md` and
  `testing_decisioncombine.md` date from 2026-08-29 and miss the 09-27..29 changes (single-test and pairwise
  rows, inversion guards, the ratio CI table, About panels, welcome). Refresh with `/document-function`.
- [ ] (test data) `data-raw/decisioncombine_test_data.R` also writes CSV/XLSX/OMV, but only the 8 `.rda` are in
  `data/`, and re-running it rewrites the `.rda` the tests read. Write CSVs from the `.rda` if jamovi example
  data are wanted.
- [ ] (out of scope, found by the i18n agent) 11 Turkish msgstr in `jamovi/i18n/tr.po` reorder `%d`/`%s` slots
  without `%n$` markers: chisqposttest (5), crosstable (3), singlearm, venn, survivalcont. `sprintf()` then stops
  with "invalid format '%d'; use format %s for character objects" -- in Turkish only. Example: msgid
  "%d pairwise comparisons with %s adjustment, %d significant" -> "%s düzeltmesi ile %d ikili karşılaştırma,
  %d anlamlı". Fix with `%2$s ... %1$d` positional markers; `tools/release_gate.py` check_i18n_po_formats WARNs,
  and `test-zzz-meddecide-release-20260921.R` tolerates exactly 11.
- [ ] (i18n, needs a project-wide decision) the shared msgid "Pattern" is "Örüntü" in tr.po (also used by
  checkdata, missingdataexplorer, pathsampling, spatialanalysis), while decisioncombine's Turkish prose says
  "patern"; numbers filled into notices always use "." while Turkish prose writes "0,5".
- [ ] (optional, module-wide) LR+/LR- intervals: Koopman score interval (Fagerland 2015 §8.3) instead of the
  0.5-adjusted log interval, which under-covers (0.888) for near-perfect tests in small series. Would change
  numbers in decision, decisioncombine, decisioncompare together.

**`/check-function-full decisioncombine` (2026-09-29) — results.** Report only; no source edited (`menuGroup`
already `meddecideT`).
- Evidence: all 19 options change the output when toggled (each `show*` only its own item; the two filters
  change the bar chart, heatmap and forest plot, and by design not the decision-space plot). All 18 results
  items are populated. Oracles agree: point estimates exact; Wilson intervals match `prop.test(correct = FALSE)`
  (1e-16); LR/DOR intervals match `epiR::epi.tests` on the 16 zero-free rows (5e-12); Agresti-Caffo matches
  the hand formula. `release_gate.py` output is byte-identical with `decisioncombine` counted as shipped;
  `check_state_guards.py` 0; library-review greps clean.
- [x] (UX/safety, High) `notices` is the LAST item in `jamovi/decisioncombine.r.yaml`, so every ERROR and
  serious warning renders below the three combination tables. With 3 tests those hold 180 rows
  (20 + 100 + 60). With the plots ticked, add the space the images reserve, up to about 5,850 px; the forest
  plot alone is sized 4,050 px in `.init()`, even when an early return leaves it blank. That includes
  "Positive Levels May Be Inverted", the only detector of a swapped level. `decision` and
  `decisioncalculator` put `notices` at the top. Move it to just after `welcome`, and carry the
  `&analysisInputs` anchor with it: an alias placed before its anchor is a YAML error, and `prepare()` exits 0
  on YAML errors. Also reword the About sentence placing the missing-cases warning "at the end of the
  results" (`R/decisioncombine.b.R:118`, a msgid) and the comment at `:972`.
- [x] (severity, Medium) "Sparse Cell Counts" is a STRONG_WARNING (`R/decisioncombine.b.R:1377`) that fires
  on all 8 bundled `decisioncombine_*` datasets (n 50-400). It names up to ~15 of 20 rows, including Parallel
  and single-test rules that are sparse because they are good (the file's own comment at `:1965-1972`). Its
  text says sensitivity, specificity and J stay sound. That leaves only the ratio intervals, which already
  widen. A serious warning that always fires trains readers to skip the channel the inversion warning uses
  (CHANGELOG 2026-09-29 rule: measure a warning's false-alarm rate before shipping it). Demote to WARNING.
  Tests assert only the title, so add one that pins the severity.
- [x] (docs, Low) the `filterStatistic` description in `jamovi/decisioncombine.a.yaml` (help panel and
  `man/decisioncombine.Rd`) says the heatmap default "also includes ... Youden's J". The code leaves J out on
  purpose (`:2663-2672`; the default draws Prevalence, Sensitivity, Specificity, PPV, NPV, Accuracy, Balanced
  Accuracy). The `.r.yaml` heatmap description "all diagnostic metrics" is wrong too.
- [x] (cleanup, Low) three translated notices can never fire, yet they still reach translators, against the
  file's own rule at `:1403-1407`: "All Zero Counts" in `.analyzeSinglePattern` (`:1425`; validation
  guarantees >= 4 complete cases), and "Invalid Counts" / "All Zero Counts" in `.analyzeIndividualTest`
  (`:1073-1096`; `n_used == 0` returns first, and `table()` never yields NA or negative counts).
- [x] (cleanup, Low) `.resultsItem()` (`:30`) and the `tryCatch()` around `self$options$showAbout` (`:78`)
  were bridges for a stale `.h.R`. The header now defines both, so both are dead indirection.
  `tests/testthat/helper-decisioncombine.R` defines two helpers that no test calls, for a transition that
  has ended.
- [x] (UX, Low) With one test and the ranking ticked, the table ranks "1 candidate rule(s)" and names Test 1
  "Highest-Ranked Rule". In a one-class sample the decision-space plot is blank with no notice, while the
  other three plots get one. The `.u.yaml` LevelSelector labels "Positive Level" are Title Case, and
  `test2Positive` lacks the `enable: (test2)` that `test3Positive` has.
- [x] (enhancement) Nothing flags weak discrimination in the best rule. For a binary rule, balanced accuracy
  is the single-cut-point AUC, and the clinical profile asks for a caution below 0.7; calibrate its alarm
  rate before adding it. The Agresti-Caffo CI for J is already computed for the inversion guard and could be
  shown beside J.

**Fix pass (2026-09-30) — results.** All seven items above done; `menuGroup` still `meddecideT`, analysis
version untouched (the updater owns it). Plan cross-checked with Codex before coding; the change then went
through a 45-agent adversarial workflow (statistics, jamovi integration, old-vs-new regression, Turkish,
calibration; three skeptics per finding) and a Codex review.
- Placement: `notices` is item 2 (after `welcome`), carrying the `&analysisInputs` anchor; the About text
  and the "No Rule Performs Better Than Chance" text no longer say "at the end" / "tables above".
- Youden's J: `youdenLower`/`youdenUpper` columns (Agresti-Caffo, `.youdenCI()`), a table note naming the
  method, and a ranking-table note (`bound`) set only beside the "advantage is not established" sentence,
  which keeps its conservative Wilson-sum bound. The inversion guards now read these columns: notice
  text identical to the old recomputation in 30 of 30 inverted cases.
- Discrimination notice (`.assessTopRuleDiscrimination()`), graded on the intervals of EVERY scored rule,
  because its sentences speak for all of them (Codex and three review lenses found the first version,
  graded on the top rule alone, contradicting another rule's interval): serious "Poor Discrimination" only
  when every interval lies below 0.40; plain "Discrimination Not Established" when every interval includes 0
  and one reaches 0.40; else plain "Discrimination May Be Poor". Separate one-test wording. Printed values
  decide the bands. Hosmer-Lemeshow-Sturdivant is a notice-level reference (`setRefs()`, as in decision).
  Calibration (harness, 150 reps per cell): serious warning on an acceptable test (true J 0.45) 0.000 /
  0.000 / 0.007 at 15 / 30 / 60 per group, 0.000 with two tests; the first design was 0.26 at n 15.
- Also: "Sparse Cell Counts" is a WARNING; unreachable notices and `.resultsItem()` removed; single-test
  ranking note; blank decision-space notice; forest note for J; heatmap title and three help texts
  (filterStatistic, showHeatmap, combinationTable description); "Positive level" labels, `enable: (test2)`;
  `helper-decisioncombine.R` deleted; a dead test assertion replaced; `audit_decisioncombine.R` expectations
  updated for the two reworded sentences.
- Generated: `R/decisioncombine.h.R` from a one-analysis scratch `prepare()`; `man/decisioncombine.Rd` by
  roxygen in a scratch package (`decisioncombineClass.Rd` reproduced byte-identical; `tools::checkRd` 0).
  Catalogs by `jmvtools::i18nUpdate()`: every changed entry is decisioncombine's, 293/293 translated in
  tr.po; the shared "Poor Discrimination" msgstr is now "Zayıf Ayırt Etme" (reviewer TR-1).
- Verify: the 10 `test-decisioncombine*.R` files plus `test-zzz-results-rendering-contract.R` and
  `test-meddecide-library-audit.R` (`load_all(export_all = FALSE)`, `NOT_CRAN=true`): 234 tests, 972
  expectations, 0 failed / error / skip / warning. `development-scripts/audit_decisioncombine.R` with
  `AUDIT_SIM_R=0` (matrix written to scratch, the recorded postfix matrices untouched): 233 checks, 232 PASS,
  0 FAIL, 1 BLOCKED (the skipped simulation battery). `release_gate.py` with decisioncombine counted as
  shipped: 0 blocking and identical to the pre-change run except the catalog size (34469 -> 34481 msgids,
  0 unused); `check_state_guards.py` 0; library-review greps clean; `msgfmt -c` OK.
- [x] (calibration, pre-existing) "No Rule Performs Better Than Chance" is an ungraded point-estimate STRONG
  in a single-test analysis: it fires whenever the one test's J <= 0, e.g. 27% of samples of a test with
  true J 0.15 at 15 per group (review calibration lens). Grade it by the Agresti-Caffo interval, as the
  inversion guard is; the "Test Performs at Chance Level" suppression for eligible single tests would then
  need revisiting (IR-02 tests pin it).
  Done 2026-09-30: with one test, J <= 0 within sampling variation now gets the chance-level note (no longer
  withheld above the 10-per-group gate) and `.assessTopRuleDiscrimination()` instead; a reversal beyond
  sampling variation keeps "Positive Levels May Be Inverted". With two or three tests the warning is
  unchanged (it needs every rule's J to be exactly 0; IR-02d, audit H4). Tests: IR-02b's single-test half
  rewritten, IR-R2-4/-5 comments, CF-07, new CF-15; audit check H2d. Calibration (harness, 150 reps per
  cell, one test): the old warning fires in 0 cells; a serious warning on an acceptable test (true J 0.45)
  0.000 at 15 and 0.013 at 30 per group.
- [ ] (docs) re-run `development-scripts/audit_decisioncombine.R` with its simulations (default
  `AUDIT_SIM_R=2000`) to refresh the recorded `-postfix-matrix.csv` / `-postfix-sim-*.csv`; only the
  deterministic checks were re-run (to scratch). `vignettes/decisioncombine-documentation.md` (item above)
  also predates the J interval columns, the notices placement and the new notices.
- [ ] (release decision) NEWS.md's decisioncombine header says "analysis 1.0.84"; the code is 1.0.83 until
  `new_version` is raised (see the decision item under `### decision`).

**`/review-function decisioncombine` (2026-10-01) — results.** Report only; no source edited (`menuGroup`
already `meddecideT`).
- Evidence: an independent oracle (hand-coded Agresti-Caffo, `binom` Wilson, its own continuity and blanking
  rules) agrees on 2,665 of 2,665 cells of the three tables across six configurations (1, 2 and 3 tests,
  correlated tests with missing values, zero cells and empty patterns, a one-class reference), and on the
  ranking winner. Suite: 9 files, 209 tests, 877 expectations, 0 failed / error / skip / warning.
  `release_gate.py` identical with `decisioncombine` counted as shipped. lintr: 0 bug-linter hits. tr.po:
  207 of 207 strings translated. n = 200,000 with 3 tests and every output on: run 1.5 s, plots 1.3 s.
- [ ] (clinical safety, High) No guard for reflex / sequential testing. When Test 2 is recorded only for
  Test 1-positive patients (HER2 ISH after IHC 2+, reflex IHC), complete-case analysis drops every Test
  1-negative case. Seen: n 600, 351 dropped. "Test 1 alone" reads 100% / 0% (truth 89% / 78%), Serial reads
  sensitivity 79.7% and specificity 94.8% (truth 70.9% / 98.8%), and the ranking crowns "Test 2 alone". The
  only notice is the generic "Removed 351 case(s)". Proposed guard: STRONG when at least 10 cases miss
  test k with the reference and test j observed, all of them share one test-j result, and Fisher's exact
  test of missing(k) vs result(j) gives p < 0.001; WARNING when p < 0.001 but the pattern is not
  structural. Simulated (2,000 reps per cell, n 60 / 150 / 600): pure reflex gives STRONG 1.000 in every
  cell. MCAR at 5-30% gives STRONG 0.000 and WARNING at most 0.002. Disease-dependent missingness gives a
  WARNING only (0.095 at n 150, 0.832 at n 600). Later: compute Serial on all patients (a Test
  1-negative is Serial-negative whatever Test 2 is).
- [ ] (plot, Medium) The heatmap colours ratios on a linear scale with the RdBu poles fixed (`.plotHeatmap`).
  LR- is inverted: the worst value (3.63, "-/-") is drawn in the full blue "good" pole and the best (0.024,
  Parallel) a pale pink. LR+ / DOR compress: LR+ 13.7 and 3.97 are near-neutral, and only 60.7 is
  saturated. Fix: `transform = "log10"` for lrPos / lrNeg / dor (ggplot2 4.0.3 centres `midpoint = 1`
  correctly with it), swap the poles for lrNeg, and rescale the tile-label luminance replica on log10.
- [ ] (UX, Medium) 613 words of always-on footnotes under the combination table (row_kinds 211, haldane
  221, joint_estimation 60, column_reading 53, youden_ci 38, multiplicity 30). Most of it repeats the
  opt-in About panel, against the playbook rule that explanatory text renders only when enabled. Keep
  youden_ci, multiplicity and a one-line correction note; move the rest behind `showAbout`. "PPV/NPV
  Interpretation" (INFO) also fires on every ordinary run.
- [ ] (UX, Low) The two CI tables are always visible: 40 + 24 rows with 2 tests, 100 + 60 with 3. Gate
  them behind an option, or move the estimate (95% CI) into the main table.
- [ ] (hygiene, Low) Twelve `aes()` / tidyselect names have no global binding (`Pattern`, `Value`, `Metric`,
  `pattern`, `Label`, `LabelColour`, `estimate`, `statistic`, `sens`, `spec`, `youden`, `rowType`). That
  means R CMD check NOTEs. Use `.data$` (`rlang .data` is already imported at line 8 and unused).
  `has_test3` (`.populateFrequencyTables`) is assigned but never used.
- [ ] (enhancement) Paired McNemar comparisons (within the disease-present cases for sensitivity, within the
  disease-absent for specificity) of the top rule against each of its own tests. Bootstrap
  optimism-corrected J for the selected rule (best of up to 20 on the same data). A J = 0 chance diagonal
  and ggrepel labels on the decision-space plot. A copy-ready report sentence for the top rule.

**Fix pass (2026-10-01, user: "all") — results.** Plan reviewed by Codex and a four-lens design workflow
before coding (statistics, guard calibration, jamovi integration, clinical wording); both changed the design.
`menuGroup` still `meddecideT`; analysis version untouched (the updater owns it).
- [x] 4. `.data$` in every `aes()` (incl. the ambiguous `aes(shape = corrected)`), `cols = -"pattern"` in tidyselect;
  `has_test3` removed. codetools: 0 undeclared names (was 12).
- [x] 2. Heatmap: LR+ / LR- / DOR coloured on log10 centred on 1, LR- poles swapped, legend in raw units, limits always
  include the midpoint (a single tile or identical tiles no longer paint the neutral colour). Non-degenerate fills
  byte-identical to before for proportions.
- [x] 1. `.screenSelectiveMissingness()` in `.validateInputs()`, before the complete-case exits (existing exit order
  kept). Per variable k (reference + each test) against each other test j and, with three tests, "the other two
  disagree": recording-rate ratio rho; flagged at rho >= 1.25 with p < 0.001 (exact Mantel-Haenszel stratified by the
  reference for a test k, Fisher for the reference) and >= 5 missing; STRONG at rho >= 2; one line per k; raw levels
  named for an equivocal trigger. Simulated (2,000 reps/cell): MCAR STRONG <= 0.05%, WARNING <= 0.35%; disease-dependent
  never STRONG; reflex / referee / verification 99.95-100% STRONG; equivocal reflex 70% at n 60, 100% from n 150.
- [x] 3. Notes 613 -> about 200 words (row_kinds, haldane with the per-branch rule, youden_ci incl. multiplicity,
  conditional ppv_npv quoting the prevalence); joint_estimation / column_reading / multiplicity removed; PPV/NPV notice
  removed; About now states the empty-margin rule correctly; Assumptions describe the new table and the screen.
- [x] 5a. `showCITables` (default true).
- [x] 5b. `pairedComparisonTable` (rows in `.init()`): nested Parallel/Serial rows get the signed Wilson interval of the
  reclassified share and no p (McNemar would be 2^(1 - b)); Majority gets Newcombe method 10 (shared helper) and McNemar
  mid-p (Fagerland 2013, new ref). Newcombe moved to `R/utils-paired-proportions.R`; decisioncompare now calls it.
  **Fixed a shipped decisioncompare bug on the way:** integer overflow in the margin product stopped any analysis with a
  few hundred cases per group and paired differences on (2,000 cases: "missing value where TRUE/FALSE needed");
  byte-identical results where it worked before (n 60/150/400).
- [x] 5c. `optimismCorrection` + `nBoot` (1000) + `seed` (42): bootstrap of the whole ranking over its `scored` set,
  multinomial pattern counts within each reference group, control-variate estimator (never negative, ~10x lower Monte
  Carlo error), `withr::local_seed`; Corrected J / Expected drop columns, optimism + seed notes, `harrell2015` ref only
  when it ran, stability ("picked again in x%"), plain-words sentence when corrected J <= 0. Matches an independent
  patient-level bootstrap within 0.01 (RF-05g).
- [x] Generated: `R/decisioncombine.h.R` from a one-analysis scratch `prepare()` (jamovi 28.3.0; diff = new options /
  table / columns only); `man/decisioncombine.Rd` by roxygen in a scratch package (`decisioncombineClass.Rd`
  byte-identical; `tools::checkRd` 0). Catalogs by `i18nUpdate()` (snapshot first): tr.po 87 added, 15 removed (all
  decisioncombine), 0 translations lost; 46 new decisioncombine entries translated, plus the shared empty "Change";
  `msgfmt -c` OK; decisioncombine 328/328 translated. **Collateral:** 41 untranslated msgids from other analyses'
  uncommitted `.u.yaml` suffix/label rewrites (diagnosticsamplesize, survivalPower, biomarkerdiscovery, ihcscoring, ...)
  became extractable and are now in the catalogs.
- [x] Verify: 20 test files (10 decisioncombine, 6 decisioncompare, rendering contract, meddecide library audit,
  init-row runtime, file naming, meddecide release): 352 tests, 1,489 expectations, 0 failed / error / skip / warning.
  Oracle 2,665/2,665 cells on the final code. `release_gate.py` 0 blocking, identical with decisioncombine counted as
  shipped (only +1 citation, +72 catalog msgids). lintr: 0 bug-linter hits. `_updateModules.R --dry-run` plans
  `utils-paired-proportions.R` for meddecide (decisioncompare) and JamoviTest (decisioncombine), exit 0.
- [x] Post-implementation verification (four-lens workflow: regression vs HEAD, statistics, guard, integration;
  stopped before its skeptic phase, the HIGH finding reproduced by hand). 24 findings, all fixed:
  - HIGH: `mantelhaen.test(exact = TRUE)` fits a uniroot() interval that underflowed on large selective data and
    crashed the analysis from ~1,700 reflex cases (HEAD ran). Now only its p is used: tryCatch to the asymptotic
    test, `fisher.test(conf.int = FALSE)`; ties when p underflows go to the larger statistic (a 3-test reflex
    chain names the direct trigger). RF-01g runs 2,000 / 3,000-case reflex and referee designs.
  - Screen severity now the Mantel-Haenszel rate ratio WITHIN reference groups (same scale as the stratified
    test): a masked 2-fold within-group difference is flagged, disease-driven missingness is never flagged, and
    small-group noise no longer escalates. Counts reported per reference group. New predictors for the reference
    standard: "any test positive" and "the tests disagree" (discrepant resolution). Consequence sentences only
    once the table is built with both outcomes (store, then `.emitMissingnessNotices()`). Re-simulated (2,000
    reps/cell): MCAR STRONG <= 0.15%, WARNING <= 0.55%; structural designs 99.9-100%.
  - Heatmap: data range when tiles differ (fills identical to HEAD), natural scale for identical tiles, prevalence
    neutral. Paired table hidden on early return; its refs per run (Majority only); `harrell2015` declared in yaml
    (updater trims refs to the yaml). RNG kind pinned in `withr::local_seed`. `.u.yaml` bootstrap boxes need Test 2.
    Wording: two rule counts, "Wilson score" not "exact", the McNemar/interval disagreement, Assumptions names the
    table; three Turkish corrections. RF-05i tests the optimism where it is large and known exactly (0.1215 by
    enumeration).
  - Verified: 20 files, 354 tests, 1,511 expectations, 0 failed / error / skip / warning; oracle 2,665/2,665;
    release gate 0 blocking and identical with decisioncombine counted as shipped; i18n 337/337 translated,
    `msgfmt -c` OK; header diff = refs only; codetools 0; lintr bug linters 0.
- [ ] (user) Commit; `Rscript _updateModules.R` to sync meddecide (decisioncompare + the new helper) and JamoviTest; then
  `Rscript --vanilla tools/submodule_smoke.R ../meddecide`.
- [ ] (i18n, other analyses) translate the 41 collateral msgids, or re-run `i18nUpdate()` after that work lands.
- [ ] (optional) Koopman score interval for LR (module-wide decision, unchanged); a second independent driver of
  missingness is not named (one line per variable, the strongest).

**`/release-review-function decisioncombine` (2026-10-01) — results.** `menuGroup` already `meddecideT`; analysis
version untouched (the updater owns it). Only `R/decisioncombine.b.R` changed, so no `prepare()`/`document()` and no
catalog update (no `.()` string changed).
- Evidence (scratch oracle sharing no code with the analysis): 1,488 cells of the combination and two CI tables in
  3 configurations (2 tests; 3 tests with 3% missing; 3 tests at n 70 with zero cells and empty patterns) to 1e-9;
  46 zero-free LR/DOR intervals equal `epiR::epi.tests`; the paired table's 46 rows equal hand counts, `binom`
  Wilson, `ratesci` MOVER-Wilson (Newcombe method 10; it reproduces Newcombe's published 0.0569 to 0.3404) and the
  `exact2x2` mid-p; the expected drop equals a patient-level stratified bootstrap with Harrell's plain estimator
  (B 20,000) within 4 Monte Carlo SE in 3 designs incl. a near-tie, stability within 0.6 points. Missingness screen:
  severity equals the `epiR` Mantel-Haenszel risk ratio thresholds in 5 constructed designs (incl. rho exactly 2);
  values missing completely at random (20% per variable, n 150 / 600, 2 and 3 tests, 1,200 runs): 0 serious, 2
  plain warnings.
- [x] (crash, Critical) `.screenSelectiveMissingness()`'s `ratio()` multiplied integer counts. Any sample of about
  93,000+ cases with five values missing in one variable, missing completely at random, stopped the analysis with
  "missing value where TRUE/FALSE needed" (reproduced at 100,000 / 200,000). `as.numeric()` at the product; counts
  stay integers for the notice text. Test RR2-01.
- [x] (silent blank, Major) `.analyzeSinglePattern()` kept `tp_adj <- tp` as an integer when no correction applied:
  from two cells above 46,341 the DOR and its interval were blank with no notice (6 of 8 rows at 200,000), and the
  forest-plot notice blamed "a pattern no patient shows". RR2-02.
- [x] (Minor) the seed note read "Random seed: 1e+05" for `seed = 100000` from R syntax (jmvcore's `format()` on a
  double); `as.integer()`. RR2-03.
- [ ] (wording, Minor, not changed) the partial-verification explanation for joint predictors says the predictive
  values "can all be biased ... for every test and rule"; the PPV of an exact-pattern row is unbiased when the
  reference depends only on the pattern. Errs on the cautious side; changing the msgid means redoing the Turkish.
- Verify: 21 files (10 decisioncombine incl. the 3 RR2 tests, 6 decisioncompare, rendering contract, meddecide
  library audit, init-row runtime, file naming, meddecide release): 357 tests, 1,519 expectations, 0 failed / error /
  skip / warning (baseline 354 / 1,511). The 3 RR2 scenarios fail on HEAD (crash; DOR NA + an R warning; "1e+05") and
  pass on the tree (`HEAD:R/decisioncombine.b.R` vs tree, sys.source harness). `release_gate.py` 0 blocking,
  identical before/after and with decisioncombine counted as shipped; `check_state_guards.py` 0;
  `check_uyaml_duplicate_names.py` OK; `render_ui.sh decisioncombine` renders, no error; library-review greps clean.
  Runtime: n 200,000 reflex design 0.5 s.
- [ ] (user) Commit; `Rscript _updateModules.R --dry-run`, then sync (JamoviTest carries decisioncombine while it is
  `meddecideT`); `Rscript --vanilla tools/submodule_smoke.R ../JamoviTest`; move `menuGroup` back to `meddecide`
  when satisfied (promotion: re-run `release_gate.py` first).

**`/fix-function decisioncombine --apply` (2026-10-01) — plan.** `menuGroup` already `meddecideT`; no peer session.
Baseline: the 10 `test-decisioncombine*.R` files, 233 tests / 1,002 expectations, 0 failed / error / skip / warning.
Clean (probed, no change): wiring of every option and result item, `.fmt` placeholders, refs keys, declared
dependencies, generated syntax for 1 / 2 / 3 tests (parses and runs), special-character names and levels, numeric /
logical / tibble input, a jamovi row filter (`addedPattern` row numbers), every validation exit, all four plots in 11
configurations (no R warning or error), the documented `histopathology` example.
Acceptance: a constant test is named by a notice and no notice misdescribes its structural zeros; empty patterns no
longer appear in "Sparse Cell Counts"; sampling zeros still do; no number in any table changes.
- [x] (A, error handling) A test that is constant among the complete cases (always positive, or its positive level never
  occurs) runs with no notice naming the cause. One test: a serious "Poor Discrimination" whose advice ("the likelihood
  ratios still show how far each result moves the probability of disease") cannot apply, plus "Sparse Cell Counts".
  Two or three tests: nothing. Fixed: STRONG_WARNING "{test} Has Only Positive Results" / "... Has No Positive Results"
  from `.prepareData()`, judged on ALL the test's recorded results (a test left with one result by missing values is
  the missingness notice's case, whose cause this one would misname) and only with both reference outcomes present;
  `.assessTopRuleDiscrimination()` stays silent for such a single test (`.constantTests`). FX-01..04.
- [x] (B, wrong notice) `.assessSparseCounts()` exempted an empty disease margin (VAL-01 / C44) but not an empty TEST
  margin, so every pattern nobody shows, and every always/never-positive rule, was reported as resting on "very few
  cases", although `.analyzeSinglePattern()` applies no correction there and the ratios are blank or exactly 1. Fixed:
  the same four empty margins the correction skips. Behaviour reversal vs `test-decisioncombine-edge-cases.R:94`
  (2026-08-28 asserted the sparse notice for a constant test1, raised there only by its four structural rows): that
  test now asserts the new notice and no sparse notice. FX-05.
- [x] (C, from the Codex review) "Discrimination Not Established" (two or three tests) said "the 95% confidence interval
  of every rule scored here includes 0" while the condition is only that no lower limit exceeds 0; an exact pattern at
  J -0.30, interval -0.486 to -0.076, contradicted it. Now "No rule scored here has a 95% confidence interval wholly
  above 0". The one-test wording ("The interval includes 0") is right: a test wholly below 0 gets the inversion
  warning instead. FX-06.
- [x] (D, from the Codex review) The collective "Positive Levels May Be Inverted" said a reversed level leaves each
  rule's sensitivity and specificity "swapped"; it complements them (1 - x). Now "then describe results read the
  wrong way round", and "no clinician would apply" for "can apply". FX-07.
- [x] (E, from the Codex review) "Test {test} Has No Complete Cases" could not fire (validation guarantees four joint
  complete cases); now a bare defensive return, two msgids fewer for translators.
- [x] (F, from the Codex review) The empty-state gate tested gold and Test 1 only: Test 2 chosen first returned
  silently while Test 1 first drew "No Gold Standard". All four slots now. FX-08.
- [x] Regression tests: `tests/testthat/test-decisioncombine-fix-function.R` (8 tests, 28 expectations). On the pre-fix
  file (sys.source harness) FX-01, 02, 05, 06, 07, 08 fail and the two over-firing guards FX-03 / FX-04 pass; all 8
  pass on the fix. i18n: `jmvtools::i18nUpdate()` (catalog diff = the 6 new, 2 reworded, 2 removed msgids only; the
  tool also rewrapped 17 long single-line Turkish msgstr from earlier sessions, text identical) and Turkish for
  the 8 new / reworded msgids; `msgfmt -c` OK; a second `i18nUpdate()` is idempotent; decisioncombine 341/341
  translated.
- [x] Verify (results below).

**Results.** Changed: `R/decisioncombine.b.R` only in source (no yaml, so `R/decisioncombine.h.R`, `0000.yaml` and
`man/` are untouched and need no `prepare()` / `document()`), the three catalogs, the new test file, and one assertion
in `test-decisioncombine-edge-cases.R`. No number in any table changes. Verified: the 11 `test-decisioncombine*.R`
files + rendering contract + init-row runtime + file naming + meddecide library audit + meddecide release: 16 files,
297 tests, 1,342 expectations, 0 failed / error / skip / warning (baseline for the 10 original files: 233 / 1,002,
unchanged; the edge-case file gains one expectation). `release_gate.py`: 0 blocking, 9 advisory, byte-identical with
decisioncombine counted as shipped. Probes with no defect found: wiring of every option and result item, `.fmt`
placeholders (parser check, 0 mismatches), refs keys, declared dependencies, generated syntax for 1 / 2 / 3 tests
(parses and runs), special-character names and levels, numeric / logical / tibble input, a jamovi row filter, every
validation exit, all four plots in 11 configurations (no R warning or error), the documented `histopathology` example.
Known limit, not changed: a test left with one result among the complete cases because fewer than 5 values are
missing (below the missingness screen's floor) still gets only the generic "Removed N case(s)" notice.
- [ ] (user) Commit; `Rscript _updateModules.R --dry-run`, then sync JamoviTest; move `menuGroup` back to `meddecide`
  when satisfied (re-run `release_gate.py` first).

### decisioncompare

```text
/fix-function decisioncompare --apply

/validate-function decisioncompare depth=exhaustive
/independent-reviewer decisioncompare

/check-function decisioncompare --profile release
/check-function-full decisioncompare
/review-function decisioncompare
/release-review-function decisioncompare
/security-audit-function decisioncompare
```

### nogoldstandard

```text
/fix-function nogoldstandard --apply

/validate-function nogoldstandard depth=exhaustive
/independent-reviewer nogoldstandard

/check-function nogoldstandard --profile release
/check-function-full nogoldstandard
/review-function nogoldstandard
/release-review-function nogoldstandard
/security-audit-function nogoldstandard
```

## Decision Calculators

### cotest

```text
/fix-function cotest --apply

/validate-function cotest depth=exhaustive
/independent-reviewer cotest
/check-function cotest --profile release
/check-function-full cotest
/review-function cotest
/release-review-function cotest
/security-audit-function cotest
```

### decisioncalculator

```text
/fix-function decisioncalculator --apply

/validate-function decisioncalculator depth=exhaustive
/independent-reviewer decisioncalculator
/check-function decisioncalculator --profile release
/check-function-full decisioncalculator
/review-function decisioncalculator
/release-review-function decisioncalculator
/security-audit-function decisioncalculator
```

### sequentialtests

```text
/fix-function sequentialtests --apply

/validate-function sequentialtests depth=exhaustive
/independent-reviewer sequentialtests
/check-function sequentialtests --profile release
/check-function-full sequentialtests
/review-function sequentialtests
/release-review-function sequentialtests
/security-audit-function sequentialtests
```

## ROC

### enhancedROC

```text
/fix-function enhancedROC --apply

/validate-function enhancedROC depth=exhaustive
/independent-reviewer enhancedROC
/check-function enhancedROC --profile release
/check-function-full enhancedROC
/review-function enhancedROC
/release-review-function enhancedROC
/security-audit-function enhancedROC
```

### psychopdaROC

```text
/fix-function psychopdaROC --apply

/validate-function psychopdaROC depth=exhaustive
/independent-reviewer psychopdaROC
/check-function psychopdaROC --profile release
/check-function-full psychopdaROC
/review-function psychopdaROC
/release-review-function psychopdaROC
/security-audit-function psychopdaROC
```

## Prediction Models

### lassologistic

```text
/fix-function lassologistic --apply

/validate-function lassologistic depth=exhaustive
/independent-reviewer lassologistic
/check-function lassologistic --profile release
/check-function-full lassologistic
/review-function lassologistic
/release-review-function lassologistic
/security-audit-function lassologistic
```

## Decision Curve Analysis

### decisioncurve

```text
/fix-function decisioncurve --apply

/validate-function decisioncurve depth=exhaustive
/independent-reviewer decisioncurve
/check-function decisioncurve --profile release
/check-function-full decisioncurve
/review-function decisioncurve
/release-review-function decisioncurve
/security-audit-function decisioncurve
```

## Power (menuGroup: Power)

### kappaSizeCI

Follow-ups from the kappaSizePower release review (2026-10-14, `development-ideas/kappaSizePower-validation-2026-10-14.md`):

- [x] `.fmtCount()` (`R/kappaSizeCI.b.R:204`) uses `signif(x, 2)` beside "k of m cells are below 5": an expected
  count of 4.95-4.99 prints as "5". kappaSizePower's guard (`R/kappaSizePower.b.R` `.fmtCount`) is the fix (VAL-11).
  Still open 2026-10-16 (now `:221-225`): 10 binary designs print "the smallest expected count is 5, and the number
  of cells below 5 is 1 of 3", e.g. 3 raters, p .24, kappa0 .50 [.30, .70].
  Fixed 2026-10-16: kappaSizePower's guard ported; tests (end-to-end design + 4.94/4.95/4.99/4.9996/5).
- [x] The CI-width N evaluates the cells at the typed proportions. Check whether the achieved interval width
  assumes the proportions known, as the power N did (kappaSizePower VAL-09).
  Resolved by IR-kappaSizeCI-01 (`.rmlSlopes` / `.governingSlopes`). `/review-function` 2026-10-16: an independent
  oracle (lgamma cells, nlminb/optimize, uniroot on the expected-data limits) gives the same n in 10/10 designs,
  with limits inside the target under both fixed and re-estimated proportions at n, and not at n - 1.

Follow-ups from `/review-function` (2026-10-16, after 04ba8033d; tests 668/668, oracle 10/10, lintr 0 real):

- [x] Docs: the `kappaL` `R:` description (`jamovi/kappaSizeCI.a.yaml:97`, so also `man/kappaSizeCI.Rd:31` and
  `.h.R`) says n is set by "the distance from kappa0 to the nearer limit". Wrong when the other limit binds:
  kappa0 .75 [.60, .85] needs 167; moving the nearer kappaU to .95 leaves 167, moving kappaL to .70 gives 1,211.
  Reword as "the limit that governs n (usually, not always, the nearer one)"; then `prepare()` + `document()`.
  Fixed 2026-10-16 in both `ui:` and `R:` (the `ui:` text said the same), Turkish adapted; test guards it.
- [x] UX: the validation messages say "kappaL" / "kappaU" (`R/kappaSizeCI.b.R:34,40,45`), but the UI labels are
  "Lower confidence limit" / "Upper confidence limit", so those names appear nowhere on screen. Add "(kappaL)" /
  "(kappaU)" to the `.u.yaml` labels as "Anticipated kappa (kappa0)" already does, or reword the messages.
  Either way the msgids change, so re-translate them in tr.po.
  Fixed 2026-10-16: labels now "... (kappaL)" / "... (kappaU)", Turkish filled; test checks every id in a message is on a label.
- [x] UX: the Notes Html is about 480 words on every run (default binary design, 4 raters), and the Study
  Explanation and the kappaSize Summary pane are always visible too. Keep the two safety caveats visible (planning
  expectation, not a guarantee; goodness-of-fit interval, not Wald). Move the method detail behind an
  off-by-default checkbox (models, closed-form n, ADK vs beta-binomial, Cohen equivalence, coverage advice).
  Fixed 2026-10-16: `showExplanations` (Methodology + Study Explanation) and `showSummary` (kappaSize output + its
  "ensure" caveat), both off, in an "Additional Output" CollapseBox. Always shown: warnings, answer, planning-expectation,
  goodness-of-fit-not-Wald, Cohen/rater-bias, and the re-estimation-failed sentence. Also fixed (found by Codex): with
  the restricted fit failed, the Methodology claimed re-estimation while the next sentence said it was not done.
- [x] Cleanup: the time-out comment (`R/kappaSizeCI.b.R:535-546`) cites 0.999/0.001, six raters, 0.70 [0.60, 0.80]
  as never returning. Since the smaller-proportion-first sort (`:500`) that design sizes in 0.8 s (n = 38,375).
  0.9999/0.0001 and the 3- and 5-category extremes I tried are refused by the closed-form ceiling before the
  engine runs. Keep the backstop, but correct the example.
  Fixed 2026-10-16: comment now calls the example historical; a 166-design search found no current trigger.
- [x] Unrelated, found via `test-meddecide-library-audit.R`: it fails at `:964` because `lassologistic`'s
  `methodComparison` row keys are now `beta10, smallest, maxscaled, full`, while the test still expects
  `schneeweiss`.
  Fixed 2026-10-16: the expectation now reads `smallest` (the rename was deliberate, 2026-10-12); 107/107.

```text
/fix-function kappaSizeCI --apply

/validate-function kappaSizeCI depth=exhaustive
/independent-reviewer kappaSizeCI
/check-function kappaSizeCI --profile release
/check-function-full kappaSizeCI
/review-function kappaSizeCI
/release-review-function kappaSizeCI
/security-audit-function kappaSizeCI
```

### kappaSizeFixedN

Follow-ups from the kappaSizePower release review (2026-10-14):

- [x] `.fmtCount()` (`R/kappaSizeFixedN.b.R:56`) has the same `signif(x, 2)` / "below 5" contradiction (kappaSizePower VAL-11).
- [x] The lower confidence bound treats the proportions as known; check against a simulation with them estimated
  (kappaSizePower VAL-09).

```text
/fix-function kappaSizeFixedN --apply

/validate-function kappaSizeFixedN depth=exhaustive
/independent-reviewer kappaSizeFixedN
/check-function kappaSizeFixedN --profile release
/check-function-full kappaSizeFixedN
/review-function kappaSizeFixedN
/release-review-function kappaSizeFixedN
/security-audit-function kappaSizeFixedN
```

### kappaSizePower

```text
/fix-function kappaSizePower --apply

/validate-function kappaSizePower depth=exhaustive
/independent-reviewer kappaSizePower
/check-function kappaSizePower --profile release
/check-function-full kappaSizePower
/review-function kappaSizePower
/release-review-function kappaSizePower
/security-audit-function kappaSizePower
```

# OncoPath

```text
/check-module OncoPath
/check-module OncoPath --profile release
/audit-module OncoPath
/library-audit learn '2026-09-22 OncoPath.md'
/library-audit implement '2026-09-22 OncoPath.md'
/library-audit status '2026-09-22 OncoPath.md'
```

## Missing-value cells and zero-row notices — `/fix-function` waterfall, swimmerplot, diagnosticmeta (2026-10-18)

Source: `quality-reports/ONCOPATH_CHECK_MODULE_2026-10-18-evening.md` findings 1-3, widened by a Codex sweep.
Acceptance: no visible numeric cell holds a double NA/NaN in the sweep scenarios; zero rows with variables assigned
show a notice and stay idle (the policy `test-waterfall-basic.R` encodes); unconfigured state unchanged; no new
msgid without a Turkish msgstr; all existing suites of the three analyses green.

- [x] Reproduce: baseline NaN-cell sweep, 27 cells in 8 of 19 scenarios (`quality-reports/fix-oncopath-cells-2026-10-18/`)
- [x] Route the three analyses to `menuGroup: OncoPathT`; timestamped backups (moved back to `OncoPath` in `9b6b72a4d`)
- [x] `.tableValues()` boundary helper (the ihcheterogeneity 1.1.0 idiom) in all three classes; every table write goes through it
- [x] Zero rows: WARNING notice after the variable check (diagnosticmeta, waterfall); delete waterfall's unreachable branch
- [x] Regression tests, red against the old code first (`test-oncopath-missing-cells.R`: 37 failures on the old code, 67/67 now)
- [x] Verify: parse + AST diff, `prepare()`, QA install (sweep 0, sibling suite, probes), umbrella suites of the three analyses, release gate, smoke
- [ ] Verify in the jamovi GUI: OncoPathQA module installed, click-path in `quality-reports/fix-oncopath-cells-2026-10-18/gui-check/README.md` (manual)
- [x] NEWS + CHANGELOG; menuGroups moved back and OncoPath regenerated (`5f19e4a`)
- [ ] Copy `test-oncopath-missing-cells.R` into OncoPath by hand (renaming every `ClinicoPath`); `mirror_to_submodule.R` skips tests the sibling does not have
- [ ] Update TC-04 (zero rows) in `vignettes/testing_diagnosticmeta.md` and `vignettes/testing_waterfall.md`: idle + WARNING, now covered by a test

Results: commit `628e90840`. Sweep 27 → 0 NaN cells; statistics battery 64/64 with every value unchanged; 41 existing
test files identical before and after. A NULL cell shows as "." in jamovi, not blank. Review follow-ups (partial
selection on zero rows, notice placement, swimmerplot's zero-row message): see
`quality-reports/ONCOPATH_RELEASE_PROFILE_2026-10-18-night.md`.

## OncoPath 1.1.3 pre-submission review (2026-11-07)

Record: `../OncoPath/docs/audit/presubmission-20261107/README.md`. 3 HIGH + 5 MEDIUM fixed in the four
umbrella `.b.R` files; new tests `test-<analysis>-presubmission-20261107.R`; OncoPath regenerated.

- [x] Fixes + regression tests (red on old sibling, green on fixed); Turkish (88 msgids) in `jamovi/i18n/tr.po`
- [x] Vignettes (36 mismatches), README, NEWS 1.1.3, 0000.yaml spelling; gate 0 blocking; smoke PASS; engine 0 problems
- [ ] User: open the five example `.omv` files in jamovi with 1.1.3, let them re-run, save (results are from 1.1.2)
- [ ] Deferred: diagnosticmeta numeric-covariate intercept at 0 (centre + say so?) - changes displayed numbers
- [ ] Deferred: swimmerplot "data cutoff" option for ongoing lines with a blank end time (new option)
- [ ] Deferred: ihcheterogeneity explicit "Measurement scale: continuous / ordinal" option (value-count heuristic
      cannot separate Allred from coarsely recorded percentages)

## OncoPath module-audit findings — fixed (2026-10-19)

Source: `../OncoPath/docs/audit/MODULE_AUDIT_REPORT_20261019-1535.md` (4 MEDIUM, 30 LOW). Record:
`quality-reports/fix-oncopath-audit-2026-10-19/README.md`.

- [x] MEDIUM: ihcheterogeneity slope on the pair mean; swimmerplot ambiguous censoring words; waterfall no-evaluable reject;
      diagnosticmeta `.rocLabel()` at note and cell sinks
- [x] LOW items fixed in all four analyses (see the record); markup-template split deliberately not done (house decision)
- [x] Tests (4 new files), 62 files / 996 tests green; prepare/document; i18n (65 Turkish); sweeps 0; gate 0 blocking; updater dry run clean
- [ ] User: `Rscript _updateModules.R OncoPath` to carry the fixes into the sibling
- [ ] Follow-up: diagnosticmeta "Sensitivity"/"Specificity" noun splices at `small_sample_`, `degenerate_`, omnibus notes;
      swimmerplot `.("no recorded response")` category splice and the two-meaning `"NE"` msgid

## waterfall release-review defects — `/fix-function waterfall --apply` (2026-10-19)

Source: the 19 distinct confirmed waterfall findings of `quality-reports/ONCOPATH_RELEASE_PROFILE_2026-10-18-night.md`
(R80 release-blocking; R68, R69/R75, R74, R85, R86 medium; R70-R73/R79, R76/R81, R77, R82-R84, R87-R90 low), digest in
`quality-reports/fix-waterfall-2026-10-19/findings.md`; Codex plan beside it. Acceptance: each finding's executed repro
no longer shows the defect; no measured row is dropped without a count; row order never changes a category; every
description of best response matches the options used; all waterfall/OncoPath suites green; every changed msgid has Turkish.

- [x] Route to `menuGroup: OncoPathT`; backups `quality-reports/fix-waterfall-2026-10-19/backup-20261019-135159/`
- [x] Rows: untimed assessments disclosed and their reason given (R80); same-visit order largest-first (R74); exact-value
      grouping (R76); NA-safe raw baseline check
- [x] Rules and text: opt-in `measurementUnit` with the 5 mm rule (R68); `.bestResponseRule()` in notice/glossary and an
      options-aware Methods/Main Results (R69/R75); denominator notes (R70); capped-CR count (R77)
- [x] Plots/UI: spider legend and labels (R71); NA bars dropped with caption (R72); spider median removed (R73); annotation
      tracks in a VariableSupplier (R85); notices first, sorted (R86); option titles, Time unit placement (R87); palettes (R88)
- [x] Other: group note + notice (R82); `.rejectRun()` (R83); unconditional ORR/DCR wide-CI notice (R84); one generator per
      panel, one report per extreme value (R89); title (R90); non-estimable Fisher OR text (found by the NaN sweep)
- [x] Tests: 10 old-behaviour assertions revised in 5 files; new `test-waterfall-release-profile-fixes.R` 20 tests, 18 red on the backup backend
- [x] Verify: prepare/document (waterfall header + Rd only); 53 repros re-run; 19 suites 322 tests green; battery 15/15;
      NaN sweep 0 in 9 scenarios; Turkish smoke clean; gate 0 blocking
- [x] Adversarial review (wf_02f384d5-267, 10 agents): 14 confirmed items fixed (Unknown overrides counted as supplied,
      SD footnote/glossary under 5 mm, captions, no-time wording, group colours, events.js recist branch, texts, test gaps)
- [x] i18n (55 new Turkish msgstrs), NEWS, CHANGELOG, record README
- [ ] Hand-off (user): menuGroup back to `OncoPath`; regenerate OncoPath (`--dry-run` first); check in jamovi that the
      Annotation tracks box takes a variable (R85 is a client-side behaviour no R test can show)

**Results (2026-10-19).** Record: `quality-reports/fix-waterfall-2026-10-19/README.md`. R80: untimed scans counted and named;
R74: six row permutations of duplicated visits give one answer, matching an independent oracle; R68: with a unit stated the
5 mm rule agrees with the oracle on 40 simulated patients (3 of 40 change); R69: Methods and notices follow the options.

## swimmerplot release-review defects — `/fix-function swimmerplot --apply` (2026-10-19)

Source: the 18 distinct confirmed swimmerplot findings of `quality-reports/ONCOPATH_RELEASE_PROFILE_2026-10-18-night.md`
(R44, R45/R54/R55, R46 release-blocking; R47/R50, R48/R57, R49, R51/R60, R52, R53, R56/R63, R58, R59, R61, R62, R64, R65,
R66, R67), digest in `quality-reports/fix-swimmerplot-2026-10-19/findings.md`. Acceptance: each finding's executed repro no
longer shows the defect; no ORR/DCR or manuscript rate when a response label is not a RECIST category; the best-response rule
is stated whenever it was derived from several rows; no Yes/No, TRUE/FALSE or 1/2 censoring column is read without the user
choosing the event value; one censoring coding drives both the arrows and the follow-up; all swimmerplot/OncoPath suites
green; every changed msgid has Turkish.

- [x] Route to `menuGroup: OncoPathT`; backups `quality-reports/fix-swimmerplot-2026-10-19/backup-20261019-121927/`
- [x] Response: withhold ORR/DCR on any non-RECIST value, row level, naming it (R46); remission synonyms; best-response rule
      note, glossary, copy-ready (R44); tie rule by (start, end, PD first) (R47/R50); pure RECIST check in group tests (R51/R60)
- [x] Censoring: `censorCoding` List option (a Level broke 168 wrapper calls - required argument) and one coding per run
      for arrows and follow-up (R45/R54/R55, R48/R57); full-cohort fallback and reason text (R53); empty censoring and group explained (R59)
- [x] Milestones/events: unreadable values counted and warned (R56/R63); window from all episodes (R52); event-marker
      counts over labelled rows (R58); names default "" (R65)
- [x] Other: group-conflict reject only when used (R61); plausibility WARNING (R62); export panel wording/reset (R64);
      About text (R49); YYYYMMDD (R66); time-unit title (R67); asSource quotes String/List options
- [x] Tests: revised old-behaviour assertions in 5 files; new `test-swimmerplot-release-profile-fixes.R` 26 tests, 25 red on the backup backend
- [x] Verify: prepare/document (swimmerplot header + Rd only); 52 repros re-run; 16 suites 279 tests / 1213 expectations green;
      battery 21/21; NaN sweep 0 in 11 scenarios; Turkish smoke 0 errors; gate 0 blocking; 10-agent review, 13 confirmed items fixed
- [x] i18n (62 new Turkish msgstrs; all 518 swimmerplot msgids translated; `msgfmt -c` OK), NEWS, CHANGELOG, record README
- [ ] Hand-off (user): menuGroup back to `OncoPath`; regenerate OncoPath (`--dry-run` first); sibling vignette
      `swimmerplot-unified-comprehensive.Rmd:439` passes `censorVar = "EventType"` (now "not readable") - fix and mention `censorCoding`
- [ ] Follow-up (data): `swimmerplot_immuno`, `_milestones`, `_dates`, `_grouped` code `Censored = 1` for no death/progression
      (1 = censored; `data-raw/swimmerplot_test_data.R:147/261/385/435`) - the analysis reads 1 = event; regenerate as an event column
- [ ] Follow-up: unreadable event times are reported as "no event time"; give events the milestone per-slot bookkeeping

**Results (2026-10-19).** Record: `quality-reports/fix-swimmerplot-2026-10-19/README.md`. R46: ORR/DCR withheld and the values
named; R45: a Yes/No column waits for its coding, and either polarity matches survfit; R44: the unconfirmed rule is stated
wherever it was derived; R53: fallback 7 (all patients), was 5.

## ihcheterogeneity release-review defects — `/fix-function ihcheterogeneity --apply` (2026-10-19)

Source: the 19 distinct confirmed ihcheterogeneity findings of `quality-reports/ONCOPATH_RELEASE_PROFILE_2026-10-18-night.md`
(R24 release-blocking; R25, R30-R32, R36 medium; R26/R40, R27/R35, R28, R29, R33, R34, R37-R39, R41-R43, C2 low), digest in
`quality-reports/fix-ihcheterogeneity-2026-10-19/findings.md`. Acceptance: each finding's executed repro no longer shows the
defect; one offset region names only itself (pairwise rows, no leave-one-out spill-over); swapping two regions gives the mirrored
verdict; an all-identical difference row is never ruled out; the ratio interval keeps the TOST near nominal at a 20% margin;
CV tests do not reject on unequal measurement counts; no visible pointer to a hidden panel; all ihcheterogeneity/OncoPath suites
green; every changed msgid has Turkish.

- [x] Route to `menuGroup: OncoPathT`; backups `quality-reports/fix-ihcheterogeneity-2026-10-19/backup-20261019-111700/`
- [x] Bias rule: pairwise rows for the inter-regional design (R24, R31) relative to the pair mean (R34); Fieller ratio CI for
      ruled-out and material (R33); constant rows never ruled out, no CIs, sign-test material veto, ICC CIs blank at MSE = 0 (R30)
- [x] Texts: interval the rule used in `.biasSentence`, m-aware Methods/Methodology (R27/R35); pair-aware warning,
      recommendations, report and summary; scope note and visible pointers (R26/R40); variance shares (R25); kw_unit (R29)
- [x] Data: drop the pooled-IQR outlier check (R28); CV tests on cases with every measurement (R32); ICC complete-case n (R36);
      skipped correlations named (R38); k < 2 reasons (R39); strategy note as a notice (R41)
- [x] Plumbing: blank narratives before a reject (R37); a.yaml docs (R42); cell-safe labels (R43); asSource (C2)
- [x] Tests: 8 old-behaviour assertions revised (leave-one-out labels/slope, t-based ratio CIs, ICC 1-to-1 limits, wording, a synthetic fixture); `test-ihcheterogeneity-release-profile-fixes.R` 21 tests / 87 expectations, 21 red on the backup backend; 22 suites 296 tests / 1221 expectations green
- [x] Verify: prepare/document (ihcheterogeneity header and Rd docs only, routing line); 49 repros re-run (`repro-after/`); battery 20/20 (16 values identical to 1.1.0, 4 new-rule oracles); NaN/Inf/NA sweep 0 in 10 scenarios; Turkish smoke 8 scenarios 0 errors; gate 0 blocking; 10-agent review, confirmed items fixed in rounds 2-3
- [x] i18n (70 new Turkish msgstrs; all 501 ihcheterogeneity msgids translated; `msgfmt -c` OK), NEWS, CHANGELOG
- [ ] Hand-off (user): menuGroup back to `OncoPath`; regenerate OncoPath (`--dry-run` first); mirror `test-oncopath-library-audit.R`;
      re-render the sibling vignette `ihcheterogeneity-comprehensive.Rmd` (its printed output at :144 shows the old
      'High sampling variability' label; no leave-one-out wording found)
- [ ] Follow-ups: waterfall `showClinicalSummary`/`showAboutAnalysis` R descriptions (R42 companion); `OptionString` quoting in
      waterfall/swimmerplot/diagnosticmeta `asSource` (C2 companion; swimmerplot milestone names fail to parse)

**Results (2026-10-19).** Record: `quality-reports/fix-ihcheterogeneity-2026-10-19/README.md`. R24: only the offset region is
named; R31: a 6% pair is no longer hidden behind ±4.6% contrasts; R33: ruled out 4.4% / material 5.1% at the margin (was
10.4% / 10.2%); R32: CV tests 5.0% / 5.0% with 60% of a compartment incomplete (was 39% / 61% with unequal counts).

## diagnosticmeta release-review defects — `/fix-function diagnosticmeta --apply` (2026-10-19)

Source: the 19 confirmed diagnosticmeta findings of `quality-reports/ONCOPATH_RELEASE_PROFILE_2026-10-18-night.md`
(R01 high/blocking, R02-R03 medium, the rest low/info) plus S08 and S01; Codex plan in
`quality-reports/fix-diagnosticmeta-2026-10-19/`. Acceptance: each finding's executed repro no longer shows the
defect; Deeks statistic and verdict identical under all four zero-cell settings; under `none` every model uses every
study; no visible cell shows NaN/Inf; the statistics battery unchanged except where a fix changes a result by
design (listed); all diagnosticmeta and OncoPath suites green; every changed msgid has a Turkish msgstr.

- [x] Route to `menuGroup: OncoPathT`; backups `quality-reports/fix-diagnosticmeta-2026-10-19/backup-20261019-072859/`
- [x] Validation: one final "Studies excluded" notice (R10/R21); missing vs repeated identifiers (R18); repeated rows as non-independent, STRONG_WARNING (R03); zero rows with a partial selection (S01)
- [x] Counts: raw counts to Deeks and the funnel (R01); single-study +0.5 for heterogeneity and meta-regression under `none` (R02); raw participant totals (R04); notices and option text (R22, a.yaml); drop the set-level power warning (R21)
- [x] Inference: zero Knapp-Hartung factor gives NULL cells and a note (S08)
- [x] Bivariate status: convergence check and retry (R13); cleared model and a study-point SROC fallback (R15/R20); method-aware few-studies text (R17)
- [x] Text: PHM verdicts only from a converged fit (R16/R19); LR intervals and band qualifier (R06); descriptive bands and SROC wording (R07); R05; R11 crossover; R23 labels. No clearWith change: no hsrocresults cell or note depends on `bivariate_analysis`, and the PHM text that does is a notice, rebuilt every run
- [x] Tests: revised 5 old-behaviour assertions (release-fixes :71 and :92, audit-fixes :400-405, critical-release :12-21, library-audit :232); new `test-diagnosticmeta-release-profile-fixes.R` (16 tests, 92 expectations): 15 red on the backup backend, R23 red on the backup a.yaml; 17 diagnosticmeta/OncoPath suites 197 tests / 876 expectations green
- [x] Verify: parse; `prepare()` (only `diagnosticmeta.h.R` docs + the 0000.yaml routing line) and `document()` (only the Rd); all 44 diagnosticmeta repros re-run on the fix (`repro-after/`); 18 suites 215 tests / 1003 expectations green; battery 28/28 (1.1.0 values to 4e-15, two by-design rows replaced); NaN/Inf sweep 0 cells in 18 scenarios; Turkish smoke 19 scenarios, 0 sprintf failures; gate 0 blocking; adversarial review (5 lenses, 5 skeptic judges) - confirmed items fixed in round 2
- [x] i18n: `i18nUpdate()` (stale msgids 27 -> 0), 52 new + 5 previously missing Turkish msgstrs, `msgfmt -c` OK; NEWS; CHANGELOG
- [ ] Hand-off (user): move `menuGroup` back to `OncoPath`; `Rscript _updateModules.R --dry-run`, then regenerate OncoPath; mirror `test-oncopath-critical-release.R` and `test-oncopath-library-audit.R` (`tools/mirror_to_submodule.R`); add `test-diagnosticmeta-release-profile-fixes.R` to the sibling if wanted; update the sibling vignette `diagnosticmeta-comprehensive.Rmd` (:104 checklist -> one independent 2x2 table per study; :195 old keys `treatment_arm`/`empirical`; :234-240 Deeks example under `constant` - re-run, the statistic now uses the raw counts)
- [ ] Out of scope, follow-up: re-save `diagnosticmeta_test_categorical.omv` with `imaging_modality` (C3, needs the GUI)
- [ ] Follow-up: univariate REML (metafor Fisher scoring) can fail to converge on a zero-heavy margin now that zero-cell studies stay in (18 of 20 studies with FN = 0; same as `constant` before). The margin shows the metafor error note; consider one retry with `control = list(stepadj = 0.5, maxiter = 1000)`

**Results (2026-10-19).** `R/diagnosticmeta.b.R`, `jamovi/diagnosticmeta.a.yaml`, regenerated `diagnosticmeta.h.R`/`.Rd`, `jamovi/i18n/*`, 5 revised + 1 new test file. Every confirmed finding's executed repro no longer shows the defect (R01: 100% 'Not interpretable' under every setting, was 55-73% false asymmetry; R02: `none` = `constant`, null false positives 23% -> 10%; R13: the natural `vc` cycle is caught and withheld). Record: `quality-reports/fix-diagnosticmeta-2026-10-19/README.md`.

## IHC Heterogeneity

### ihcheterogeneity

```text
/validate-function ihcheterogeneity depth=exhaustive
/independent-reviewer ihcheterogeneity
/check-function ihcheterogeneity --profile release
/check-function-full ihcheterogeneity
/review-function ihcheterogeneity
/release-review-function ihcheterogeneity
/security-audit-function ihcheterogeneity
/fix-function ihcheterogeneity --apply
```

## Diagnostic Meta-Analysis

### diagnosticmeta

```text
/validate-function diagnosticmeta depth=exhaustive
/independent-reviewer diagnosticmeta
/check-function diagnosticmeta --profile release
/check-function-full diagnosticmeta
/review-function diagnosticmeta
/release-review-function diagnosticmeta
/security-audit-function diagnosticmeta
/fix-function diagnosticmeta --apply
```

## Visualization

### swimmerplot

```text
/validate-function swimmerplot depth=exhaustive
/independent-reviewer swimmerplot
/check-function swimmerplot --profile release
/check-function-full swimmerplot
/review-function swimmerplot
/release-review-function swimmerplot
/security-audit-function swimmerplot
/fix-function swimmerplot --apply
```

### waterfall

```text
/validate-function waterfall depth=exhaustive
/independent-reviewer waterfall
/check-function waterfall --profile release
/check-function-full waterfall
/review-function waterfall
/release-review-function waterfall
/security-audit-function waterfall
/fix-function waterfall --apply
```


# check articles

source .venv/bin/activate

.claude/completions/review_article_stats_save.sh "aqaf082" \
  "/Users/serdarbalci/Documents/GitHub/ClinicoPathJamoviModule/temp3/aqaf082.pdf"

.claude/completions/review_article_stats_save.sh "Thyroid-CNN" \
  "/path/paper.pdf" "/path/supplement.html" "/path/notes.md"

.claude/completions/review_article_stats_save.sh "Example-URL" \
  "<https://example.com/article.html>"

> pdftotext

> markitdown path-to-file.pdf -o document.md
<https://github.com/microsoft/markitdown>

> marker_single /path/to/file.pdf --output_dir
marker_single /Users/serdarbalci/Documents/GitHub/ClinicoPathJamoviModule/vignettes-OncoPath/literature/cluster-ihc/carvalho2011.pdf --output_dir /Users/serdarbalci/Documents/GitHub/ClinicoPathJamoviModule/vignettes-OncoPath/literature/cluster-ihc/
<https://github.com/datalab-to/marker>

> /review-article-stats '/Users/serdarbalci/Documents/GitHub/ClinicoPathJamoviModule/temp/untitled folder/Multi-modal convolutional neural network-based thyroid cytology classification and diagnosis - ScienceDirect.md'
'/Users/serdarbalci/Documents/GitHub/ClinicoPathJamoviModule/temp/untitled folder/Multi-modal convolutional neural network-based thyroid cytology classification and diagnosis - ScienceDirect.html'
'/Users/serdarbalci/Documents/GitHub/ClinicoPathJamoviModule/temp/untitled folder/1-s2.0-S0046817725001558-main.pdf'
'/Users/serdarbalci/Documents/GitHub/ClinicoPathJamoviModule/temp/untitled folder/1-s2.0-S0046817725001558-main.md'

claude --no-mcp --no-tools "/review-article-stats Deep-Learning-Based-Prediction" \
  "/Users/.../Deep-Learning-Based-Prediction.md" \
  "/Users/.../Deep-Learning-Based-Prediction.html" \
  "/Users/.../Deep-Learning-Based-Prediction.pdf" \
  "/Users/.../Deep-Learning-Based-Prediction.txt"

## check and update each function

echo "/document-function " | claude
claude "/document-function "

echo "/check-function FUNC_NAME" | claude
echo "/checkpoint FUNC_NAME" | claude
echo "/prepare-translation FUNC_NAME" | claude
echo "/review-function FUNC_NAME" | claude
echo "/fix-function FUNC_NAME" | claude
echo "/document-function FUNC_NAME" | claude

^menuGroup:\s*\S+(?<![TD2])$
^menuGroup:\s*\S+([T])$

(menuGroup:\s.*)T2$
$1D

(menuGroup:\s.*?)(T3|T2|T1|T)$

gemini: /chat share log.json
gemini: ctrl+s copy mode

use gemini to make Readiness for Clinicians and Pathologists assessment and Use Case Example Generation for each function.

You are an expert R-package and jamovi developer and an expert in biostatistics working with pathologists and clinicians.
Development guides is under vignettes folder starting with jamovi_
Critically evaluate FUNC_NAME function.
Is it mathematically and statistically accurate?
Evaluate if data flow is correct. Are arguments from .a.yaml correctly read. Is the data flow in .b.R correct. Are the results displayed in .r.yaml appropriately. Evaluate if .u.yaml is user friendly and contains all necessary options.
Is it ready to be used by clinicians and pathologists?
Is it ready for release?
Evaluate it for clinical, statistical, logical, and mathematical problems.
Fix issues and implement recommendations. Do not remove functionality.

> how does FUNC_NAME handle varibale with empty spaces and characters in them.
Is it necessary to implement escapeVariableNames logic from modelbuilder to FUNC_NAME.
In tables and plots I see the modified names that is why I am asking
Can we apply labelled logic as in oddsratio

Check this javascript usage <https://github.com/yurismol/jYS/blob/master/jamovi/js/mout.events.js> and <https://github.com/yurismol/jYS/blob/74d32adc0114df6288f38fea7534afc7385a9a1a/jamovi/mout.u.yaml#L39>  to implement it for clinical presets
<https://github.com/yurismol/jYS/blob/74d32adc0114df6288f38fea7534afc7385a9a1a/R/mout.b.R>

jmvtools::prepare();devtools::document();devtools::load_all();data <- readr::read_csv("~/Desktop/survival_pancreas_T2_to_T3_upstage_10072025.csv");stagemigration(data = data, oldStage = T_AJCC8_gr, newStage = T_modified_gr, survivalTime = OverallTime, event = Outcome, eventLevel = "DEAD")

jmvtools::prepare();devtools::document();devtools::load_all();data <- readr::read_csv("/Users/serdarbalci/Documents/GitHub/ClinicoPathJamoviModule/data/diagnostic_meta_test.csv");diagnosticmeta(
    data = data,
    study = study_name,
    true_positives = true_positives,
    false_positives = false_positives,
    false_negatives = false_negatives,
    true_negatives = true_negatives,
    covariate = NULL,
    hsroc_analysis = TRUE,
    meta_regression = TRUE,
    heterogeneity_analysis = TRUE)

jmvtools::prepare();devtools::document();devtools::load_all();data <- readr::read_csv("/Users/serdarbalci/Documents/GitHub/ClinicoPathJamoviModule/data/ihc_breast_cancer.csv");ihccluster(
    data = data,
    catVars = vars(ER_Status, PR_Status),
    caseId = NULL,
    clinicalVars = vars())

data <- jmvReadWrite::read_omv(fleInp = "/Users/serdarbalci/Desktop/meddecide_debug.omv")

update .u.yaml to make it user friendly. make all relevant features to be together.

remove all dummy code and hardcoded values. make them all work with inputs. implement real function instead of placeholders.

prepare comprehensive test data generator under data-raw and prepare the data  as csv under data folder

To lower the computation make all default checkboxes to be false in .a.yaml

! Rscript -e "jmvtools::prepare()"
! Rscript -e "devtools::document()"
! Rscript -e "devtools::load_all()"
! Rscript -e "devtools::check()"
! Rscript -e "pkgdown::build_site()"

Rscript _updateModules.R

/check-function FUNC_NAME
/check-function-full FUNC_NAME
/review-function FUNC_NAME
/fix-function FUNC_NAME
/generate-test-data FUNC_NAME
/update-refs FUNC_NAME
/document-function FUNC_NAME
/jamovify-function FUNC_NAME --apply
/security-audit-function FUNC_NAME

fix issues, implement recommendations and enhancements

---
<!-- prepare an agent team to work on functions: lassointro, lassocox, adaptivelasso, highdimcox, ncvregcox, plscox, grouplasso, sparsegrouplasso, pcacox: -->

prepare an agent team to work on function: lassocox:

- all agents are experts in R-package and jamovi development and biostatistics working with pathologists and clinicians.
- lead agent will orchestrate the team, observe agent process, delegate next work, update the sonograph log file. Will make sure no functionality is removed and favor functionality. finally, it will check if jmvtools::prepare();devtools::document() is error free.
- a sonograph function will record the team's process in a log file.
- one agent will check if the function is mathematically and statistically accurate?
- one agent will check if data flow is correct. Are arguments from .a.yaml correctly read. Is the data flow in .b.R correct. Are the results displayed in .r.yaml appropriately. Evaluate if .u.yaml is user friendly and contains all necessary options.
- one agent will check if it is ready to be used by clinicians and pathologists?
- one agent will check if it is ready for release?
- one agent will suggest improvements.
- one agent will update .u.yaml to make it user friendly. make all relevant features to be together.
- one agent will remove all dummy code and hardcoded values. make them all work with inputs. implement real function instead of placeholders.
- one agent will check if .a.yaml follows vignettes/jamovi_a_yaml_guide.md
- one agent will check if .b.R follows vignettes/jamovi_b_R_guide.md
- one agent will check if .r.yaml follows vignettes/jamovi_r_yaml_guide.md
- one agent will check if .u.yaml follows vignettes/jamovi_u_yaml_guide.md
- one agent will check if .js follows vignettes/jamovi_js_guide.md
- one agent will check if .a.yaml follows vignettes/jamovi_actions_guide.md
- one agent will check if .a.yaml follows vignettes/jamovi_formula_guide.md
- one agent will check if .a.yaml follows vignettes/jamovi_i18n_guide.md
- one agent will check if .a.yaml follows vignettes/jamovi_module_patterns_guide.md
- one agent will check if .a.yaml follows vignettes/jamovi_plots_guide.md
- one agent will check if .a.yaml follows vignettes/jamovi_tables_guide.md
- one agent will run /check-function with the function name and make relevant fixes
- one agent will run /check-function-base with the function name and make relevant fixes
- one agent will run /check-function-full with the function name and make relevant fixes
- one agent will run /review-function with the function name and make relevant fixes
- one agent will run /fix-function with the function name and make relevant fixes
- one agent will run /document-function with the function name and prepare documentation
- one agent will run /generate-test-data with the function name and generate test data
- one agent will run /prepare-translation with the function name and generate translation
- one agent will run /social-media-promo with the function name and generate social media promotion text
- one agent will run /update-refs with the function name and update references

---

Always use available 'skills' when possible. Keep the output organized.
Use these skills to update qmd files, codes,text, analysis, and interpretations in the project:
  pubmed-database
  biopython
  biorxiv-database
  openalex-database
  citation-management
  scholar-evaluation
  clinical-decision-support
  clinical-reports
  exploratory-data-analysis
  hypogenic
  hypothesis-generation
  literature-review
  peer-review
  scientific-brainstorming
  scientific-critical-thinking
  scientific-visualization
  scientific-schematics
  generate-image
  scientific-slides
  scientific-writing
  research-grants
  statistical-analysis
  statsmodels
  paper-2-web
  matplotlib
  scikit-learn
  scikit-survival
  plotly
  seaborn
  aeon
  docx
  xlsx
  pptx
  latex-posters
  pdf
  markitdown
  histolab
  pathml
  shap
  omero-integration
  pydicom
  pytorch-lightning

update DESCRIPTION, NEWS, README, and function Roxygen documentations after each implementation or daily.

! Rscript -e "pkgdown::build_site()"
! Rscript -e "pkgdown::build_site(examples = FALSE, lazy = TRUE, preview = FALSE)"

run jmvtools::prepare() to see if there are any errors
run devtools::document() to see if there are any errors

prepare a realistic data to test the features in detail
move csv files under data folder.
move data generation files under data-raw folder.
move documentation files under module specific vignettes folder.

read this study, evaluate it. update omentum study results and pathsampling implementation accordingly.

│ │ - GEE (Generalized Estimating Equations) - Major undertaking                                         │ │
│ │ - Mixed Model ANOVA - Major undertaking                                                              │ │
│ │ - Comprehensive Diagnostic Accuracy Module - Separate module needed                                  │ │
│ │ - Multiple Testing Corrections Suite - Separate module needed

Routinely we have following: BiopsyNumber, Total Number of Blocks, How many of these blocks have tumor, If there is a tumor what is the first block number, if there is a tumor in which blocks is it present. We have these information. We cannot know if there were tumor if we submitted whole omentum.
We do not know if surgeon has sent correct tissue that is beyond us. In macroscopy we take samples/blocks from submitted tissue. 5-10 blocks per case. there will be theoretical false negative due to gross sampling or false negative due to microscopic sampling (small tumors may be lost with trimming). we cannot be certain for this. we are trying to identify the number of minimum sections taken to get the highest correct answer for the patient.
Some tumors (serous) tend to metastasise more than others (endometrioid). So it may be informative to add negative cases to understand the tumor biology, the probability of metastasising in that tumor.
To continue this session, run codex resume 0199d3a9-6a19-7f91-8124-a9d493708b4a.

---

---

## 📋 **Overview**

This roadmap outlines planned enhancements for the ClinicoPath jamovi module ecosystem, designed specifically to work within **jamovi's tabular data structure**. All features are adapted to work with:

- **Rectangular data frames** (rows = observations, columns = variables)
- **Variable types**: Continuous (numeric), Nominal (factor), Ordinal (ordered factor)
- **Case-by-case data** (no longitudinal/nested structures without reshaping)
- **Single dataset per analysis** (no multi-table joins in UI)

---

### **Phase 3: Health Economics (Sprints 5-6)**

#### **[M] Cost-Effectiveness Analysis**

*Economic evaluation with ICERs and CEACs*

**Jamovi Data Structure**:

```yaml
Required Variables:
  - strategy: Nominal factor (intervention arms)
  - patient_id: Unique identifier
  - total_cost: Continuous (currency)
  - total_qaly: Continuous (quality-adjusted life years)

Optional Variables:
  - psa_iteration: Numeric (for probabilistic sensitivity analysis)
  - subgroup: Nominal factor

Expected Data Format (one row per patient per strategy):
| patient_id | strategy    | total_cost | total_qaly | psa_iteration |
|------------|-------------|------------|------------|---------------|
| 001        | Treatment   | 15000      | 8.5        | 1             |
| 001        | Control     | 5000       | 7.2        | 1             |
| 002        | Treatment   | 18000      | 9.1        | 1             |
```

**Implementation**:

- ICER calculation with confidence intervals
- Cost-effectiveness plane scatter plots
- Cost-effectiveness acceptability curves (CEAC)
- Net monetary benefit at various willingness-to-pay thresholds
- One-way and two-way sensitivity analysis
- R packages: `heemod`, `dampack`, `BCEA`

**Outputs**:

- ICER table with incremental costs/QALYs
- CE plane (scatter plot of cost vs effect)
- CEAC curve (probability cost-effective vs WTP threshold)
- Tornado diagram for sensitivity analysis

---

### **Phase 4: Advanced Features (Sprint 7+)**

---

---

#### **[L] Automated Reporting**

*Manuscript-ready outputs*

**Implementation**:

- STARD/TRIPOD compliance templates
- Natural language summaries of diagnostic performance
- Journal-formatted tables (NEJM, Lancet, JAMA)
- Export to DOCX with embedded tables/figures
- R packages: `reporter`, `officer`, `flextable`

---

## 🏥 **2. jSurvival Module Enhancements**

### **Phase 1: Competing Risks (Sprints 1-2)**

---

### **Phase 2: Model Validation (Sprints 3-4)**

---

### **Phase 3: Advanced Models (Sprints 5-6)**

#### **[M] Parametric Survival Models**

*AFT and flexible parametric models*

**Jamovi Data Structure**:

```yaml
Required Variables:
  - time: Continuous (time to event or censoring)
  - event: Binary (0=censored, 1=event)
  - covariates: Multiple continuous or categorical predictors

Expected Data Format (one row per patient):
| patient_id | time | event | age | treatment | biomarker |
|------------|------|-------|-----|-----------|-----------|
| 001        | 24.5 | 1     | 65  | chemo     | 12.5      |
| 002        | 18.3 | 0     | 72  | surgery   | 8.3       |
```

**Implementation**:

- Accelerated failure time (AFT) models
  - Distributions: Weibull, Log-normal, Log-logistic, Gamma
- Royston-Parmar flexible parametric models (splines on log-hazard)
- Model comparison via AIC/BIC
- Survival, hazard, and hazard ratio curves
- Time-varying effects (interaction with time)
- R packages: `survival::survreg`, `flexsurv`, `rstpm2`

**Outputs**:

- Coefficient table with acceleration factors (AFT)
- Survival curves from parametric models
- Hazard curves (smooth, not step functions)
- Model fit comparison table

---

#### **[M] Frailty & Clustered Data**

*Multi-level survival analysis*

**Jamovi Data Structure**:

```yaml
Required Variables:
  - time: Continuous
  - event: Binary
  - cluster_id: Nominal factor (e.g., hospital, surgeon, family)
  - covariates: Multiple predictors

Optional Variables:
  - cluster_level_var: Continuous (e.g., hospital volume)

Expected Data Format (one row per patient, clustered by hospital):
| patient_id | hospital_id | time | event | age | treatment |
|------------|-------------|------|-------|-----|-----------|
| 001        | Hospital_A  | 24.5 | 1     | 65  | chemo     |
| 002        | Hospital_A  | 18.3 | 0     | 72  | surgery   |
| 003        | Hospital_B  | 36.0 | 1     | 58  | chemo     |
```

**Implementation**:

- Shared frailty models (random effects at cluster level)
- Individual frailty models (unobserved heterogeneity)
- Frailty distributions: Gamma, Log-normal
- Variance partition coefficients (cluster-level variance)
- Robust standard errors (cluster sandwich estimators)
- R packages: `survival::coxph` with `frailty()`, `frailtypack`, `coxme`

**Outputs**:

- HR table with cluster-adjusted SEs
- Frailty variance estimate
- Intra-cluster correlation (ICC)

---

### **Phase 4: Recurrent Events & Multi-State (Sprint 7+)**

#### **[M] Recurrent Event Models**

*Multiple events per patient*

**Jamovi Data Structure**:

```yaml
# Long format: one row per event
Required Variables:
  - patient_id: Identifier (multiple rows per patient)
  - event_number: Numeric (1st, 2nd, 3rd event...)
  - time_to_event: Continuous (time from baseline or previous event)
  - event_occurred: Binary
  - covariates: Patient-level or time-varying

Optional Variables:
  - time_origin: Continuous (for gap-time vs calendar-time)

Expected Data Format (long format, multiple rows per patient):
| patient_id | event_num | time_to_event | event | age | treatment |
|------------|-----------|---------------|-------|-----|-----------|
| 001        | 1         | 5.2           | 1     | 65  | chemo     |
| 001        | 2         | 3.8           | 1     | 65  | chemo     |
| 001        | 3         | 7.1           | 0     | 65  | chemo     |
| 002        | 1         | 12.5          | 1     | 58  | surgery   |
```

**Implementation**:

- Andersen-Gill (AG) model: treats events as independent
- Prentice-Williams-Peterson (PWP) models: stratified by event number
- Gap-time vs calendar-time approaches
- Marginal vs conditional models
- Cumulative mean function plots
- R packages: `survival::coxph` with `cluster()`, `reReg`, `reda`

**Outputs**:

- HR table for recurrent event rate
- Cumulative mean function plot (expected number of events over time)
- Event-specific HRs (PWP models)

---

#### **[L] Multi-State Models**

*State transition modeling (PFS → OS)*

**Jamovi Data Structure**:

```yaml
# Long format: one row per transition
Required Variables:
  - patient_id: Identifier
  - from_state: Nominal factor (state at transition start)
  - to_state: Nominal factor (state at transition end)
  - transition_time: Continuous
  - covariates: Patient-level predictors

Expected Data Format (one row per transition per patient):
| patient_id | from_state  | to_state    | trans_time | age | treatment |
|------------|-------------|-------------|------------|-----|-----------|
| 001        | Progression-Free | Progression | 12.5    | 65  | chemo     |
| 001        | Progression | Death       | 24.8       | 65  | chemo     |
| 002        | Progression-Free | Death   | 18.3       | 58  | surgery   |
```

**Implementation**:

- State transition diagrams (illness-death models)
- Transition-specific hazard ratios
- Transition probability matrices
- State occupation probabilities over time
- Path-specific effects (e.g., PFS → progression → death)
- R packages: `mstate`, `msm`

**Outputs**:

- Transition hazard ratio tables
- State occupation plot (stacked areas)
- Transition probability curves

---

#### **[L] Cure Models**

*Long-term survivor modeling*

**Jamovi Data Structure**:

```yaml
Required Variables:
  - time: Continuous (follow-up time)
  - event: Binary
  - covariates: Predictors of cure and survival

Expected Data Format (one row per patient):
| patient_id | time | event | age | stage | treatment |
|------------|------|-------|-----|-------|-----------|
| 001        | 120  | 0     | 45  | I     | chemo     | # Potential cure
| 002        | 24   | 1     | 72  | IV    | palliate  |
```

**Implementation**:

- Mixture cure models (cured fraction + survival of uncured)
- Non-mixture cure models (promotion time models)
- Cure fraction estimation with CI
- Cure probability by covariates
- R packages: `flexsurvcure`, `smcure`, `cuRe`

---

### **Phase 5: Non-PH Handling (Sprint 8)**

---

---

## 📈 **3. JJStatsPlot Module Enhancements**

### **Phase 1: Bug Fixes & Polish (Sprint 1)**

---

---

### **Phase 2: Feature Parity (Sprints 2-3)**

---

---

#### **[M] Enhanced Customization**

*User-controlled plot aesthetics*

**⏳ Enhancement Opportunities (Future):**

- ⏳ P-value symbol conversion (asterisks vs numeric)
- ⏳ Font size controls (axis, title, annotation sliders)
- ⏳ Font family selector (Arial, Times, Helvetica)
- ⏳ Legend position controls (top, bottom, left, right, none)
- ⏳ Centralized appearance configuration

**Jamovi Data Structure**: No changes (applies to all existing plots)

**Implementation**:

- P-value symbol conversion
  - Checkbox: "Use symbols instead of p-values"
  - Options: asterisks (*, **, ***), daggers (†, ‡), NS notation
- Custom color palettes
  - Preset palettes: viridis, ColorBrewer, ggplot2 default
  - Manual color picker for key elements
- Theme presets
  - Journal styles: NEJM, Lancet, JAMA, Nature
  - Publication-ready: theme_classic(), theme_bw()
- Font controls
  - Font size sliders (axis, title, annotation)
  - Font family selector (Arial, Times, Helvetica)
- Legend customization
  - Position: top, bottom, left, right, none
  - Title customization

**UI additions** (in all JJStatsPlot `.u.yaml` files):

- "Appearance" section with nested options
- Color palette dropdown
- Symbol notation checkbox
- Theme preset dropdown

---

### **Phase 3: Advanced Plots (Sprint 4)**

#### **[L] Plot Combining & Layout**

*Multi-panel publication figures*

**Jamovi Data Structure**:

```yaml
# User creates multiple plots, then combines
Option: Select existing plots to combine
  - plot1: Dropdown (select from current plots)
  - plot2: Dropdown
  - layout: Grid layout (1x2, 2x1, 2x2, etc.)
```

**Implementation**:

- Patchwork/cowplot integration for multi-panel layouts
- Aligned axes across panels
- Shared legends
- Panel labeling (A, B, C, etc.)
- R packages: `patchwork`, `cowplot`

---

#### **[L] Extended Plot Types**

*Additional ggstatsplot visualizations*

**Jamovi Data Structure**:

```yaml
# Raincloud plots
Required Variables:
  - continuous_var: Continuous
  - group_var: Nominal factor

# Enhanced correlation matrices
Required Variables:
  - variables: Multiple continuous variables
```

**Implementation**:

- Raincloud plots (violin + box + raw data points)
- Enhanced correlation matrices with hierarchical clustering
- Grouped correlation plots (by third variable)
- Bayesian correlation with BF
- R packages: `ggstatsplot`, `ggdist`, `ggrain`

---

### **Phase 4: Workflow (Sprint 5)**

#### **[L] Export & Reproducibility**

*High-quality outputs*

**Implementation**:

- High-resolution export
  - Format options: PDF (vector), SVG (vector), PNG/TIFF (raster)
  - DPI control: 72 (screen), 300 (print), 600 (high-res)
  - Size presets: Journal column width, full page
- R code export
  - "Export R code" button: saves script to reproduce plot
  - Includes all parameters and data filtering
- Batch plot generation
  - Create multiple plots with varying parameters
  - Export all at once

---

## 📋 **4. ClinicoPathDescriptives Module Enhancements**

### **Phase 1: Effect Sizes & Statistical Rigor (Sprints 1-2)**

---

### **Phase 2: Advanced Data Structures (Sprints 3-4)**

#### **[M] Multiple Imputation Support**

*MI-aware descriptive statistics*

**Jamovi Data Structure**:

```yaml
# Imputed datasets must be stacked in long format
Required Variables:
  - .imp: Numeric (imputation number: 0=original, 1=imp1, 2=imp2, etc.)
  - .id: Patient identifier
  - all other variables as usual

Expected Data Format (long format, m=5 imputations):
| .imp | .id | age | biomarker | outcome |
|------|-----|-----|-----------|---------|
| 0    | 001 | 45  | NA        | disease | # Original data
| 1    | 001 | 45  | 12.5      | disease | # Imputation 1
| 2    | 001 | 45  | 13.1      | disease | # Imputation 2
| ...  | ... | ... | ...       | ...     |
| 5    | 001 | 45  | 12.8      | disease | # Imputation 5
```

**Alternative approach**: Upload separate imputed datasets

- User provides m imputed datasets via file selector
- Module internally stacks and processes

**Implementation**:

- Detect `.imp` variable automatically
- Pool estimates across imputations (Rubin's rules)
- "Table 1" with MI pooling:
  - Means/proportions pooled across imputations
  - Variance incorporating within and between-imputation variance
  - Chi-square tests pooled via D1/D2 statistics
- Cross-tabs with MI:
  - Pooled chi-square p-values
  - Pooled odds ratios/risk ratios
- R packages: `mice`, `mitools`, `miceadds`

**Outputs**:

- Standard Table 1 layout with pooled estimates
- Footnote: "Estimates pooled across 5 imputations using Rubin's rules"
- Fraction of missing information (FMI) column (optional)

---

#### **[M] Survey/Weighted Data**

*Complex survey design support*

**Jamovi Data Structure**:

```yaml
Required Variables:
  - weight: Continuous (sampling weights)

Optional Variables:
  - stratum: Nominal factor (stratification variable)
  - cluster: Nominal factor (primary sampling unit)
  - fpc: Continuous (finite population correction)

Expected Data Format (one row per sampled patient):
| patient_id | weight | stratum | cluster | age | outcome |
|------------|--------|---------|---------|-----|---------|
| 001        | 1.5    | urban   | PSU_01  | 45  | disease |
| 002        | 2.3    | rural   | PSU_02  | 52  | healthy |
```

**Implementation**:

- Design-based estimation
  - Weighted means, proportions with design-adjusted SEs
  - Rao-Scott chi-square tests for contingency tables
  - Taylor linearization for variance
- Survey-specific "Table 1"
  - Weighted estimates
  - Design effects (DEFF)
  - Effective sample sizes
- Subpopulation analysis (domain estimation)
- R packages: `survey`, `srvyr`, `srvTable`

**UI elements**:

- Survey design specification section:
  - Weight variable selector
  - Stratification variable
  - Cluster variable
  - FPC (checkbox + variable)
- Output options:
  - Checkbox: "Show design effects"
  - Checkbox: "Show effective sample sizes"

---

### **Phase 3: Enhanced Outputs (Sprint 5)**

#### **[H] One-Click Export Pipelines**

*Journal-ready table export*

**Jamovi Data Structure**: No changes (export formatting only)

**Implementation**:

- Export formats:
  - DOCX: Editable Word tables via `officer` + `flextable`
  - RTF: Universal rich text format
  - LaTeX: For manuscript integration
  - HTML: Web-friendly tables
  - Excel: XLSX with formatting
- Journal presets:
  - **NEJM**: Minimal borders, specific font sizes
  - **Lancet**: Horizontal rules, footnote style
  - **JAMA**: AMA style guidelines
  - **BMJ**: House style compliance
  - **Nature**: High-density compact tables
- Embedded footnotes:
  - Test types used (e.g., "Chi-square test for categorical, t-test for continuous")
  - Effect size definitions
  - Missing data handling
  - Abbreviations
- Automatic table numbering and captions
  - "Table 1. Baseline Characteristics by Treatment Arm"
- R packages: `flextable`, `officer`, `gt`, `gtsummary`, `huxtable`

**UI elements**:

- "Export" button with format dropdown
- "Journal style" dropdown (affects formatting)
- "Caption" text input
- "Footnotes" text area (multi-line)

**Example workflow**:

1. User creates Table 1 with crosstable/summary functions
2. Clicks "Export" → "DOCX (NEJM style)"
3. Downloads ready-to-paste table for manuscript

---

#### **[M] Biomarker Panel Dashboard**

*Consolidated IHC/biomarker summary*

**Jamovi Data Structure**:

```yaml
Required Variables:
  - biomarker_vars: Multiple continuous or binary variables (e.g., Ki67, ER, PR, HER2)

Optional Variables:
  - outcome: Binary (for ROC analysis)
  - cutpoint: Continuous (pre-defined cutpoints for positivity)
  - strata: Nominal factor (for stratified analysis)

Expected Data Format (one row per patient):
| patient_id | Ki67 | ER_percent | PR_percent | HER2_status | outcome |
|------------|------|------------|------------|-------------|---------|
| 001        | 25   | 80         | 70         | positive    | recurrence |
| 002        | 10   | 90         | 85         | negative    | no_recurrence |
```

**Implementation**:

- Summary panel:
  - Positivity rates (using cutpoints: ER>=1%, PR>=1%, HER2+ per ASCO/CAP)
  - Distribution plots (histogram + density) per biomarker
  - Missing data heatmap
- Co-expression analysis:
  - Co-occurrence heatmap (e.g., ER+/PR+ overlap)
  - UpSet plot for multi-marker combinations
- ROC-aware summaries:
  - Per-biomarker ROC curve if outcome provided
  - Optimal cutpoint detection (Youden index)
- Stratified prevalence:
  - Biomarker positivity by subgroup (e.g., by tumor stage)
- R packages: `ggplot2`, `ComplexHeatmap`, `UpSetR`, `pROC`

**Outputs**:

- Multi-panel dashboard
- Biomarker correlation matrix
- Co-occurrence table
- ROC curves (if outcome provided)

---

### **Phase 4: Visualization Enhancements (Sprint 6)**

#### **[M] Advanced Categorical Plots**

*Publication-quality contingency table visualizations*

**Jamovi Data Structure**:

```yaml
# Marimekko/Mosaic plots
Required Variables:
  - row_var: Nominal factor
  - col_var: Nominal factor

# Risk-difference plots
Required Variables:
  - exposure: Binary factor
  - outcome: Binary factor
  - strata: Nominal factor (for stratified RD)
```

**Implementation**:

- **Marimekko/Mosaic plots**:
  - Tile size proportional to cell count
  - Residual shading (blue=more than expected, red=fewer)
  - Significance highlighting
  - R packages: `ggmosaic`, `vcd`
- **Stacked 100% bars with CI ribbons**:
  - Proportions with bootstrap CIs
  - Grouped or stacked layout
- **Risk-difference dot plots**:
  - Forest plot style
  - RD with 95% CI per stratum
  - Meta-analytic pooling across strata
- **Enhanced alluvial diagrams**:
  - Multi-stage patient flow
  - Highlighting specific pathways
  - R packages: `ggalluvial`, `networkD3`

---

### **Phase 5: Workflow Integration (Sprint 7)**

#### **[L] Inter-Module Handoffs**

*Seamless data transfer between modules*

**Implementation**:

- "Send to jSurvival" button:
  - Transfers selected variables to jSurvival for KM analysis
  - Pre-fills time/event variables if detected
- "Send to jjstatsplot" button:
  - Opens jjstatsplot with variables pre-selected
- "Send to meddecide" button:
  - For diagnostic test variables → DTA analysis
- Internal data passing via jamovi session
- No file export/import needed

**UI elements**:

- "Actions" menu in each analysis
- Dropdown: "Send variables to..."

---

#### **[L] Audit Trail & Reproducibility**

*Analysis provenance tracking*

**Implementation**:

- Auto-attach R code to exports:
  - Each exported table/figure includes R code to reproduce
  - Embedded in DOCX as comment or separate file
- Session info embedding:
  - Package versions, jamovi version, OS, date/time
  - Appended to exports as footnote or metadata
- Analysis provenance:
  - Track variable transformations
  - Record filtering/exclusions
  - Log all parameter choices
- R packages: `sessioninfo`, `codebook`

**Outputs**:

- "Reproducibility Report" section in exports
- Copy-pasteable R code
- sessionInfo() output

---

#### **[L] Performance Optimization**

*Handle large datasets (100k+ rows)*

**Implementation**:

- Chunked summaries:
  - Process data in batches for memory efficiency
  - Use `data.table` for fast aggregation
- Lazy evaluation:
  - Only compute statistics when user requests output
  - Cache intermediate results
- Progress indicators:
  - Progress bar for operations >5 seconds
  - "Cancel" button for long operations
- Efficient algorithms:
  - Use compiled C++ code where possible (via Rcpp)
  - Parallel processing for bootstrap/permutation tests
- R packages: `data.table`, `dtplyr`, `progressr`, `future`

**UI elements**:

- Progress bar during computation
- Estimated time remaining
- "Cancel analysis" button

---

## 🔬 **5. OncoPath Module Enhancements**

### **Phase 1: Response Evaluation (Sprints 1-2)**

---

---

---

---

### **Phase 2: Timeline Integration (Sprint 3)**

---

---

#### **[M] Cohort Summary Statistics**

*Descriptive metrics from response data*

**Jamovi Data Structure**:

```yaml
# Same as swimmer/waterfall data
# Summaries computed automatically
```

**Implementation**:

- Median time on treatment (with IQR, range)
- Treatment discontinuation reasons (proportion table)
- Dose reduction statistics:
  - Percentage with any dose reduction
  - Number of dose reductions per patient
  - Reasons for dose reduction
- Landmark/milestone analyses:
  - % alive at 6, 12, 24 months
  - % progression-free at 6, 12, 24 months
- Duration of response:
  - Among responders (CR + PR), median DOR
- R packages: Standard R summarization

**Outputs**:

- Summary statistics table
- Milestone survival table
- DOR forest plot (by subgroup)

---

### **Phase 3: Biomarker Heterogeneity (Sprint 4)**

#### **[M] Spatial Heterogeneity Metrics**

*Intratumoral IHC variation*

**Jamovi Data Structure**:

```yaml
# Long format: multiple regions per patient
Required Variables:
  - patient_id: Identifier
  - region_id: Identifier (e.g., core1, core2, periphery)
  - biomarker_score: Continuous (e.g., H-score, % positivity)

Optional Variables:
  - x_coord: Continuous (spatial x coordinate)
  - y_coord: Continuous (spatial y coordinate)
  - region_type: Nominal factor (core, periphery, invasive front)

Expected Data Format (one row per region per patient):
| patient_id | region_id | x_coord | y_coord | Ki67_score | ER_score |
|------------|-----------|---------|---------|------------|----------|
| 001        | core_1    | 10      | 20      | 25         | 80       |
| 001        | core_2    | 45      | 30      | 30         | 85       |
| 001        | periphery | 80      | 50      | 15         | 90       |
```

**Implementation**:

- Spatial autocorrelation:
  - **Moran's I**: Global spatial autocorrelation (positive/negative/random)
  - **Geary's C**: Local spatial autocorrelation
  - Requires x/y coordinates
- Intratumoral heterogeneity indices:
  - Coefficient of variation (CV) across regions
  - Range (max - min)
  - Shannon entropy
- H-score variance analysis:
  - Between-patient vs within-patient variance
  - ICC for region-level scores
- Visualization:
  - Spatial heatmap (if coordinates available)
  - Region-level boxplots per patient
- R packages: `spdep`, `spatstat`, custom functions

**Outputs**:

- Heterogeneity metrics table (per patient)
- Moran's I statistic with p-value
- Spatial heatmap
- Variance components table

---

#### **[M] IHC QC Panels**

*Quality control for IHC scoring*

**Jamovi Data Structure**:

```yaml
# Inter-rater reliability
Required Variables:
  - specimen_id: Identifier
  - rater1_score: Continuous (scorer 1)
  - rater2_score: Continuous (scorer 2)

# Batch effects
Required Variables:
  - specimen_id: Identifier
  - batch: Nominal factor (staining batch or date)
  - biomarker_score: Continuous

# Control tissue performance
Required Variables:
  - run_date: Date or nominal factor
  - control_type: Nominal factor (positive, negative)
  - expected_result: Nominal factor (positive, negative)
  - observed_result: Nominal factor (positive, negative)
  - intensity_score: Continuous (optional)

Expected Data Format (inter-rater):
| specimen_id | rater1_Ki67 | rater2_Ki67 | rater1_ER | rater2_ER |
|-------------|-------------|-------------|-----------|-----------|
| S001        | 25          | 28          | 80        | 85        |
| S002        | 10          | 12          | 90        | 88        |
```

**Implementation**:

- **Bland-Altman plots**:
  - Difference vs mean plots for scorer agreement
  - Limits of agreement (±1.96 SD)
  - Bias detection (systematic over/underscoring)
- **Intraclass correlation coefficient (ICC)**:
  - ICC(2,1) for absolute agreement
  - ICC(3,1) for consistency
  - 95% confidence intervals
- **Batch effect visualization**:
  - Boxplot of scores by batch
  - Linear regression: score ~ batch
  - Levene's test for variance homogeneity
- **Control tissue QC**:
  - Run chart of control performance over time
  - Failure rate (expected vs observed mismatch)
  - Alert when control fails
- R packages: `psych::ICC()`, `BlandAltmanLeh`, `ggplot2`

**Outputs**:

- Bland-Altman plot
- ICC table
- Batch effect plot with p-value
- Control performance timeline

---

### **Phase 4: Meta-Analysis Enhancements (Sprint 5)**

#### **[M] DTA Meta-Analysis Diagnostics**

*Advanced diagnostic test accuracy meta-analysis*

**Jamovi Data Structure**:

```yaml
Required Variables:
  - study_id: Nominal factor (study identifier)
  - true_positive: Numeric (TP count)
  - false_positive: Numeric (FP count)
  - true_negative: Numeric (TN count)
  - false_negative: Numeric (FN count)

Optional Variables:
  - bias_domain: Nominal factor (QUADAS-2 domains)
  - bias_level: Nominal factor (low, high, unclear)
  - subgroup: Nominal factor (for meta-regression)

Expected Data Format (one row per study):
| study_id | TP | FP | TN | FN | bias_patient_selection | bias_index_test |
|----------|----|----|----|----|------------------------|-----------------|
| Study_A  | 45 | 10 | 90 | 5  | low                    | low             |
| Study_B  | 30 | 15 | 75 | 10 | high                   | unclear         |
```

**Implementation**:

- **Influence diagnostics**:
  - Leave-one-out analysis (rerun meta-analysis excluding each study)
  - Cook's distance for influential studies
  - DFBETAs for each parameter
- **GOSH plots** (Graphical Display of Study Heterogeneity):
  - Scatterplot of all possible meta-analysis subsets
  - Outlier detection via clustering
- **Publication bias**:
  - Deeks' asymmetry test (for DTA)
  - Funnel plot with regression line
  - Egger's test adaptation for DTA
- **Subgroup analysis**:
  - Forest plots by QUADAS-2 risk-of-bias domain
  - Meta-regression on bias domains
  - Sensitivity analysis excluding high-risk studies
- R packages: `meta`, `mada`, `diagmeta`, `dmetatools`

**Outputs**:

- Influence plot (study ID vs Cook's distance)
- GOSH plot
- Deeks' funnel plot with p-value
- Subgroup forest plot by bias domain

---

#### **[L] Systematic Review Tools**

*PRISMA-DTA and QUADAS visualization*

**Jamovi Data Structure**:

```yaml
# PRISMA flow diagram
Required Variables (manual input):
  - stage: Nominal factor (identification, screening, eligibility, included)
  - count: Numeric (number of records at each stage)
  - exclusion_reason: Nominal factor (for excluded studies)

# QUADAS-2
Required Variables:
  - study_id: Nominal factor
  - domain: Nominal factor (patient selection, index test, reference standard, flow/timing)
  - risk_of_bias: Nominal factor (low, high, unclear)
  - applicability_concern: Nominal factor (low, high, unclear)

Expected Data Format (QUADAS-2, one row per study per domain):
| study_id | domain          | risk_of_bias | applicability |
|----------|-----------------|--------------|---------------|
| Study_A  | patient_selection | low        | low           |
| Study_A  | index_test      | low          | high          |
| Study_B  | patient_selection | high       | low           |
```

**Implementation**:

- **PRISMA-DTA flow diagram**:
  - Automated diagram generation
  - Box counts from user input
  - Export as editable diagram
- **QUADAS-2/QUADAS-C visualization**:
  - Risk-of-bias summary plot (traffic light plot)
  - Domain-level bar charts (% low/high/unclear)
  - Study-level table
- R packages: `PRISMAstatement`, `robvis`, custom ggplot

**Outputs**:

- PRISMA flowchart (PNG, PDF)
- QUADAS-2 traffic light plot
- Bias summary table

---

### **Phase 5: Genomic Visualization (Sprint 6)**

#### **[M] Clinical Heatmap Analysis**

*ComplexHeatmap-style jamovi module*

**Jamovi Data Structure**:

```yaml
# Wide format: patients × biomarkers/genes
Required Variables:
  - patient_id: Identifier (row names)
  - biomarker_vars: Multiple continuous or categorical variables (heatmap body)

Optional Variables:
  - annotation_vars: Categorical variables for side annotations (age group, stage, etc.)
  - outcome: Binary or categorical (for color annotation)

Expected Data Format (wide format):
| patient_id | Gene_A | Gene_B | Gene_C | Age_Group | Stage | Outcome |
|------------|--------|--------|--------|-----------|-------|---------|
| P001       | 2.5    | 1.2    | 0.8    | <50       | III   | CR      |
| P002       | 1.8    | 3.4    | 1.5    | >=50      | IV    | PD      |
| P003       | 0.5    | 0.9    | 2.1    | <50       | II    | PR      |
```

**Implementation**:

- Heatmap body:
  - Continuous data: Color gradient (red-white-blue, viridis, etc.)
  - Categorical data: Discrete colors
- Row/column clustering:
  - Hierarchical clustering (complete, average, ward.D2 linkage)
  - Distance metrics: Euclidean, correlation, Manhattan
  - Dendrogram display
- Side annotations:
  - Top/bottom/left/right annotations
  - Clinical variables (age, stage, treatment)
  - Outcome status
  - Color-coded legends
- Export:
  - High-resolution PNG, PDF, SVG
  - Journal-ready dimensions
- R packages: Build on existing vignette, use `ComplexHeatmap`, `pheatmap`, or `heatmaply`
- Files: Create `/R/clinicalheatmap.b.R` (if not exists), update jamovi YAML

**Outputs**:

- Publication-ready heatmap
- Clustering dendrogram
- Legend for annotations

---

#### **[L] Oncoplot/Mutational Landscape**

*Genomic alteration visualization*

**Jamovi Data Structure**:

```yaml
# Long format: one row per alteration per patient
Required Variables:
  - patient_id: Identifier
  - gene: Nominal factor (gene name)
  - alteration_type: Nominal factor (mutation, amplification, deletion, fusion)

Optional Variables:
  - variant_classification: Nominal factor (missense, nonsense, frameshift, etc.)
  - vaf: Continuous (variant allele frequency, 0-1)
  - tmb: Continuous (tumor mutational burden, per patient)

Expected Data Format (long format):
| patient_id | gene  | alteration_type | variant_class | vaf  | tmb |
|------------|-------|-----------------|---------------|------|-----|
| P001       | TP53  | mutation        | missense      | 0.45 | 12  |
| P001       | KRAS  | mutation        | missense      | 0.38 | 12  |
| P002       | EGFR  | amplification   | NA            | NA   | 5   |
| P002       | BRCA1 | deletion        | NA            | NA   | 5   |
```

**Implementation**:

- Oncoplot layout:
  - Rows = genes, Columns = patients
  - Alteration types color-coded
  - Gene alteration frequency (% of patients)
  - Patient alteration count (number of genes altered)
- Co-occurrence/mutual exclusivity:
  - Fisher's exact test for gene pairs
  - Significant pairs highlighted
- Top bar annotations:
  - TMB per patient
  - Clinical variables (stage, outcome)
- Copy-number tracks:
  - Amplification/deletion frequency
- R packages: `maftools`, `GenVisR`, custom ggplot
- Files: Create `/R/oncoplot.b.R`, jamovi YAML files

**Outputs**:

- Oncoplot (genes × patients)
- Co-occurrence heatmap
- Gene alteration frequency bar chart
- TMB distribution plot

---

### **Phase 6: Data & Reporting (Sprint 7)**

#### **[L] Clinical Trial Data Standards**

*CDISC/SDTM compliance*

**Jamovi Data Structure**:

```yaml
# Import SDTM-formatted data
# Automatic mapping of SDTM domains to jamovi analyses

Required Variables (RS domain - tumor response):
  - USUBJID: Subject ID
  - RSSTRESC: Response (CR, PR, SD, PD)
  - RSDTC: Assessment date
  - RSTESTCD: Test code (OVRLRESP, BESRSPI, etc.)

Required Variables (TR domain - tumor results):
  - USUBJID: Subject ID
  - TRLINKID: Lesion link ID
  - TRSTRESC: Result (diameter in mm)
  - TRDTC: Assessment date
```

**Implementation**:

- SDTM domain mappers:
  - RS (Response) → waterfall plot data
  - TR (Tumor Results) → lesion trajectory data
  - TU (Tumor Identification) → lesion inventory
- Schema validation:
  - Check for required SDTM variables
  - Validate controlled terminology
  - Flag missing/invalid data
- Automatic transformation:
  - SDTM → jamovi internal format
  - Date parsing (ISO 8601)
- Missingness heatmaps:
  - Visualize missing data patterns in SDTM domains
- R packages: `Tplyr`, `admiral`, `xportr`

**Outputs**:

- SDTM compliance report
- Missingness heatmap
- Transformed data for jamovi analyses

---

#### **[L] One-Click Reporting**

*Bundled figure + table exports*

**Implementation**:

- Export bundles:
  - Swimmer plot + summary table → DOCX
  - Waterfall plot + response table → DOCX
  - DTA meta-analysis → full report with forest plot, SROC, funnel plot
- Journal-specific formatting:
  - Figure dimensions (single column, double column)
  - Font sizes, colors (grayscale for print)
- Automated captions:
  - Figure legends with method descriptions
  - Table footnotes with statistical tests
- R packages: `officer`, `flextable`, `rvg`

**UI elements**:

- "Export Report" button
- Dropdown: Select journal template
- Checkbox: Include methods section

---

## 🛠️ **6. Cross-Module Infrastructure**

### **Shared Enhancements (Ongoing)**

#### **[H] Consistent Error Handling**

*Standardized validation and user feedback*

**Implementation**:

- Validation messages:
  - Clear, actionable error messages
  - Example: "Variable 'age' contains non-numeric values. Please recode or exclude."
- Input data validators:
  - Check variable types before analysis
  - Detect and warn about missing data patterns
  - Flag outliers (optional)
- User-friendly error reporting:
  - HTML-formatted messages (not raw R errors)
  - Suggestions for fixing issues
- R packages: `assertthat`, `validate`, custom validators

**Example validation**:

```r
if (any(is.na(time_var))) {
  stop("Time variable contains missing values. Please exclude or impute before analysis.")
}
```

---

#### **[M] Performance Optimization**

*Responsive analyses for large datasets*

**Implementation**:

- Checkpoint system:
  - Use `private$.checkpoint()` before expensive operations
  - Allow users to cancel long-running analyses
- Progress indicators:
  - Progress bars for bootstrap, permutation tests, simulation
  - Estimated time remaining
- Cancellation support:
  - "Cancel" button during execution
  - Graceful cleanup after cancellation
- R packages: `progressr`, `future`, `furrr` (for parallelization)

**UI elements**:

- Progress bar widget (built-in to jamovi)
- Status messages ("Processing 1000 bootstrap iterations...")

---

#### **[M] Documentation Harmonization**

*Consistent vignette structure across modules*

**Implementation**:

- Vignette template:
  - Introduction
  - Data structure requirements
  - Step-by-step tutorial with screenshots
  - Interpretation guide
  - References
- Cross-module examples:
  - Workflow: Descriptives → Survival → Decision Analysis
  - Example: Create Table 1 → KM curves → Cost-effectiveness
- Video tutorials:
  - Screen recordings for complex analyses
  - Hosted on YouTube or module website
- R packages: `knitr`, `rmarkdown`, `pkgdown`

**Deliverables**:

- Standardized vignette format
- Cross-module workflow vignettes
- Video tutorial series

---

#### **[L] Internationalization**

*Multi-language support*

**Implementation**:

- Translation framework:
  - Existing i18n files: `inst/i18n/en.json`, `inst/i18n/tr.json`
  - Expand to additional languages (Spanish, Chinese, French, German)
- UI text translation:
  - All labels, titles, descriptions in translation files
  - Dynamic loading based on user locale
- Output translation:
  - Table headers, footnotes, interpretation text
- R packages: jamovi i18n system

**Files to update**:

- Add `inst/i18n/es.json`, `inst/i18n/zh.json`, etc.
- Ensure all new features use translation keys

---

## 📅 **Implementation Timeline**

### **Year 1: Foundation & High-Impact Features**

#### **Q1 (Months 1-3)**

- **meddecide**: Decision Curve Analysis, Markov model enhancements
- **jSurvival**: Fine-Gray regression (CRR) with CIF plots
- **JJStatsPlot**: Critical bug fixes (compressed plots, missing bars)
- **Infrastructure**: Consistent error handling framework

#### **Q2 (Months 4-6)**

- **meddecide**: Clinical prediction model builder with calibration
- **jSurvival**: Time-dependent calibration & validation dashboards
- **ClinicoPathDescriptives**: Comprehensive effect sizes
- **ClinicoPathDescriptives**: Multiple comparison control (FDR, Bonferroni)

#### **Q3 (Months 7-9)**

- **OncoPath**: iRECIST support, multi-lesion RECIST aggregation
- **OncoPath**: Survival integration (one-click KM from swimmer plots)
- **ClinicoPathDescriptives**: One-click export pipelines (DOCX, LaTeX)
- **JJStatsPlot**: Enhanced customization (colors, themes, symbols)

#### **Q4 (Months 10-12)**

- **meddecide**: Cost-effectiveness analysis basics (ICER, CEAC)
- **jSurvival**: Parametric survival models (AFT, Royston-Parmar)
- **ClinicoPathDescriptives**: Biomarker panel dashboard
- **Infrastructure**: Performance optimization (progress bars, checkpoints)

---

### **Year 2: Depth & Integration**

#### **Q1 (Months 13-15)**

- **jSurvival**: Recurrent event models (AG, PWP), frailty models
- **ClinicoPathDescriptives**: Multiple imputation support
- **ClinicoPathDescriptives**: Survey/weighted data analysis
- **Documentation**: Cross-module workflow vignettes

#### **Q2 (Months 16-18)**

- **OncoPath**: DTA meta-analysis diagnostics (GOSH plots, influence)
- **OncoPath**: QUADAS-2 visualization, PRISMA-DTA diagrams
- **JJStatsPlot**: Model coefficient plots, meta-analysis forest plots
- **JJStatsPlot**: Plot combining & layout (patchwork)

#### **Q3 (Months 19-21)**

- **jSurvival**: Multi-state models, cure models
- **OncoPath**: Clinical heatmap analysis (ComplexHeatmap-style)
- **OncoPath**: Spatial heterogeneity metrics (Moran's I, CV)
- **meddecide**: Time-to-event decision analysis (survival DCA)

#### **Q4 (Months 22-24)**

- **OncoPath**: Oncoplot/mutational landscape
- **ClinicoPathDescriptives**: Advanced categorical plots (Marimekko, risk-difference)
- **Cross-module**: Inter-module handoffs (send to jSurvival, etc.)
- **Cross-module**: Audit trail & reproducibility (R code export, session info)
- **Infrastructure**: Internationalization expansion (ES, ZH, FR, DE)

---

## 🎯 **Success Metrics**

### **User Adoption**

- Downloads from jamovi library: Target 10k+ downloads/year by Year 2
- Forum activity: Active user questions and discussions
- Citations: Peer-reviewed publications using ClinicoPath modules

### **Feature Coverage**

- % of requested features implemented: >80% of high-priority items by Year 2
- Module completeness: All modules reach parity with standalone R packages

### **Code Quality**

- Test coverage: >80% for core functions
- No critical bugs: Zero P1 bugs in released versions
- Passing CI/CD: All checks pass on main branch

### **Documentation**

- All new features with vignettes: 100% coverage
- Example datasets: At least 2 per module
- Video tutorials: 1 per major feature

### **Performance**

- Analysis speed: <2s for typical datasets (n=500)
- Progress bars: Displayed for all operations >5s
- Responsiveness: No UI freezing on datasets up to 100k rows

### **Interoperability**

- Seamless data flow: One-click variable transfer between modules
- CDISC compliance: Full support for SDTM oncology domains

---

## 📝 **Development Guidelines**

### **Jamovi Data Structure Principles**

1. **Rectangular data only**: All analyses work with single data frames (rows = cases, columns = variables)
2. **Variable types matter**:
   - Continuous: Numeric measurements (age, biomarker levels)
   - Nominal: Unordered categories (treatment arm, tumor type)
   - Ordinal: Ordered categories (stage I/II/III/IV, grade)
3. **No nested data**: For longitudinal/clustered data, use long format (one row per observation)
4. **Missing data**: Use NA, not special codes (99, -999)
5. **Date handling**: Dates should be numeric (days from baseline) or properly parsed Date objects

### **Implementation Checklist for New Features**

For each new feature:

- [ ] **Data structure**: Document required variables and expected format
- [ ] **`.a.yaml`**: Define options, specify variable types (Data, Variable, Variables)
- [ ] **`.u.yaml`**: Create user interface (dropdowns, checkboxes, sliders)
- [ ] **`.r.yaml`**: Define output structure (tables, images, HTML)
- [ ] **`.b.R`**: Implement analysis logic in `.run()` and `.init()`
- [ ] **Validation**: Check variable types, detect missing data, validate inputs
- [ ] **Error handling**: Clear, actionable error messages
- [ ] **Example data**: Create sample dataset in `data/` directory
- [ ] **Vignette**: Write tutorial with step-by-step instructions
- [ ] **Tests**: Unit tests for core functions (if applicable)
- [ ] **i18n**: Add translation keys to `inst/i18n/en.json`

### **Priority Decision Framework**

When prioritizing features, consider:

1. **Clinical impact**: Does this address a real-world clinical research need?
2. **User demand**: Have users requested this in forums/issues?
3. **Feasibility**: Can this be implemented within jamovi's tabular structure?
4. **Dependencies**: Does this require other features to be built first?
5. **Competitive advantage**: Do other jamovi modules lack this feature?

### **Quality Standards**

- **No errors with `jmvtools::check()`**: All modules must pass jamovi validation
- **No errors with `jmvtools::prepare()`**: Module must compile without errors
- **Documentation**: README.Rmd updated, NEWS.md entries for each version
- **Reproducibility**: All analyses reproducible with provided example data
- **Performance**: Use `private$.checkpoint()` before operations >5s

---

## 🔗 **References & Resources**

### **Jamovi Development**

- Official documentation: `./vignettes/dev.jamovi.org-master`
- R6 class system: <https://r6.r-lib.org/>
- jmvcore documentation: <https://github.com/jamovi/jmvcore>

### **Statistical Methods**

- **Decision Curve Analysis**: Vickers & Elkin (2006) Med Decis Making
- **Fine-Gray Regression**: Fine & Gray (1999) JASA
- **iRECIST**: Seymour et al. (2017) Lancet Oncol
- **TRIPOD**: Collins et al. (2015) BMJ
- **QUADAS-2**: Whiting et al. (2011) Ann Intern Med

### **R Packages**

- Decision analysis: `dcurves`, `heemod`, `dampack`
- Survival: `survival`, `cmprsk`, `riskRegression`, `flexsurv`
- Meta-analysis: `meta`, `mada`, `diagmeta`
- Plotting: `ggplot2`, `ggstatsplot`, `ComplexHeatmap`
- Export: `officer`, `flextable`, `gt`, `gtsummary`

---

## 🎯 **CRITICAL IMPROVEMENT AREAS (2026 Q1-Q2)**

### **Priority 1: Technical Debt & Code Quality**

#### **[H] ⚠️ Notice Serialization Migration (URGENT)**

**Status:** 34 of 364 files still using deprecated `insert(999, Notice)` pattern
**Impact:** Serialization errors, potential data loss, unreliable notice display
**Effort:** 2-3 weeks

**Files requiring conversion (see CLAUDE.md for pattern):**

```bash
# Identified files with insert(999, issues:
- clinicalheatmap.b.R
- flexparametric.b.R
- greyzoneroc.b.R
- jjcorrmat.b.R
- jjpiestats.b.R
- jjwithinstats.b.R
- oddsratio.b.R
- ordinalroc.b.R
- precisionrecall.b.R
- psychopdaROC.b.R
- [24 additional files - run grep to identify]
```

**Action items:**

- [ ] Complete conversion using waterfall.b.R as reference template
- [ ] Add `.noticeList`, `.addNotice()`, `.renderNotices()` helper methods
- [ ] Convert Notice objects to HTML output items in .r.yaml
- [ ] Test each converted function with jmvtools::prepare()
- [ ] Update CLAUDE.md status tracking

**Reference:** `docs/NOTICE_TO_HTML_CONVERSION_GUIDE.md`, `R/waterfall.b.R` (complete example)

---

#### **[H] ~~Resolve TODO/FIXME Technical Debt~~** ✅ RESOLVED

**Status:** ✅ Verified 2026-01-04 - No TODO/FIXME/HACK comments found in R/ files
**Audit Result:** All files clean, no unresolved technical debt markers

~~**Files identified:**~~
*All previously listed files have been cleaned or the markers were false positives.*

---

#### **[M] Automated Testing Infrastructure**

**Status:** Test guides exist but limited automated unit tests
**Coverage:** Unknown (estimate <20% based on testthat setup)
**Effort:** 4-6 weeks ongoing

**Current state:**

- ❌ Limited automated testthat suite
- ❌ No CI/CD test automation
- ❌ No coverage reporting

**Recommendations:**

```yaml
Phase 1 (Weeks 1-2): Core function testing
  - Add testthat tests for top 20 most-used functions
  - Focus on:
    - Input validation (variable types, missing data)
    - Edge cases (empty data, single observation, all NA)
    - Output structure (table dimensions, column names)
  - Target: 40% coverage of core modules

Phase 2 (Weeks 3-4): Statistical accuracy validation
  - Compare outputs to validated R packages (survival, pROC, meta)
  - Test against published datasets with known results
  - Validate effect sizes, CIs, p-values
  - Target: 100% accuracy for statistical calculations

Phase 3 (Weeks 5-6): CI/CD integration
  - Set up GitHub Actions workflow
  - Run tests on every PR and merge to main
  - Generate coverage reports (codecov.io)
  - Block merges if tests fail or coverage drops
```

**Example test structure:**

```r
# tests/testthat/test-enhancedROC.R
test_that("enhancedROC handles binary outcome correctly", {
  data <- data.frame(
    outcome = factor(c(rep("disease", 50), rep("healthy", 50))),
    predictor = c(rnorm(50, mean = 1), rnorm(50, mean = 0))
  )

  result <- enhancedROC(data, outcome = outcome, predictors = predictor)

  expect_true(result$auc > 0.5)  # Should discriminate
  expect_equal(nrow(result$rocTable), 1)
  expect_named(result$rocTable, c("predictor", "auc", "ci_lower", "ci_upper"))
})
```

**Priority test coverage:**

1. enhancedROC - comprehensive ROC analysis
2. survival - Kaplan-Meier and Cox regression
3. decisioncurve - decision curve analysis
4. diagnosticmeta - meta-analysis
5. conttables - contingency tables with effect sizes

---

### **Priority 2: Documentation & User Experience**

#### **[H] ⚠️ Severe Documentation Gap**

**Status:** Only 6 vignettes for 364 analysis functions (1.6% coverage!)
**Impact:** Users cannot learn/use 98%+ of module features
**Effort:** 8-12 weeks (phased approach required)

**Current vignette inventory:**

```bash
# Existing (6 total):
- General vignettes (domain-based distribution working well)
- Module-specific guides scattered across vignettes/
```

**Phased documentation plan:**

**Phase 1 - High-Impact Quick Wins (Weeks 1-2):**
Create comprehensive guides for top 10 most-used functions:

```
Priority vignettes needed:
1. enhancedROC-comprehensive.qmd - Diagnostic ROC analysis
2. survival-comprehensive.qmd - Kaplan-Meier & Cox regression
3. decisioncurve-comprehensive.qmd - Clinical decision analysis
4. crosstable-comprehensive.qmd - Table One generation
5. conttables-comprehensive.qmd - Contingency tables
6. diagnosticmeta-comprehensive.qmd - Meta-analysis
7. waterfall-comprehensive.qmd - Treatment response plots
8. swimmer-comprehensive.qmd - Patient timelines
9. oddsratio-comprehensive.qmd - Logistic regression
10. agreement-comprehensive.qmd - Inter-rater reliability
```

**Phase 2 - Modular Function Groups (Weeks 3-6):**

```
Survival module cluster (jsurvival-XX-*.qmd):
- jsurvival-01-kaplan-meier.qmd
- jsurvival-02-cox-regression.qmd
- jsurvival-03-competing-risks.qmd
- jsurvival-04-time-dependent-covariates.qmd

ROC/Diagnostic cluster (meddecide-XX-*.qmd):
- meddecide-01-basic-roc.qmd
- meddecide-02-comparative-roc.qmd
- meddecide-03-calibration.qmd
- meddecide-04-decision-curves.qmd

[Repeat for each of 5 main modules]
```

**Phase 3 - Workflow Tutorials (Weeks 7-8):**

```
End-to-end clinical research workflows:
- workflow-01-biomarker-validation.qmd
  (Descriptives → ROC → Decision curve → Publication export)

- workflow-02-survival-analysis.qmd
  (KM curves → Cox regression → Validation → Reporting)

- workflow-03-diagnostic-meta-analysis.qmd
  (Data preparation → Meta-analysis → Publication bias → GRADE)
```

**Vignette template structure:**

```markdown
---
title: "Function Name - Comprehensive Guide"
author: "ClinicoPath Team"
date: "`r Sys.Date()`"
output: rmarkdown::html_vignette
vignette: >
  %\VignetteIndexEntry{Function Name - Comprehensive Guide}
  %\VignetteEngine{knitr::rmarkdown}
  %\VignetteEncoding{UTF-8}
---

## Clinical Use Case
[Why would a pathologist/clinician use this?]

## Data Requirements
[Required variables, format, sample size considerations]

## Step-by-Step Tutorial
[Numbered steps with screenshots]

## Interpreting Results
[How to read each output table/plot]

## Clinical Examples
[2-3 real-world scenarios with interpretation]

## Statistical Details
[Methods, assumptions, limitations]

## References
[Key papers, guidelines]
```

**Automation opportunities:**

- Generate skeleton vignettes from .a.yaml analysis definitions
- Auto-extract option descriptions from YAML to reduce manual writing
- Use AI to draft initial content, human review for accuracy

---

#### **[M] Clinical Presets System Expansion**

**Status:** Only enhancedROC has clinicalPresets feature (massive success!)
**Opportunity:** Expand to 15-20 additional high-value analyses
**Impact:** Reduces cognitive load, prevents misconfiguration, speeds workflow
**Effort:** 3-4 weeks

**Current implementation (enhancedROC):**

```yaml
# jamovi/enhancedROC.a.yaml
- name: clinicalPresets
  type: List
  options:
    - title: 'Custom Configuration'
      name: custom
    - title: 'Biomarker Screening (High Sensitivity)'
      name: biomarker_screening
    - title: 'Diagnostic Test Validation (Balanced)'
      name: diagnostic_validation
    - title: 'Confirmatory Testing (High Specificity)'
      name: confirmatory_testing
    - title: 'Research Analysis (Comprehensive)'
      name: research_comprehensive
```

**Target modules for preset expansion:**

1. **survival.b.R** - Survival analysis presets:

   ```
   - Early-stage cancer (5-year follow-up focus)
   - Advanced cancer (short-term outcomes)
   - Screening cohort (long follow-up, few events)
   - Clinical trial (strict proportional hazards checks)
   ```

2. **diagnosticmeta.b.R** - Meta-analysis presets:

   ```
   - QUADAS-C compliant (cancer screening)
   - High heterogeneity expected (subgroup focus)
   - Publication bias concern (extensive diagnostics)
   - Network meta-analysis ready
   ```

3. **decisioncurve.b.R** - Decision curve presets:

   ```
   - Screening decision (low threshold range 0.01-0.10)
   - Diagnostic decision (mid threshold 0.10-0.50)
   - Treatment decision (high threshold 0.30-0.80)
   ```

4. **conttables.b.R** - Table One presets:

   ```
   - Randomized trial (balance checking, SMD)
   - Observational study (full covariate adjustment)
   - Case-control study (matched pairs emphasis)
   - Diagnostic accuracy (sensitivity/specificity focus)
   ```

5. **oddsratio.b.R** - Logistic regression presets:

   ```
   - Prediction model development (calibration priority)
   - Risk factor identification (parsimonious model)
   - External validation (performance metrics only)
   ```

**Implementation pattern (from enhancedROC.b.R):**

```r
.applyClinicalPresets = function() {
  preset <- self$options$clinicalPresets
  if (is.null(preset) || preset == "custom") return()

  private$.presetConfig <- switch(preset,
    biomarker_screening = list(
      sensitivityThreshold = 0.90,
      specificityThreshold = 0.60,
      youdenOptimization = TRUE,
      rocCurve = TRUE,
      # ... preset configuration
    ),
    # ... other presets
  )
}
```

**JavaScript UI automation** (see CLAUDE.md reference):

```javascript
// jamovi/js/enhancedROC.events.js
onUpdate: function(ui) {
  let preset = ui.clinicalPresets.value();

  if (preset === 'biomarker_screening') {
    ui.sensitivityThreshold.setValue(0.90);
    ui.specificityThreshold.setValue(0.60);
    ui.youdenOptimization.setValue(true);
    ui.rocCurve.setValue(true);
  }
  // ... handle other presets
}
```

---

#### **[M] Consistent Variable Name Handling**

**Status:** Mixed implementation - some modules escape, others don't
**Issue:** Variables with spaces/special characters break in plots/tables
**Files affected:** Unknown (requires systematic audit)
**Effort:** 2-3 weeks

**Problem examples:**

```
User variable names with issues:
- "Age at Diagnosis" (space)
- "ER+" (special character)
- "Stage (AJCC 8th)" (parentheses + space)
- "Ki-67 (%)" (hyphen + parentheses)
```

**Current best practice (from oddsratio.b.R):**

```r
# Apply labelled variable logic to preserve original names
.escapeVar = function(x) {
  if (is.character(x)) {
    x <- gsub("[^A-Za-z0-9_]", "_", make.names(x))
  }
  return(x)
}

# Use jmvcore helpers
lhs <- jmvcore::composeTerm(self$options$dep)
rhs <- jmvcore::composeTerms(modelTerms)
```

**Systematic fix required:**

1. Audit all 364 .b.R files for variable name handling
2. Implement `.escapeVar()` consistently across modules
3. Preserve original names in output using `labelled` package
4. Test with pathology datasets (known to have complex variable names)

**See:** `vignettes/jamovi_module_patterns_guide.md` - Data Handling section

---

### **Priority 3: Feature Enhancements**

#### **[H] enhancedROC Feature Extensions**

**Status:** Comprehensive but missing key clinical workflows
**Opportunity:** Build on successful foundation
**Effort:** 2-3 weeks

**Proposed enhancements:**

1. **Multi-marker combination strategies:**

   ```
   Options to add:
   - Simple sum/average of markers
   - Logistic regression combination
   - Machine learning ensemble (random forest, XGBoost)
   - Clinical algorithm (if marker1 > X, then marker2)
   ```

2. **Time-dependent ROC integration:**

   ```
   # Currently commented out in enhancedROC.a.yaml (lines 544-568)
   # IMPLEMENT THIS - high clinical value!

   Use cases:
   - Biomarker measured at baseline, predict 1/3/5-year survival
   - Validate prognostic scores (Oncotype DX, PREDICT, etc.)
   - Time-varying AUC plots
   ```

3. **Automated reporting enhancements:**

   ```
   Current: Plain text summary
   Proposed:
   - STARD-compliant checklist export
   - Copy-ready methods section
   - Copy-ready results paragraph
   - Journal-formatted table (NEJM, Lancet, JAMA styles)
   ```

4. **Clinical decision integration:**

   ```
   Link to decisioncurve module:
   - "Calculate net benefit" button → pre-fills decisioncurve analysis
   - Automatic threshold recommendation based on clinical context
   - Cost-effectiveness integration (if costs provided)
   ```

5. **Expand clinical presets:**

   ```
   Additional presets needed:
   - PD-L1 scoring (ASCO/CAP guidelines)
   - HER2 testing (binary + continuous IHC)
   - ctDNA detection (ultra-high specificity required)
   - Liquid biopsy validation
   ```

---

#### **[M] Cross-Module Workflow Integration**

**Status:** Modules work independently but no seamless handoffs
**Opportunity:** Reduce copy-paste, errors, and user frustration
**Effort:** 4-5 weeks

**Proposed integration points:**

1. **Descriptives → Survival:**

   ```
   crosstable.b.R / summary.b.R:
   - Add "Send to jSurvival" button
   - Pre-populate time/event variables if detected
   - Transfer grouping variables automatically
   ```

2. **ROC → Decision Curves:**

   ```
   enhancedROC.b.R:
   - "Evaluate clinical utility" button
   - Passes predicted probabilities to decisioncurve
   - Links optimal cutoff to threshold probabilities
   ```

3. **Swimmer → Survival:**

   ```
   swimmer.b.R:
   - "Generate KM curve" button
   - Auto-derives PFS/OS from swimmer data
   - Transfers treatment arms as strata
   ```

4. **Table One → Export:**

   ```
   crosstable.b.R:
   - One-click DOCX export (CONSORT-style)
   - Embedded footnotes with statistical methods
   - Automatic STROBE checklist generation
   ```

**Implementation approach:**

```r
# Add to .b.R files:
.exportToModule = function(targetModule) {
  # Prepare data in format expected by target module
  transferData <- list(
    variables = self$options$selectedVars,
    data = private$.data,
    options = list(...)  # Pre-configured options
  )

  # Use jamovi session state to pass data
  self$results$.setExportData(transferData)

  # Trigger target module (requires jamovi API enhancement)
  # OR: Export as temporary .omv file that user opens
}
```

---

#### **[L] Performance Optimization for Large Datasets**

**Status:** No systematic optimization; users report slowness with >10k rows
**Target:** Sub-2 second response for n=10,000; sub-10s for n=100,000
**Effort:** 3-4 weeks

**Optimization strategies:**

1. **Lazy evaluation & caching:**

   ```r
   # Only recompute when options change
   private$.cache <- list()

   .getCachedResult = function(key, computeFn) {
     if (is.null(private$.cache[[key]])) {
       private$.cache[[key]] <- computeFn()
     }
     return(private$.cache[[key]])
   }
   ```

2. **Progress indicators for long operations:**

   ```r
   # For bootstrap, permutation, cross-validation
   .runBootstrap = function(nIter = 1000) {
     for (i in 1:nIter) {
       # Checkpoint every 100 iterations for cancellation
       if (i %% 100 == 0) {
         private$.checkpoint()
       }
       # ... bootstrap iteration
     }
   }
   ```

3. **Data.table for aggregation:**

   ```r
   # Replace dplyr for large datasets
   library(data.table)

   .aggregateLargeData = function(data) {
     dt <- as.data.table(data)
     dt[, .(mean = mean(value), sd = sd(value)), by = group]
   }
   ```

4. **Parallel processing for independence:**

   ```r
   # Use future/furrr for bootstrap
   library(future)
   library(furrr)

   plan(multisession, workers = 4)

   bootstrap_results <- future_map(1:1000, ~{
     # Bootstrap iteration
   }, .options = furrr_options(seed = TRUE))
   ```

---

### **Priority 4: Quality Assurance & Standards**

#### **[H] Statistical Accuracy Validation**

**Status:** No systematic validation against reference implementations
**Risk:** Incorrect results damage reputation, mislead clinical decisions
**Effort:** 3-4 weeks (one-time audit + ongoing testing)

**Validation protocol:**

1. **Benchmark against validated packages:**

   ```r
   # Test survival.b.R against survival package
   test_that("Cox regression matches survival::coxph", {
     library(survival)

     # Use built-in lung dataset
     data(lung)

     # ClinicoPath result
     cp_result <- survival(data = lung, time = time,
                           event = status, covariates = c(age, sex))

     # Reference result
     ref_result <- coxph(Surv(time, status) ~ age + sex, data = lung)

     # Compare coefficients (within floating point tolerance)
     expect_equal(cp_result$coef, coef(ref_result), tolerance = 1e-6)
     expect_equal(cp_result$hr, exp(coef(ref_result)), tolerance = 1e-6)
   })
   ```

2. **Validate against published datasets:**

   ```
   Use canonical datasets with known results:
   - Mayo Clinic lung cancer (survival analysis)
   - Framingham Heart Study (logistic regression)
   - Scottish thyroid cancer (competing risks)
   - Kidney function eGFR (ROC curves)

   Compare ClinicoPath outputs to published papers
   ```

3. **Edge case testing:**

   ```r
   test_that("survivalhandlesedgecases",{
     # Single event
     # All censored
     # Ties in event times
     # Missing covariates
     # Zero variance covariate
     # Perfect separation in logistic regression
   })
   ```

---

#### **[M] UI/UX Consistency Audit**

**Status:** 364 analyses created over time → inconsistent patterns
**Impact:** Confusing for users, increases learning curve
**Effort:** 2 weeks audit + 3-4 weeks fixes

**Inconsistencies to address:**

1. **Option naming conventions:**

   ```
   Current problems:
   - Some use camelCase, others use snake_case
   - Inconsistent abbreviations (CI vs ci vs confInt)
   - Unclear labels ("Advanced options" vs "Statistical options")

   Standard to adopt:
   - All options: camelCase (jamovi convention)
   - All titles: Title Case with Full Words
   - Grouping: "Analysis Options", "Output Options",
              "Statistical Settings", "Plot Settings"
   ```

2. **Checkbox defaults:**

   ```
   Current: Mixed (some analyses default to many outputs, causing slowness)
   Recommended:
   - Core tables: TRUE by default
   - Advanced tables: FALSE by default
   - Plots: FALSE by default (user opts in)
   - Diagnostic plots: FALSE by default
   ```

3. **CollapseBox organization:**

   ```
   Standard structure for all analyses:
   1. Variable Selection (always first, never collapsed)
   2. Analysis Options (collapsed: false for simple analyses)
   3. Output Options (collapsed: false)
   4. Statistical Options (collapsed: true)
   5. Plot Settings (collapsed: true)
   6. Advanced/Experimental (collapsed: true)
   ```

4. **Help text standardization:**

   ```
   Every option should have description in .a.yaml:

   - name: bootstrapSamples
     title: 'Bootstrap Samples'
     type: Integer
     default: 1000
     min: 100
     max: 10000
     description: 'Number of bootstrap resamples for confidence intervals. Higher values increase precision but slow computation. Recommended: 1000 for exploratory, 5000+ for publication.'
   ```

---

### **Priority 5: Community & Adoption**

#### **[M] Example Dataset Repository**

**Status:** Scattered example data, unclear provenance
**Need:** Curated, documented, clinically realistic datasets
**Effort:** 2-3 weeks

**Proposed structure:**

```
data/
├── README.md (dataset catalog)
├── breast_ihc_validation.csv
│   └── Description: 500 patients, ER/PR/HER2/Ki67 IHC scores
│       Use cases: enhancedROC, agreement, ihccluster
├── lung_cancer_survival.csv
│   └── Description: 228 patients from Mayo Clinic lung cancer study
│       Use cases: survival, cox, competingrisks
├── diagnostic_meta_thyroid.csv
│   └── Description: 24 studies of thyroid FNA diagnostic accuracy
│       Use cases: diagnosticmeta, meta-analysis
├── recist_trial_lesions.csv
│   └── Description: Synthetic trial data with lesion measurements
│       Use cases: waterfall, swimmer, recist
└── ... [15-20 total datasets]

data-raw/
├── generate_breast_ihc.R (data generation scripts)
├── generate_lung_survival.R
└── ...
```

**Dataset requirements:**

- Realistic clinical variable names (with spaces, special characters)
- Missing data patterns typical of real studies
- Adequate sample size for statistical power
- Documented data dictionary
- Clear provenance (simulated vs real de-identified)
- Covers all major module functions

---

#### **[L] Video Tutorial Series**

**Status:** No video content
**Platform:** YouTube (ClinicoPath channel)
**Effort:** 4-6 weeks (1-2 videos/week)

**Proposed series (10 videos, 5-15 min each):**

1. **Getting Started with ClinicoPath** (10 min)
   - Installing jamovi + ClinicoPath
   - Interface overview
   - Loading example data
   - Running first analysis (Table One)

2. **Creating Publication-Ready Table One** (12 min)
   - crosstable module
   - Selecting variables
   - Statistical tests
   - Export to DOCX

3. **Survival Analysis Fundamentals** (15 min)
   - Kaplan-Meier curves
   - Log-rank test
   - Cox regression basics
   - Interpreting hazard ratios

4. **ROC Curve Analysis for Biomarker Validation** (15 min)
   - enhancedROC module
   - Youden index optimization
   - Comparing multiple markers
   - Clinical interpretation

5. **Decision Curve Analysis** (12 min)
   - decisioncurve module
   - Net benefit interpretation
   - Threshold selection
   - Clinical decision making

6. **Diagnostic Test Meta-Analysis** (15 min)
   - diagnosticmeta module
   - Sensitivity/specificity pooling
   - SROC curves
   - Heterogeneity assessment

7. **Treatment Response Visualization** (10 min)
   - waterfall plots
   - swimmer plots
   - RECIST integration

8. **Agreement & Reliability Analysis** (12 min)
   - Cohen's kappa
   - ICC for continuous measures
   - Bland-Altman plots

9. **Advanced Survival: Competing Risks** (15 min)
   - competingsurvival module
   - Cumulative incidence functions
   - Fine-Gray regression

10. **End-to-End Workflow: Biomarker Study** (20 min)
    - Data import → Descriptives → ROC → Decision curves → Export
    - Publication-ready outputs

**Recording setup:**

- Screen recording (1080p minimum)
- Clear narration with clinical context
- Closed captions (accessibility)
- Time-stamped chapters
- Accompanying written transcript

---

## 📌 **IMPLEMENTATION ROADMAP UPDATE (2026)**

### **Q1 2026 (Jan-Mar): Critical Fixes & Foundation**

**Week 1-2:**

- [ ] Complete notice serialization migration (34 remaining files)
- [ ] Resolve critical TODO/FIXME issues (P0 bugs only)

**Week 3-4:**

- [ ] Create automated test framework
- [ ] Write tests for top 5 functions (enhancedROC, survival, decisioncurve, crosstable, diagnosticmeta)

**Week 5-8:**

- [ ] Write 10 high-priority comprehensive vignettes
- [ ] Launch first 2 video tutorials (Getting Started + Table One)

**Week 9-12:**

- [ ] Expand clinical presets to 5 additional modules
- [ ] Implement cross-module integration (3 key workflows)
- [ ] Curate and document 10 example datasets

### **Q2 2026 (Apr-Jun): Enhanced UX & Quality**

**Week 1-3:**

- [ ] UI/UX consistency audit across all 364 functions
- [ ] Standardize option naming, defaults, help text
- [ ] Implement consistent CollapseBox organization

**Week 4-6:**

- [ ] Statistical accuracy validation (benchmark top 20 functions)
- [ ] Performance optimization (n=100k target)
- [ ] Add progress indicators to long-running analyses

**Week 7-9:**

- [ ] Variable name handling standardization (all modules)
- [ ] Systematic .escapeVar() implementation
- [ ] Test with real pathology datasets (complex names)

**Week 10-12:**

- [ ] Complete remaining 8 video tutorials
- [ ] Write 10 additional vignettes (cumulative: 20 total)
- [ ] CI/CD integration with automated testing

**Deliverables:**

- [ ] Consistent UI/UX across all modules
- [ ] 80% test coverage for statistical calculations
- [ ] <2s response time for n=10,000 rows
- [ ] 20 comprehensive vignettes (5.5% coverage)
- [ ] 10 video tutorials complete
- [ ] GitHub Actions CI/CD running

---

## 📊 **SUCCESS METRICS (Updated 2026)**

### **Technical Quality**

- [ ] **Zero** serialization errors in released version
- [ ] **<5** open P0/P1 bugs at any time
- [ ] **80%+** test coverage for core statistical functions
- [ ] **100%** accuracy vs reference implementations
- [ ] **All** 364 functions pass jmvtools::prepare()

### **Documentation**

- [ ] **20+** comprehensive vignettes by Q2 2026 (target: 50+ by year-end)
- [ ] **10** video tutorials by Q2 2026
- [ ] **15+** curated example datasets
- [ ] **100%** of new functions documented before release

### **User Experience**

- [ ] **10+** modules with clinical presets
- [ ] **<2s** analysis response for typical datasets (n <= 10,000)
- [ ] **Consistent** UI patterns across all modules
- [ ] **5+** cross-module workflow integrations

### **Adoption & Impact**

- [ ] **15k+** jamovi library downloads/year (up from 10k target)
- [ ] **50+** citations in peer-reviewed literature
- [ ] **100+** active forum discussions
- [ ] **4.5+/5** user satisfaction rating

---

## 📌 **Conclusion**

This roadmap provides a comprehensive, **jamovi-compatible** enhancement plan for the ClinicoPath module ecosystem. All features are designed to work within jamovi's tabular data structure, with clear specifications for variable types, data formats, and UI elements.

**CRITICAL NEXT STEPS (Start Immediately):**

1. [ ] Complete notice serialization migration (34 files)
2. [ ] Write first 10 comprehensive vignettes
3. [ ] Implement automated testing for top 20 functions
4. [ ] Expand clinical presets to 5 key modules
5. [ ] Create 10 curated example datasets

**Key Principles**:

- Rectangular data frames only
- Clear variable type specifications (Continuous, Nominal, Ordinal)
- Long format for repeated measures/clustered data
- One-click workflows with intuitive UIs
- Publication-ready outputs

**Next Actions**:

1. Review and approve roadmap
2. Create GitHub issues for high-priority features
3. Set up project milestones aligned with timeline
4. Begin implementation starting with Q1 Year 1 features

For questions or suggestions, please open an issue on the ClinicoPathJamoviModule repository.

---

## Drafts / Next steps (to implement later)

- jjoncoplot: expose a dedicated result for per-sample mutation burden (currently only in plot logic), and add UI enable/disable logic (e.g., enable `log10TransformTMB` only when `showTMB` is TRUE).

---

## chisqposttest Enhancements (Optional - Production-Ready Function)

**Status**: Function is production-ready and clinically safe (5/5 stars)
**Notice Pattern**: Recently refactored to use jmvcore::Notice (10 notices implemented)
**Priority**: Medium (enhancements, not fixes)

### Enhancement 1: Bootstrap Confidence Intervals for Phi Coefficient [M]

**Status**: ⏳ Planned for v0.0.32
**Dependencies**: boot package (suggested, not required)

**Implementation**:

- Add `phi_ci` column to `posthocTable` in chisqposttest.r.yaml
- Add `.calculatePhiCI()` private method in chisqposttest.b.R
- Use BCa bootstrap (999 iterations) for accurate interval estimates
- Handle small samples (n<20) gracefully with "n too small" message

**Files to modify**:

- `jamovi/chisqposttest.r.yaml` (line 127 - add phi_ci column)
- `R/chisqposttest.b.R` (line 900 - add helper method, line 594 - compute CIs)

**Clinical value**: Pathologists can report "Moderate association (φ=0.34, 95% CI [0.21, 0.48])" with precision estimates

**Rationale**: Bootstrap BCa CIs provide accurate intervals without parametric assumptions; ~50ms per comparison for n=100

---

### /check-function 2026-09-05 (standard profile)

**Done**: Enhancement 1 above is already shipped (`phiCI` option, `.calculatePhiCI()`, `phi_ci` column). Four `.()` fragment
splices (leading-space strings, `'`/`' and '` pieces) rewritten as whole sentences; end-to-end regression test for
variable names with spaces/punctuation/Unicode on both the raw-rows and the weighted `counts` (xtabs formula) paths;
`menuGroup` routed to `ExplorationT` for JamoviTest (move back after testing).

### /fix-function 2026-09-05

**Fixed** (regression tests in `test-chisqposttest-release-review.R`):

- [bug] `.validateAssumptions()` overwrote a "severe" expected-count level with "moderate" whenever n < 20, so the
  panel colour and severity were wrong for exactly the tables that trigger both. Now escalate-only.
- [bug] Fisher wording claimed a low-expected-count fallback even with "Always Fisher's exact" selected
  (`multipleTestingInfo` notice and the detailed-comparison "Method:" line).
- [wording] Clinical summary printed the option key ("after fdr correction"); shared `.posthocMethodLabel()` now
  feeds both the summary and the educational panel.
- [ux] `weightedDataInfo` is written at the top of `.run()` whenever `counts` is set, so the `visible: (counts)`
  panel is never a titled empty box.
- [i18n] All remaining user-facing literals wrapped in `.()` (error divs, both `reject()` messages, post-hoc
  messages, comparison section, `.run()` warnings, export table, residual interpretations, plot title/subtitle).
- [minor] `.plot()` returns `FALSE`, not `NULL`, when the plot option is off.

**Follow-ups (out of scope)**:

- [ ] [i18n] Catalog refresh (`jmvtools::i18nUpdate`) so `catalog.pot`/`tr.po` pick up the ~40 new msgids. Not run
      here: it regenerates the module-wide catalogs, which another session is also touching.
- [ ] [i18n] `test_used` ("Chi-square", "Fisher's exact", "Fisher's exact (Monte Carlo)") doubles as a logic key
      (`startsWith(x, "Fisher")`) and as the Test Method column text, so it is deliberately untranslated. Add a
      separate display label if translated column text is wanted.
- [ ] [reporting] The copy-ready Methods sentence never mentions the pairwise tests or the adjustment method, while
      the Results sentence does; add one clause when `posthoc != "none"`.

### /check-function-full 2026-09-05 (audit, then "fix detected issues")

**Fixed**: STRONG_WARNING notice for an expected count below 1 when the 20%-of-cells rule does not fire; the four
error paths now push an ERROR notice through a shared `.errorBox()` as well as the red `todo` box; WARNING for
non-integer `counts`; one-line INFO "Analysis summary" closes every run (stale serialization comment removed);
invalid `border: 1px border` CSS; three dark accent headings changed to `color: inherit`; `.a.yaml` example now
uses `Grade_Level x Group` (p = 0.010, post-hoc table populated) and the description no longer claims there is
no validation against established packages. Regression tests appended to `test-chisqposttest-release-review.R`.

**Not fixed**: `chisqposttest(data, rows = NULL, cols = NULL, counts = NULL)` from R errors inside
`jmvcore::select()` before the welcome message; that is jmvcore behaviour, not this module.

**Note**: the audit's "no vignette" finding was a tooling error (a failed zsh glob aborted the grep);
`vignettes/explorationt-chisqposttest-comprehensive.Rmd` exists and uses current option names.

### /review-function 2026-09-05

**Fixed**: hardcoded `set.seed(42)` in `.calculatePhiCI()` replaced by a `seed` Integer option (default 42, `.a.yaml`

- `.u.yaml` TextBox enabled by `phiCI` + `posthocTable` clearWith); `is.null()` fallback keeps 42 until
`jmvtools::prepare()` regenerates the header and wrapper. Unused `total_comparisons` assignment removed from
`.robustPairwiseTestsChunked()`.

**Pending prepare()**: `seed` option, the new example, and the reworded description all sit in the yaml only; the
R wrapper gains `seed = 42` after the next `prepare()` + `document()`. Then verify: same seed gives an identical
bootstrap interval, a different seed still runs.

**Follow-ups**:

- [ ] [i18n] tr.po has 11 of 217 `.()` strings translated and 88 not yet in the catalog; run the catalog refresh and
      `/prepare-translation chisqposttest`.
- [ ] [reporting] Pairwise table has no df column; a 2xC sub-table has C-1 df, so the chi-square statistic alone is
      hard to read. Add `df` next to `chi`.
- [ ] [perf] `.generateClinicalSummary()` runs twice when both the clinical summary and report sentences are on;
      compute once in `.run()` and pass to both.
- [ ] [lint] `quotes_linter` (single quotes) fires 15x, all in the generated-style `requireNamespace('jmvcore')`
      line and `asSource()`; style only.

### /release-review-function 2026-09-05

**Verdict**: ready after the user runs `jmvtools::prepare()` + `devtools::document()` (yaml edits pending: `seed`
option, example, description, `version: '1.0.9'`, `posthocTable` clearWith `seed`).

**Independently verified** (scratch `verify_chisqposttest.R`, not committed): omnibus chi-square and p vs hand
formula; adjusted residual vs Agresti eq. 2.4.5; Bonferroni-over-cells critical z vs `qnorm`; all six Holm
adjusted p vs the step-down rule; pairwise 2x3 chi-square and effect size vs hand formula; Cramer's V vs
`vcd::assocstats`; Fisher p vs `stats::fisher.test`; bootstrap CI contains the point estimate; power text vs
`pwr::pwr.chisq.test`. All match.

**Gates passed**: class name, Collate, case duplicates, file naming test, no committed .jmo/.tar.gz, refs resolve,
no duplicate .u.yaml names, headless UI render, rendering contract, state guards, theme, entities.

- [ ] [refs] `agresti2013` in `00refs.yaml` has no `url:`; the other six cited refs do. Add the publisher or DOI link.

---

### Enhancement 2: Residuals Interpretation Guidance Panel [H]

**Status**: ⏳ Planned for v0.0.32
**Dependencies**: None (pure HTML)

**Implementation**:

- Add `residualsGuidance` Html output to chisqposttest.r.yaml
- Insert blue-bordered guidance panel before residuals table
- Include clinical example: "If 'Grade 3 × Positive' has residual = +3.2..."
- Explain positive vs negative residuals with cutoff value

**Files to modify**:

- `jamovi/chisqposttest.r.yaml` (line 82 - add new Html output)
- `R/chisqposttest.b.R` (line 1220 - add guidance HTML before residuals)

**Clinical value**: Reduces user confusion about standardized residuals; clinicians understand which cells drive significant associations

**Rationale**: Standardized residuals are powerful but often misinterpreted by non-statisticians; contextual help improves usability

---

### Enhancement 3: Power Analysis Warning for Small Samples [M]

**Status**: ⏳ Planned for v0.0.32
**Dependencies**: pwr package (suggested, not required)

**Implementation**:

- Detect underpowered studies (n<50) after assumptions check
- Calculate required n for 80% power to detect medium effect (φ=0.3, Cohen 1988)
- Add WARNING notice with required sample size
- Fallback to heuristic (>=5 observations per cell) if pwr package unavailable

**Files to modify**:

- `R/chisqposttest.b.R` (line 1726 - add after low expected counts warning)
- DESCRIPTION (add pwr to Suggests)

**Clinical value**: Prevents misinterpretation of null results as "no association" when study is simply underpowered

**Rationale**: Small samples common in pathology studies; users need guidance on Type II error risk

---

### Implementation Priority

**High Priority (Next Release v0.0.32)**:

**Medium Priority (Future Release)**:

- ⏳ Enhancement 3: Power Analysis Warning (helps prevent Type II error misinterpretation)
- ⏳ Enhancement 1: Bootstrap CIs (enhances reporting quality)

**Timeline**: Can be implemented independently or together in ~2 hours total

**Note**: These are OPTIONAL enhancements for an already production-ready function. Current version (with Notice pattern) is ready for clinical use.

---

### Related Documentation

- Systematic check report: `/check-function chisqposttest` (2025-01-13)
- Comprehensive review: `/review-function chisqposttest` (2025-01-13)

---

---

# Deferred gaps from Balarajah-2026 review (2026-05-07)

Source: [literature/Balarajah-2026-Duodenal-adenocarcinoma-biomarkers-UK-cohort-citation-review.md](literature/Balarajah-2026-Duodenal-adenocarcinoma-biomarkers-UK-cohort-citation-review.md)

The first wave of fixes (Miller–Halpern + Monte-Carlo in `optimalcutpoint`,
panel-wide FDR in `ihcsurvival`, EPV warning + default Schoenfeld in
`multisurvival`) is implemented. The items below remain — each is scoped
as a focused, testable change.

## 1. Centre / cluster frailty option in `multisurvival`

**Why**: 7-centre cohorts (Balarajah 2026, BALLAD, J-BALLAD) need either a
random-effect frailty term or stratified Cox; ignoring centre clustering
underestimates HR standard errors. ClinicoPath has `frailtysurvival` but
it is a separate analysis card, not an option on the standard
multivariable Cox.

**How to apply**:

- `jamovi/multisurvival.a.yaml` — add a new `cluster` Variable option and a
  `cluster_method` List (`none` / `cluster_robust` / `frailty_gamma` /
  `frailty_gaussian` / `stratified`).
- `R/multisurvival.b.R` — extend the `coxformula` builder so the cluster
  term is appended via `cluster()` / `frailty()` / `strata()` depending on
  `cluster_method`. Touch carefully — the formula path interacts with
  Fine-Gray (`survival::finegray`), `finalfit::coxphmulti`, and the
  survminer/forestplot rendering, which all need the additional term to
  survive the round trip.
- Output: surface frailty variance + LR test in a new small table next to
  the main HR table.
- Tests: simulate 7-centre data with frailty variance ≈ 0.3; verify naïve
  Cox vs frailty Cox differ in HR SE and recovered variance ≈ truth.

## 2. Bootstrap-optimism wrapper in `survivalvalidation`

**Why**: The single most effective antidote to univariate-screening +
optimal-cut-point optimism is a bootstrap that re-runs the *entire*
pipeline (cut-point search + variable screen + Cox fit) inside each
resample. Critical for biomarker discovery papers like Balarajah 2026.

**How to apply**:

- `jamovi/survivalvalidation.a.yaml` — add `validation_strategy`
  (`bootstrap_apparent` / `bootstrap_optimism` / `cv_kfold`), `B` (default
  1000), and `include_cutpoint` (Bool, default true).
- `R/survivalvalidation.b.R` — implement Harrell-style 0.632/0.632+
  optimism correction. Resample with replacement; refit the full
  pipeline; compute apparent vs corrected C-index, calibration slope,
  shrinkage factor.
- Dependencies: `rms` (Harrell), `pec`, `riskRegression`.
- Tests: synthetic data with known true C and overfit pipeline; verify
  apparent C is biased high and optimism-corrected C ≈ truth.

## 3. `advancedimputation` ↔ `multisurvival` MI-pooled Cox bridge

**Why**: Balarajah 2026 discards 38 % of patients on adjuvant chemotherapy
information via complete-case analysis. Multiple imputation is mandatory
when missingness is non-trivial and missing-at-random is plausible.
ClinicoPath has `advancedimputation` but no clean way to feed imputed
datasets into a multivariable Cox.

**How to apply**:

- New helper: `R/utils-mi-cox.R` exporting `.miPooledCox(data, formula, m, method)`
  that runs `mice::mice` → `mice::with(coxph)` → `mice::pool` and returns a
  finalfit-compatible HR table.
- `jamovi/multisurvival.a.yaml` — add `useImputation` Bool + `imputationM`
  Integer (default 5) + `imputationSeed` Integer.
- `R/multisurvival.b.R` — when `useImputation` is true, route through the
  helper instead of single-fit Cox. Surface a notice with the fraction of
  missing information (FMI) per covariate.
- Tests: simulate MAR missingness; verify pooled HR ≈ HR on full data and
  pooled SE > complete-case SE.

## 4. RMST / absolute-risk reporting in `survival` / `multisurvival`

**Why**: Clinicians and pathologists prefer "median survival 43 vs 28
months" or "5-yr survival 38 % vs 22 %" over "HR 0.45". Especially
important when PH is questionable and HR misleads.

**How to apply**:

- `jamovi/multisurvival.r.yaml` — add `rmst_table` (columns: stratum,
  RMST, ΔRMST, 95 % CI). Gate behind a new `report_rmst` Bool option.
- `jamovi/multisurvival.a.yaml` — `report_rmst` Bool + `rmst_landmarks`
  String (e.g., `"12, 24, 60"`).
- `R/multisurvival.b.R` — wrap `survRM2::rmst2` per stratum. Also report
  KM-derived absolute survival probabilities at each landmark.
- Repeat the equivalent for the simpler `survival` analysis card.
- Dependencies: `survRM2` (CRAN, lightweight).
- Tests: parametric Weibull simulation with known RMST(t); verify within
  Monte-Carlo error.

## Prioritization (recommended order)

1. **#4 RMST** — smallest, highest clinician value, no architectural risk.
2. **#1 Cluster/frailty** — high impact for multi-centre studies; medium
   effort because of the formula-builder churn.
3. **#3 MI bridge** — high impact; medium effort; needs careful pooling
   semantics.
4. **#2 Bootstrap optimism** — highest impact for biomarker papers;
   largest effort because the pipeline must be reified to a callable.

## meddecide module audit follow-ups (2026-05-14)

Source: `docs/audit/MODULE_AUDIT_REPORT_20260514-1847.md` (audit ran against the
standalone `/Users/serdarbalci/Documents/GitHub/meddecide` working copy; the
three HIGH security findings have already been remediated in
ClinicoPathJamoviModule — XSS in `decision.b.R:625-633` / `:663-672` via
`private$.safeHtmlOutput`, XSS in `decisioncompare.b.R:1816,1841` pre-patched,
and C1 formula-injection in `nogoldstandard.b.R:642` via
`jmvcore::composeTerms` + `jmvcore::asFormula`). The items below are the
out-of-scope findings from the same audit, deferred for separate work.

### [clinical-safety] enhancedROC — add AUC threshold notices

- AUC < 0.5 → ERROR ("worse than chance — verify outcome coding / class
  inversion").
- AUC < 0.7 → STRONG_WARNING ("poor discrimination — interpret cautiously").
- `enhancedROC.b.R` already detects inversion via `.detectInverted`; surface
  the result as a `jmvcore::Notice` banner, not a buried HTML paragraph.
- Run: `/fix-notices enhancedROC`.

### [clinical-safety] psychopdaROC — add AUC threshold + DeLong sample-size notices

- Same AUC < 0.5 / < 0.7 thresholds.
- DeLong's test requires reasonable sample size; surface STRONG_WARNING when
  n_pos × n_neg is small (rough guard: < 50 per class).
- `psychopdaROC.b.R` currently uses `jmvcore::reject` for fatal errors but no
  `jmvcore::Notice` at all (0 uses across 5,601 lines).
- Run: `/fix-notices psychopdaROC`.

### [clinical-safety] nogoldstandard — LCA convergence + small-n notices

- `poLCA` can silently return a degenerate solution when fewer than ~30 starts
  converge. Surface STRONG_WARNING when `best_model` count of successful starts
  < 25 % of `n_starts`.
- STRONG_WARNING when total cases < 100 (Hui-Walter assumption: at least two
  populations with sufficient observations per pattern).
- Run: `/fix-notices nogoldstandard`.

### [statistical-validation] reference-implementation parity reviews

- `/review-function agreement` — kappa2 / ICC / kripp.alpha / Gwet AC parity
  against `irr`/`psych`/`irrCAC`.
- `/review-function psychopdaROC` — DeLong / IDI / NRI / meta-analysis parity
  against `pROC` / `cutpointr` / `metafor` references.
- `/review-function decision` and `/review-function decisioncompare` — Wilson
  vs Clopper-Pearson CIs, McNemar small-sample exact path.
- `/review-function nogoldstandard` — Hui-Walter and Joseph-Gyorkos canonical
  reference parity.
- `/review-function sequentialtests` — parallel-test combined PPV formula
  cross-check (this function is otherwise exemplary).
- `/review-function cotest`, `/review-function decisioncalculator`,
  `/review-function decisioncombine` — Bayes prior-override math; pattern
  enumeration coverage.

### [hygiene] jmvcore migration sweep — 8 functions

- 31 bare `stop()` in `.b.R` (only 16 use `jmvcore::reject`); 8 `na.omit()` on
  jamovi-attributed frames could use `jmvcore::naOmit` to preserve column
  attributes (`measureType`, `values`).
- Affected: `agreement`, `decisioncombine`, `decisioncompare`,
  `kappasizefixedn`, `kappasizepower`, `nogoldstandard`, `psychopdaROC`,
  `sequentialtests` (minor).
- Run per function: `/jamovify-function <name> --pattern=error,na --apply`.

### [hygiene] notice-system consolidation

- `decision`, `decisioncompare`, `decisioncombine`, `nogoldstandard` each
  ship a custom `.addNotice` / `.renderNotices` HTML-rendered notice surface
  that parallels `jmvcore::Notice`. Pick one — `jmvcore::Notice` integrates
  with jamovi's native banner UI; the custom system renders only inside a
  function-private HTML block and won't be picked up by jamovi's
  serialization fixes.
- Reference: `decisioncalculator.b.R` (17 `jmvcore::Notice` uses) and
  `sequentialtests.b.R` (24 uses) — the module's "right" pattern.

### [hygiene] zero-or-stub notice coverage — 10 functions

- `agreement` (0 jmvcore notices; uses `setNote("error", …)` on tables —
  these are below the result panel and easy to miss).
- `cotest` (0; validation silent → user sees NaN).
- `enhancedROC` (0).
- `kappasizeci`, `kappasizefixedn`, `kappasizepower` (0 each).
- `psychopdaROC` (0).
- Plus the four functions with custom notice systems above.
- Run per function: `/fix-notices <name>`.

### [i18n] module-wide internationalization absent

- No `jamovi/i18n/` directory in either `meddecide/` or
  `ClinicoPathJamoviModule/` for these analyses, no `.po` / `.pot` catalogs,
  no `NAMESPACE` `importFrom(jmvcore, .)` (relies on `import(jmvcore)`).
- Even where `.()` is used (`enhancedROC` 143 wraps, `nogoldstandard` 95,
  `decision` 91) no extraction catalog exists, so all strings render English.
- 7 of 13 meddecide functions have zero `.()` wraps: `agreement` (3),
  `cotest`, `decisioncalculator`, `decisioncombine`, `kappasize*`,
  `sequentialtests`.
- Action: bootstrap `jamovi/i18n/{catalog.pot,en.po,tr.po}` once, then
  `/prepare-translation <name>` per function (start with the ones already
  wrapped: `enhancedROC`, `nogoldstandard`, `decision`).

### [integration] output-overdeclaration — verify visibility per preset

- 5 functions declare 2× more outputs than they populate; rest is gated by
  `setVisible(FALSE)` defaults. Users toggling unfamiliar flag combinations
  may see blank result panels.

  | Function | Outputs | Setters | Ratio |
  | --- | --- | --- | --- |
  | `agreement` | 396 | 131 | 3.0× |
  | `enhancedROC` | 173 | 60 | 2.9× |
  | `psychopdaROC` | 158 | 59 | 2.7× |
  | `decisioncombine` | 72 | 21 | 3.4× |
  | `decision` | 68 | 32 | 2.1× |

- Run per function: `/check-function-full <name>` with `check_external=true`
  to verify each flag toggles the right output.

### [testing] add regression tests for 11 missing analyses

- Only `tests/testthat/test-decision.R` (271 LOC) and `tests/testthat/test-roc.R`
  (42 LOC) exist (these live in the meddecide submodule, not in
  ClinicoPathJamoviModule's `tests/`).
- Missing: `agreement`, `cotest`, `decisioncalculator`, `decisioncombine`,
  `decisioncompare`, `enhancedROC`, `kappasizeci`, `kappasizefixedn`,
  `kappasizepower`, `nogoldstandard`, `sequentialtests`.
- Reference: `test-decision.R` already provides utility-function unit tests +
  integration tests against the `histopathology` example dataset.

### [correctness] likelihoodratio: `manualCutpoint` unusable value - DONE (2026-08-14)

Fixed. Root cause was worse than the sweep predicted: it crashed for EVERY
cutpoint method, not just `manual`.

- `manualCutpoint` was `type: Number` with NO `default:`, so it arrived as NULL.
  jamovi then threw `missing value where TRUE/FALSE needed` while comparing it
  for `clearWith` (it is listed in `likelihoodratio.r.yaml:20`) - **before any
  backend code ran**, and including under the default `youden` method, which
  never reads the value. Verified: `manualCutpoint = NULL` and `= NA_real_` both
  crash under `manual` AND `youden`; any real number works.
  Note `jmvcore::OptionNumber$new("x", NULL, default = 0)` still yields NULL, so
  a declared default fixes the GUI and omitted-argument paths but not a caller
  who passes NULL explicitly.
- Fix 1 - `jamovi/likelihoodratio.a.yaml`: `default: 0` on `manualCutpoint`, as
  the Number contract requires.
- Fix 2 - `R/likelihoodratio.b.R`: a default of 0 would then crash differently,
  because a cutpoint outside the data range puts every case on one side, the
  2x2 table collapses and `contingency[2,1]` threw `subscript out of bounds`
  (reproduced). The backend now builds the table over fixed `factor(levels =
  c(0,1))`, and when the split is degenerate it refuses to run and tells the
  user to enter a cutpoint inside the observed range - naming that range - or to
  pick an estimated method. A second guard rejects a non-finite cutpoint from
  any method.
- Regression cover in `tests/testthat/test-likelihoodratio.R` (12 pass). Proven
  to fail against the pre-fix code with `subscript out of bounds`.
- Still open, deliberately: the `.a.yaml` change needs `jmvtools::prepare()` +
  `devtools::document()` to reach the wrapper. Until then `manualCutpoint`
  remains a bare required argument.

### [jamovi/yaml] 220 further defaultless Variable/Variables options (module-wide)

Found 2026-08-14 by the post-regeneration sweep. Same defect class already
fixed here for `vartree` (percvar/summaryvar/prunebelow/follow) and
`categorize` (var), and previously for `agreement()` and `diagnosticmeta()`.

- 220 Variable/Variables options across 89 analyses have no `default:` yet are
  NULL-guarded as optional by their own `.b.R`. Each compiles to a BARE
  REQUIRED wrapper argument, so programmatic R callers - and
  `R CMD check --run-donttest` over any `@examples` - fail with
  `argument "X" is missing, with no default`. The jamovi GUI hides this
  entirely because it never omits an option.
- Worst offenders: `qualityoflife` (13), `qtwist` (9), `epidemiosurvival` (7),
  `decisiongraph` (7), `progressionsurvival` (5), `outbreakanalysis` (5),
  `jvisr` (5), `ihcimmune` (5), `biomarkerdiscovery` (5).
- IMPORTANT - do not fix mechanically. A bare required argument is CORRECT for
  an analysis's mandatory primary input; 314 of 390 wrappers have one by
  design. `alluvial`'s `vars` was checked and is correctly bare (the backend
  hard-rejects fewer than 2 variables, so a NULL default would convert a clear
  error into a silent empty result). The test is whether the backend
  NULL-guards the option as optional - only then does it want `default: NULL`.

### [jamovi/generated] `0000.yaml` accumulates stale and duplicate analysis entries

Found 2026-08-14. `jmvtools::prepare()` adds manifest entries but never prunes
them, so the generated `jamovi/0000.yaml` has drifted from the source tree.

- 20 entries have NO backing source at all - no `jamovi/<name>.a.yaml`, no
  `R/<name>.h.R`, no `R/<name>.b.R` - and ship as menu items with no analysis
  behind them: chisqposttestaddon, datecorrection, decisioncombine1,
  enhancednonparametric, flexiblebaseline, flexparametricadv,
  flexparametricadvanced, ggflowchart, ggoncoplot, jconsort, jflowchart,
  jjriverplot, jjsankeyfier, jjstreamgraph, powercomprisk, powersurvival,
  principalcox, stagemigration1, survivalPowerComprehensive, survivalpower.
  Several look like rename leftovers whose live counterpart exists under a
  different name (`jjriverplot` vs `R/riverplot.b.R`; `ggoncoplot` vs
  `R/jjoncoplot.b.R`; `survivalpower`/`survivalPowerComprehensive` vs
  `R/survivalPower.b.R` and `R/comprehensiveSurvivalPower.b.R`).
- 10 names appear TWICE (420 entries, 410 distinct): samplingerror,
  classification, psychopdaROC, statsplot2, jjridges, patientdashboard,
  populationhealth, precisionrecall, ordinalmixedmodel, enhancedROC.
  `samplingerror` is a byte-for-byte duplicate; the others differ only in
  menuGroup/title, so one copy is a stale pre-rename or pre-dev-route entry
  (e.g. `precisionrecall` under both `meddecideExtraD` and `meddecide`).
  Duplicate manifest entries produce duplicate/contradictory menu items.
- None of the 14 release-reviewed analyses are affected (each appears exactly
  once, under `Exploration`).
- `0000.yaml` is GENERATED - do not hand-edit. Establish which names are dead,
  delete or rename the corresponding sources, then regenerate. Deleting a stale
  entry by hand would be undone by the next `prepare()`.

### [correctness] dev-routed `*2` analyses fail their own tests (pre-existing)

Found 2026-08-14 while verifying the post-`prepare()` regeneration. These are
`menuGroup: ExplorationD` (dev-routed, NOT in the production menu), so they do
not block the ClinicoPathDescriptives release - but they are real failures and
their test files currently only pass by accident of never being run.

| Test file | Result | Failure |
| --- | --- | --- |
| `test-crosstable2.R` | 0 pass / 1 fail / 1 err | `object 'NAgroup' not found` |
| `test-reportcat2.R` | 1 pass / 4 fail | analysis returns non-list; `write_omv` rejects it |
| `test-summarydata2.R` | 1 pass / 4 fail | same as above |

- `NAgroup` appears nowhere in `R/`, `jamovi/`, or `tests/` - it is built
  dynamically, almost certainly `paste0(NA, "group")` from an option that is
  unset on the `sty = 'nejm'` path (`crosstable2.r.yaml` only declares
  `visible:` for `arsenal`/`finalfit`/`gtsummary`, so `nejm` is under-covered).
- `reportcat2`/`summarydata2`: `expect_true(is.list(model))` and
  `inherits(model, 'jmvcoreClass')` both FALSE, then
  `jmvReadWrite::write_omv()` errors with "Input data are either not a data
  frame or have incorrect ... dimensions". Check what the analysis actually
  returns before assuming the test is wrong.
- Confirmed NOT caused by the 2026-08-13/14 release-review work: the
  `.b.R`/`.a.yaml`/`.h.R` for all three are untouched by both the review and
  the module-wide `jmvtools::prepare()` regeneration (`git status` clean for
  those paths). The only session change was a comment-only TODO added to
  `R/reportcat2.b.R` in `2a1410a64`.
- Decide first whether these three dev analyses are still wanted. If they are
  being retired, delete the analyses and their test files rather than fixing
  them; `reportcat2` also still carries the `summary.factor()` `"NAs"` defect
  already fixed in `R/reportcat.b.R`.

### [architecture] split agreement.b.R (10,559 LOC monolith)

- Single `.b.R` with 146 options, 396 declared outputs, 970-line `.run()`
  starting at line 9,584. Helpers are extracted but the file is hard to
  navigate and review.
- Suggested split: one helper file per analysis family
  (`agreement_kappa.R`, `agreement_icc.R`, `agreement_kripp.R`,
  `agreement_gwet.R`, `agreement_bootstrap.R`, …) sourced from `agreement.b.R`,
  keeping the R6 class definition slim.
- This is a refactor, not a behaviour change. Defer until after the
  statistical-parity reviews above.

---

# release-review-function prompt

You are an expert R package and jamovi module developer with advanced expertise in biostatistics, clinical research, pathology, and clinician-facing software.

Your task is to perform a rigorous end-to-end review and improvement of the jamovi analysis `FUNC_NAME`.

Before making changes, read and follow all relevant development guides in the `vignettes/` directory whose filenames begin with `jamovi_`. Also inspect repository-level guidance such as `AGENTS.md`, `CONTRIBUTING.md`, and existing conventions in similar analyses.

## Scope

Identify every file and component associated with `FUNC_NAME`, including:

- The underlying R computation functions
- `.a.yaml` analysis definition
- `.b.R` backend implementation
- `.r.yaml` results definition
- `.u.yaml` user interface definition
- Generated files, tests, documentation, examples, and translations, where applicable

Trace the complete data flow:

```text
User interface → .u.yaml → .a.yaml arguments → .b.R processing
→ statistical computation → .r.yaml results → displayed output
```

## Review requirements

### 1. Mathematical and statistical validity

Critically evaluate whether the analysis is mathematically and statistically correct.

Check:

- Definitions, formulas, estimators, and algorithms
- Assumptions and whether they are stated or tested appropriately
- Handling of categorical, continuous, ordinal, paired, repeated, censored, weighted, and missing data, as relevant
- Factor coding, reference levels, contrasts, transformations, and interactions
- Confidence intervals, standard errors, test statistics, degrees of freedom, and p-values
- Multiple-testing adjustments
- Effect sizes and their interpretation
- Numerical stability, convergence, boundary cases, and singular models
- Agreement between labels, documentation, implementation, and reported statistics
- Whether interpretations avoid causal or clinical claims unsupported by the method

Independently verify important calculations against trusted R packages, published formulas, or small hand-calculated examples when feasible.

### 2. Argument and data flow

Confirm that:

- Every `.a.yaml` option is declared with the correct name, type, default, allowed values, and variable constraints
- Every option is read and used correctly in `.b.R`
- Defaults are consistent across `.a.yaml`, `.u.yaml`, backend code, documentation, and tests
- UI selections reach the intended computation without silent coercion or loss of information
- Variable types and measurement levels are validated appropriately
- Invalid or incompatible option combinations are prevented or handled clearly
- Missing, empty, filtered, and grouped datasets are handled safely
- Recalculation and state restoration work correctly when inputs change
- No declared argument is unused, and no backend behavior lacks a corresponding exposed option unless intentionally internal

### 3. Backend implementation

Review `.b.R` and supporting R code for:

- Logical correctness and consistency with the intended method
- Safe preprocessing and correct row alignment
- Correct subsetting, filtering, grouping, and missing-data handling
- Robust error and warning handling
- Clear, actionable messages for users
- Proper jamovi lifecycle and results-population patterns
- Performance on realistically sized clinical datasets
- Reproducibility and deterministic behavior where expected
- Maintainability and consistency with neighboring analyses
- Avoidance of duplicated or dead code

### 4. Results and presentation

Confirm that `.r.yaml` and the backend produce clinically meaningful, internally consistent output.

Check:

- Tables, plots, headings, footnotes, and notes
- Correct result types, formats, precision, and visibility conditions
- Appropriate units, labels, reference groups, and confidence levels
- Consistency between numerical results and narrative interpretations
- Clear differentiation between estimates, uncertainty, and significance
- Visibility of sample sizes, excluded observations, missing-data handling, and relevant assumptions
- Graceful presentation when a result cannot be computed
- Absence of misleading precision, ambiguous abbreviations, or overstated conclusions

### 5. User interface and usability

Evaluate `.u.yaml` from the perspective of clinicians and pathologists who may not be statisticians.

Ensure that:

- All necessary analytical options are available
- Options are logically grouped and ordered
- Labels use clear clinical language while remaining statistically accurate
- Defaults are safe, conventional, and useful
- Advanced options do not overwhelm routine users
- Mutually incompatible choices are disabled or validated
- Required inputs and expected variable types are obvious
- Help text, tooltips, and option descriptions explain consequences
- The interface follows conventions used by other analyses in the module
- The analysis supports a coherent workflow from data selection to interpretation

Do not add options merely for completeness. Each exposed option must have a defensible clinical or statistical use.

### 6. Clinical readiness and safety

Assess whether the analysis is suitable for use by clinicians and pathologists.

Look specifically for:

- Clinically misleading labels or interpretations
- Incorrect treatment of diagnostic, prognostic, survival, agreement, repeated-measure, or laboratory data, where relevant
- Confusion between statistical significance and clinical importance
- Inadequate reporting of uncertainty
- Unsupported diagnostic or treatment recommendations
- Edge cases common in clinical datasets, including sparse groups, rare events, perfect separation, zero cells, ties, detection limits, and heavy missingness
- Privacy or data-leakage concerns in output or diagnostics
- Situations requiring explicit limitations or warnings

Treat the analysis as decision-support software, not as an autonomous medical decision maker.

### 7. Testing and release readiness

Inspect existing tests and add or improve tests as needed. Include:

- Typical valid analyses
- Independently verifiable numerical reference cases
- Defaults and every meaningful option branch
- Missing data and filtered rows
- Empty selections and insufficient sample sizes
- Constant variables, zero-variance groups, sparse categories, and extreme values
- Invalid and incompatible inputs
- Previously identified regressions
- Result visibility and output structure
- UI-to-backend argument consistency

Run the most relevant tests and package/module checks available in the repository. Regenerate derived jamovi files only through the project’s documented workflow.

## Implementation rules

- Fix confirmed problems and implement justified improvements.
- Do not remove existing functionality.
- Preserve backward compatibility unless retaining a behavior would produce materially incorrect or unsafe results.
- If compatibility conflicts with correctness, document the conflict and choose the safest minimal change.
- Avoid unrelated refactoring.
- Follow the repository’s established coding and formatting conventions.
- Do not edit generated files directly when they have an authoritative source file.
- Do not silently change statistical defaults; explain and test any necessary default change.
- Add clear validation messages rather than allowing cryptic downstream errors.
- Support every substantive conclusion with code evidence, test evidence, or a statistical reference.
- Do not claim release readiness if important checks could not be completed.

## Required deliverables

Complete the implementation, then report:

1. **Overall verdict:** whether `FUNC_NAME` is mathematically valid, clinically appropriate, and release-ready.
2. **Findings:** problems grouped by severity—critical, major, moderate, and minor—with affected files.
3. **Changes made:** concise explanation of each correction or improvement.
4. **Statistical verification:** how important calculations were independently checked.
5. **Data-flow audit:** confirmation of mappings among `.u.yaml`, `.a.yaml`, `.b.R`, and `.r.yaml`, including unused or missing mappings.
6. **Test results:** commands or checks run and their outcomes.
7. **Remaining limitations:** unresolved risks, assumptions, or manual checks.
8. **Release recommendation:** one of:
   - Ready for release
   - Ready after specified minor actions
   - Not ready for release

Begin by locating the relevant development guides and all files associated with `FUNC_NAME`. Then inspect the implementation, establish expected behavior, make targeted corrections, and verify the final result.

## [jamovi/yaml] Leading-`!` in `.r.yaml` visible/enable is silently always-true

Found during the `decision` release review (2026-08). jmvcore routes a `visible:`/`enable:`
expression to the R evaluator only when it matches `^\([\$A-Za-z].*\)$`
(`jmvcore:::Options$public_methods$eval`). An expression starting with `!` fails that regex,
so `eval` returns the **raw string** — which is truthy. The item is permanently visible and
nothing errors.

Empirically reproduced: `benfordOptions$new(var="x")$eval("(!var)")` returns the string
`"(!var)"`, not `FALSE`. Same for `agepyramid` `(!age || !gender)` and `consortdiagram`
`(!participant_id)`. In practice this means "Getting Started" welcome panels sit permanently
above every completed analysis.

Expressions using jamovi's `option:level` syntax (`(!rotation:none)`) fail identically — `:`
is not valid R.

**`.u.yaml` is NOT affected** — those are evaluated by the frontend JavaScript, which handles
`!` and `option:level` correctly. The 36 `.u.yaml` instances are fine; leave them alone.

Fix idiom — restate without the leading `!`, and use `length(x) == 0` for Variable/Variables
options (their value is a list, which R's `&&` rejects):

```yaml
# before (always visible)
visible: (!(gold && newtest && goldPositive && testPositive))
# after
visible: (length(gold) == 0 || length(newtest) == 0 || length(goldPositive) == 0 || length(testPositive) == 0)
```

Each change needs `jmvtools::prepare()` to reach `.h.R`.

- [x] `decision.r.yaml:11` — fixed
- [ ] 25 remaining across 16 files; full list in the grep below
- **CAUTION (verified 2026-08-11):** the list below is over-broad - not every leading-`!` form is
  broken. `jjscatterstats.r.yaml:86`, `visible: (!is.null(colorvar) || !is.null(sizevar) || ...)`,
  was tested directly against the installed jmvcore and resolves **correctly**: FALSE with no
  aesthetic variable set, TRUE with `colorvar`, TRUE with `sizevar`. The
  `(!is.null(x) && x != "")` entries for `decisioncompare` are the same shape. Test each form
  before "fixing" it - rewriting a working expression is a regression, and the whole
  jjscatterstats analysis (7 visible expressions, all forms) was verified sound.

```
advancedtrials.r.yaml:131:      visible: (!biomarker_strategy:all_comers)
agepyramid.r.yaml:11:      visible: (!age || !gender)
aivalidation.r.yaml:95:      visible: (!crossValidation:none)
benford.r.yaml:11:      visible: (!var)
consortdiagram.r.yaml:10:      visible: (!participant_id)
cotest.r.yaml:61:      visible: (!indep)
decisioncompare.r.yaml:21:      visible: (!is.null(test1) && test1 != "")
decisioncompare.r.yaml:65:      visible: (!is.null(test2) && test2 != "")
decisioncompare.r.yaml:109:      visible: (!is.null(test3) && test3 != "")
decisioncompare.r.yaml:256:      visible: (!is.null(stratify) && stratify != "")
epidemiosurvival.r.yaml:140:      visible: (!age_standardization:none)
factoranalysis.r.yaml:69:                  visible: (!rotation:none)
factoranalysis.r.yaml:74:                  visible: (!rotation:none)
factoranalysis.r.yaml:172:            visible: (!scores:none)
explainableai.r.yaml:315:          visible: (!clustering_method:none)
explainableai.r.yaml:342:          visible: (!clustering_method:none)
haralicktexture.r.yaml:116:      visible: (!biomarker_context:general)
haralicktexture.r.yaml:123:      visible: (!biomarker_context:general)
ihcheterogeneity.r.yaml:10:      visible: (!biopsy1)
jjpubr.r.yaml:21:      visible: (!xvar)
jjscatterstats.r.yaml:86:      visible: (!is.null(colorvar) || !is.null(sizevar) || !is.null(shapevar) || !is.null(alphavar) || !is.null(labelvar))
partialcorrelation.r.yaml:41:        visible: (!multipleComparison:none)
partialcorrelation.r.yaml:111:        visible: (!multipleComparison:none)
relativesurvival.r.yaml:133:      visible: (!regression_model:none)
relativesurvival.r.yaml:268:      visible: (!regression_model:none)
tidyplots.r.yaml:10:      visible: (!xvar || !yvar)
```

## [meddecide] decisioncompare: `excludeIndeterminate` — DONE (2026-08-07)

Was a silent no-op: it filtered on `c(positiveLevel, setdiff(levels, positiveLevel))`, i.e. every
level, so equivocal results were still collapsed into Negative and still inflated specificity and
NPV — the exact harm the checkbox promises to prevent. On a 60-case fixture with 20 Equivocal
results, specificity read 0.950 with the option both off *and* on; excluding them gives 0.900.

**Fixed.** Added `goldNegative`, `test1Negative`, `test2Negative`, `test3Negative`
(`type: Level`, mirroring `jamovi/decision.a.yaml`) so the user names which level is a genuine
negative. When supplied, rows outside {positive, negative} are dropped and the retained/excluded
counts are reported; when not supplied the analysis says plainly that it cannot act rather than
pretending to. Identical positive/negative levels are rejected. Regression tests cover both paths.

⚠️ **BREAKING_CHANGE, and it needs regeneration to take effect.** `Level` options cannot carry a
`default:`, so all four become **required arguments** of the `decisioncompare()` wrapper once
`jmvtools::prepare()` recompiles `R/decisioncompare.h.R`. All call sites in this repo were updated
(tests, `R/data_decisioncompare_docs.R` roxygen `@examples`, `inst/examples/`). Third-party scripts
calling `decisioncompare()` must add the four arguments (`NULL` when unused).

The test suite routes through `tests/testthat/helper-decisioncompare.R`, which passes only the
arguments the *currently compiled* wrapper declares — so the suite is green both before and after
regeneration. The roxygen `@examples` and `inst/examples/` deliberately use the post-regeneration
API and will fail `R CMD check --run-donttest` until `prepare()` + `document()` are run.

- [x] [tooling] YAML 1.1 boolean tokens in analysis yamls - DONE 2026-08-10.
      117 tokens across 84 `jamovi/*.a.yaml` / `*.r.yaml` files were quoted (`- name: n` ->
      `- name: 'n'`). Proven inert for the jamovi compiler: `jmvtools::prepare()` before and
      after produced byte-identical output for all 389 `.h.R` files (the only 0000.yaml delta
      was an unrelated menuGroup change). R's `yaml` package now reads every option `name` as a
      string; previously 84 files handed back `FALSE`, silently breaking `tests/generate_tests.R`
      and the audit tests. Found during the kappaSizeFixedN release review.

- [ ] [tests] Rewrite `tests/testthat/test-jjridges.R` against the real `jjridgesClass`.
      The file had never executed: it opened with `library(ClinicoPathJamoviModule)`, which is
      the repository name, not the package (`ClinicoPath`), so testthat reported a single
      file-level error and all twelve tests inside were invisible. Fixing that plus 19
      `ClinicoPathJamoviModule:::` references, a `jmvcore::Output$new(type='html')` call using
      a non-existent argument, and the mock's method environments (re-parented from `baseenv()`
      onto the package namespace so `.()` resolves) got 3 of 12 passing. The rest are defeated
      by the approach: the file builds a fake `self` as a plain list and rebinds extracted
      private methods onto it, which the current R6 class does not support. They now skip with
      a reason. Use `jjridgesClass$new(options = ..., data = ...)` and
      `a$.__enclos_env__$private$...` instead - see `test-jjridges-release-review.R`.
      Found during the jjridges release review, 2026-08-11.

- [x] [tests] ROOT-CAUSED: `invalid 'row.names' length` from `jmvcore::select()` - DONE 2026-08-11.
      Not a flake and not a jmvcore bug: it is jmvcore's non-standard evaluation. The generated
      wrappers run every variable argument through `jmvcore::resolveQuo(jmvcore::enquo(x))`, and
      `resolveQuo` returns a BARE SYMBOL's own NAME (that is the idiom that lets you write
      `dep = age` to mean the column `age`). So `x_var = x_var`, or `dep = vars` where `vars`
      holds a character vector of column names, asks for a column literally called "x_var" /
      "vars". Every requested column is absent, `select()` builds a 0-column data frame, and
      copying the original row names onto it fails with an error that names neither the option
      nor the column. Diagnosed by dumping the `select()` frame with `withCallingHandlers` +
      `sys.frames()`: `columnNames = c("x_var","y_var","group_var")`, `length(out) = 0`,
      `nrow(df) = 120`. Fix in the CALLER: `!!x_var`, or a literal, or `do.call` with a value
      list - all three verified. Fixed the 4 affected call sites (test-hullplot-integration.R,
      test-jjcorrmat-integration.R x8, test-jjcorrmat-basic.R); both suites are now green
      (hullplot 366/0/0, jjcorrmat 347/0/0), and both release-review files carry a regression
      test that pins the contract.

- [ ] [tests] Audit the other bare-symbol variable arguments in the test suite.
      An AST scan of `tests/testthat/test-*.R` against the `resolveQuo` arguments of all 368
      generated wrappers finds 289 bare-symbol variable arguments across 34 files (heaviest:
      test-diagnosticmeta-notices-wilsonci.R 77, test-diagnosticmeta-critical-fixes.R 56,
      test-jggheatmap.R 26, test-finegray-competing-risks.R 21). MOST ARE CORRECT - passing a
      bare symbol is the intended way to name a column. The trap is only the subset where the
      symbol holds a column name rather than being one; those currently pass only because the
      test asserts something weak, or fail with the opaque row.names error. 57 of the 289 have
      `argument name == symbol name`, which is the highest-risk pattern. Scanner:
      /tmp/hp/scan.R (walks each parsed expression, so comments and strings are ignored).
      Found during the hullplot release review, 2026-08-11.

- [ ] [package] `formula.tools` breaks `stats::oneway.test` for the whole R session.
      ROOT CAUSE (this supersedes an earlier, wrong entry that blamed `library(ClinicoPath)`
      masking base functions - see the correction note below).
      `formula.tools` registers an `as.character.formula` S3 method returning ONE deparsed
      string ("y ~ g") where base R returns `c("~", "y", "g")`. `stats::oneway.test`'s second
      guard is `length(as.character(formula)) != 3L`, so it rejects every valid formula with
      "a two-sided formula is required" - for every package in the session, fully-qualified
      calls included.
      CHAIN: firthregression uses `logistf` (requireNamespace-guarded), `logistf` Imports
      `formula.tools`. So the breakage arms itself the first time a user runs Firth regression
      in a jamovi session, and is always armed under `devtools::load_all`, which loads
      DESCRIPTION Imports eagerly.
      BLAST RADIUS is narrow and was measured: ONLY `oneway.test`. `t.test`, `kruskal.test`
      and `bartlett.test` formula methods are unaffected. Downstream, `statsExpressions::
      oneway_anova` (Welch ANOVA) fails, which is why jjbetweenstats' 3+ group subtitle
      takeover falls back - now disclosed to the user rather than silent.
      Already worked around once in `R/ihcheterogeneity.b.R` (Levene's test switched to
      `aov()`); that comment misdiagnosed it as an R6/namespace effect and has been corrected.
      OPTIONS: (a) accept it - the two module call sites are defended and the jjbetweenstats
      fallback is disclosed; (b) drop `logistf` in favour of a Firth implementation that does
      not pull formula.tools (`brglm2::brglmFit`, NOT currently installed); (c) report upstream
      to formula.tools. Reproduce:
        Rscript -e 'd <- data.frame(y=rnorm(9), g=factor(rep(1:3,3)));
                    print(stats::oneway.test(y~g, d)$p.value);
                    loadNamespace("formula.tools");
                    print(try(stats::oneway.test(y~g, d)))'
      CORRECTION: `library(ClinicoPath)` does NOT mask base/stats functions - NAMESPACE
      exports none of them. The masking observed earlier (format() returning a number,
      terms/aov/t.test/setdiff shadowed) is caused by `devtools::load_all()`, whose
      `export_all` argument defaults to TRUE and dumps the whole namespace onto the search
      path. Dev and test scripts should use `devtools::load_all(".", export_all = FALSE)`,
      which is also closer to how jamovi loads the module.
      Found during the jjbetweenstats release review, 2026-08-11.

- [ ] [jjbetweenstats] Findings verified but NOT fixed in the release-review pass.
      A 63-agent adversarial review confirmed 50 findings; the critical one and all 14 majors
      are fixed. These survived verification and remain open, roughly in priority order:
        *padjustmethod defaults to "holm", which double-corrects the Games-Howell pairwise
          p-values ggstatsplot produces (they are already family-wise adjusted).
        * The ggpubr companion panel calls `ggpubr::stat_compare_means()` bare, so it always
          runs a nonparametric test regardless of Type of Statistic, and ignores equal
          variances, the p-adjustment and the confidence level. It also dies on variable names
          containing a space or parenthesis (bare strings where the main path uses rlang::sym).
        *The grouped (Split By) plot drops Title / X-Title / Y-Title and never calls
          .applyTheme, so the colourblind-safe palette is not applied there.
        * plotwidth / plotheight are not applied to either ggpubr panel; plot2's canvas is
          sized from factor levels that no longer carry data; with 2+ dependent variables the
          Split By height ignores the number of split levels.
        *`clearWith` for ggpubrPlot omits grvar even though grvar changes the rows analysed.
        * Listwise deletion across endpoints silently shrinks the sample for complete
          endpoints; the exclusion note does not say the deletion was joint.
        *Degenerate groups (n = 1, or all values identical) render a stats-free plot with no
          message; `dep = character(0)` errors unactionably on the programmatic path.
        * Assumption checking is skipped entirely for the bayes and robust types.
        * asSource() emits a stray blank line; a dead `messages = FALSE` is threaded through
          the multi-dependent-variable pmap.
      Full evidence, including each verifier's refutation attempt, is in the workflow journal:
      .../subagents/workflows/wf_573e7ee4-000/journal.jsonl
      Found during the jjbetweenstats release review, 2026-08-11.

- [ ] [module-wide] Non-finite values (Inf/-Inf) are mishandled differently in every analysis that meets them.
      Three release reviews on 2026-08-11/12 found the same root cause producing three different
      user-visible failures, because `is.na()` is TRUE for NaN but FALSE for Inf and
      `complete.cases()`/`jmvcore::naOmit()` follow `is.na()`:
        *hullplot   - Inf SURVIVED into the group statistics ("Inf +/- NaN") and made the
                       centroid distance infinite, flipping the copy-ready manuscript verdict to
                       "well-separated" for groups that completely overlap. FIXED (is.finite filter
                       + separate disclosure).
        * jjwithinstats - Inf first CRASHED the analysis (`if (NaN > 0)` in the skewness check ->
                       "missing value where TRUE/FALSE needed", no message), and once unblocked
                       reached the paired test and rendered "t(77) = NA, p = NA" beneath a panel
                       reassuring the user that all 78 subjects had been retained. FIXED.
        *jjbetweenstats - not reached in that review; unverified either way.
      The pattern to grep for is any filter written as `!is.na(x)` / `complete.cases()` on a
      numeric column that then feeds sd(), mean(), a test, or an `if (...)` comparison:
        grep -rn "complete.cases\|naOmit\|!is\.na(" R/*.b.R | wc -l   # ~200 call sites
      Worth one sweep rather than N local fixes. The correct idiom for a numeric column is
      `is.finite(x)`, with the non-finite count reported separately from ordinary missingness
      because it signals a data-entry or divide-by-zero problem rather than an absent observation.
      Found during the hullplot and jjwithinstats release reviews, 2026-08-12.

- [ ] **[CORRECTNESS/module-wide] `jmvcore::toNumeric()` is not a coercion function.**
      It only unwraps a jamovi/haven `values` attribute; a plain character or factor column
      falls straight through unchanged. So every `mydata[[v]] <- jmvcore::toNumeric(col)`
      "conversion" loop is a no-op for text columns, and every guard shaped like
      `all(is.na(jmvcore::toNumeric(col)))` is dead code that can never fire. Confirmed by
      reading the jmvcore source and by reproduction: `jjwithinstats` on character
      measurements died in `quantile()` with `non-numeric argument to binary operator`, a
      message naming neither the option nor the variable, raised from `.init()`.
      131 `R/*.b.R` files call `toNumeric`. In the jamovi GUI `permitted: [ numeric ]` keeps
      text columns out of the picker, so the exposure is limited to callers of the exported R
      wrappers (tests, `@examples`, `R CMD check --run-donttest`) — low severity, but it
      presents as a jmvcore bug and costs an afternoon each time. Correct idiom:
      `num <- jmvcore::toNumeric(col); if (!is.numeric(num)) num <- suppressWarnings(as.numeric(as.character(num)))`.
      Fixed in `R/jjwithinstats.b.R` only; worth one sweep across the rest.
      Found 2026-08-12 during the post-review audit pass.

- [ ] **[CRITICAL/module-wide] 3+-group parametric ggstatsplot subtitles render as NOTHING.**
      `logistf` (Imports, needed by the odds-ratio analysis) pulls in `formula.tools`, whose
      `as.character.formula` returns one deparsed string where base R returns
      `c("~","y","g")`. `stats::oneway.test` does `dp <- as.character(formula)` and rejects
      anything of length != 3 with "a two-sided formula is required", so **loading ClinicoPath
      breaks Welch's ANOVA for the whole R session**. ggstatsplot swallows the failure and
      returns `subtitle = NULL`: the user ticks "Statistical results in plot" and gets a figure
      with no statistics and no warning. Measured: `ggbetweenstats` 3 groups -> NULL subtitle;
      2 groups and `ggwithinstats` are unaffected.
      RESOLVED 2026-08-12. One shared internal helper, `withBaseFormulaChar()` in
      `R/ggstatsplot_utils.R` (`@noRd`, so no prepare()/document() needed), applied to
      `jjbetweenstats` (6 call sites), `jjdotplotstats` (4), `statsplot2` (2) and
      `jextractggstats` (1). Measured restorations: jjbetweenstats 3-group effect size now
      moves (eta2p 0.39 vs omega2p 0.37) and `varequal` now switches Welch F(2,77)=24.99 ->
      Fisher F(2,117)=24.65 - both were previously inert. `crosstable` has no such call site
      and `ihcheterogeneity` already routes around it with `aov()`; neither needed changing.
      The helper is registered in `_updateModules_config.yaml` for jjstatsplot and JamoviTest,
      and `check_shared_helper_distribution()` now fails the build if a shipped .b.R calls a
      helper whose file is not distributed.

      NOTE for whoever hits this next: the blast radius is NOT limited to ggstatsplot. Any
      loaded function calling `stats::oneway.test` inherits it - `tableone::CreateTableOne`
      with a `strata` argument returns p = NA instead of p < 0.001. `R/tableone.b.R` is safe
      only because it never passes `strata`.

- [ ] **[DESIGN/jjdotplotstats] "Dot Chart" draws a box-violin plot, duplicating jjbetweenstats.**
      `R/jjdotplotstats.b.R` calls `ggstatsplot::ggbetweenstats`, whose layers are measured as
      GeomPoint + GeomBoxplot + GeomViolin - not a dot chart. `jjbetweenstats` is titled
      "Box-Violin Plots to Compare Between Groups" and sits in the SAME `menuGroup` and
      `menuSubgroup`, so the module ships the same figure twice, one of them mislabelled.
      The `testvalue` / `testvalueline` / `centralityparameter` / `centralityk` options are
      leftovers from `ggstatsplot::ggdotplotstats`, which is what the name and title imply.
      Not swapped in this pass because it is a genuine product decision, not a defect:
      `ggdotplotstats` aggregates to ONE point per group and runs a one-sample t-test of those
      k means against `test.value` (verified: 120 raw rows -> 3 points), which for a 3-group
      biomarker comparison is a one-sample t-test on n = 3 - a statistical downgrade from the
      Welch ANOVA the analysis performs today. Decide: rename the analysis, or re-engine it and
      accept the different question it answers.
      Raised 2026-08-12 during the jjdotplotstats release review.

- [ ] **[MODERATE/jjdotplotstats] Pairwise comparisons are computed and drawn with no control.**
      The figure renders "Pairwise test: Games-Howell, Bars shown: significant, alpha = 0.05"
      with Holm adjustment, but unlike `jjbetweenstats` the analysis exposes no
      `pairwisecomparisons`, `pairwisedisplay` or `padjustmethod` option. The user cannot turn
      the multiple testing off or change the adjustment. Holm is a safe default, so this is a
      gap rather than a wrong number.

- [ ] **[MINOR/jjdotplotstats] Dead configuration.** `jamovi/jjdotplotstats.a.yaml` carries a
      large commented-out `clinicalpreset` option block, and `tests/testthat/test-jjdotplotstats-correctness.R`
      used to test it via `tryCatch(error = NULL)` so the test could only ever fail. Test now
      pins the real contract; the commented block should be deleted or finished.

- [ ] **[MODERATE/statsplot2] 45 pre-existing test failures, none from the shield.**
      Measured identical before and after the withBaseFormulaChar change (118 pass / 14 fail /
      31 err both ways), so they are untouched pre-existing debt: tests pass options the
      analysis does not have (`plotTitle`, `xlab`, `ylab`), reference a missing
      `statsplot2_repeated` fixture, and hit the `expect_s3_class(..., info=)` misuse that
      aborts a whole test_that block (the same bug that hid 94 assertions in jjdotplotstats).
      statsplot2 has never had a release review; worth one.
      Found 2026-08-12.

- [ ] **[MAJOR/jextractggstats] 35 of 43 assertions fail: the suite is red, not crashing.**
      Measured 2026-08-12 in a batch run: `pass=8 fail=31 err=4`. (An earlier note here claimed
      the suite segfaulted R - that was WRONG. Standalone runs produced 52 bytes of output and
      no tally because of how they were backgrounded, not because the interpreter died; the
      same file completes normally when run in-process with the other suites, and a direct
      call to the analysis runs fine.)
      The failures are almost certainly downstream of the `extract_stats(type = ...)` defect
      below - the analysis returns no extracted components, so nearly everything asserted
      about them fails. Fix that first, then re-measure before triaging what remains.
      jextractggstats is `menuGroup: JJStatsPlotD` (umbrella/dev only, absent from every
      submodule), so nothing ships on it today.

- [ ] **[CRITICAL/jextractggstats] The analysis extracts NOTHING: `extract_stats()` has no `type` argument.**
      `R/jextractggstats.b.R` calls it four times as
      `ggstatsplot::extract_stats(ggstats_result, type = "subtitle" | "caption" |
      "pairwise_comparisons" | "descriptive")` (lines 243, 251, 259, 267). In ggstatsplot
      1.0.0 the signature is `extract_stats(p)` - a single argument - so every call raises
      `unused argument (type = "subtitle")`. The surrounding tryCatch swallows it into
      `warning("Error extracting components: ...")`, so the analysis whose entire purpose is
      extracting ggstatsplot components silently produces none. Measured 2026-08-12:
      `names(formals(ggstatsplot::extract_stats))` is exactly `p`, and running the analysis
      emits `Error extracting components: unused argument (type = "subtitle")`.

      Fix: call it ONCE and index the returned named list, which already carries every piece -
      `s <- ggstatsplot::extract_stats(ggstats_result)` then `s$subtitle_data`,
      `s$caption_data`, `s$pairwise_comparisons_data`, `s$descriptive_data`
      (also available: `one_sample_data`, `tidy_data`, `glance_data`).
      Same family as the ggstatsplot 1.0.0 removals that made `effsize.type`/`var.equal`
      inert elsewhere - arguments absorbed by `...` or rejected outright after the API change.
      NOTE: the suite is currently 8 pass / 31 fail / 4 err (see the entry above), most of it
      plausibly caused by this very defect - so fixing this should be measurable as a large
      swing in that tally.
      PRE-EXISTING - unrelated to the withBaseFormulaChar shield added the same day.

- [ ] **[MAJOR/tests] Three test files are silently dead: they `library()` a package that does not exist.**
      The package is `ClinicoPath`; `ClinicoPathJamoviModule` is only the repository name.
      testthat treats an un-installed package at file scope as a SKIP, so the whole file
      reports as neither passed nor failed and looks green in any tally that counts
      failures. Found 2026-08-13 while release-reviewing jjbarstats, whose
      `tests/testthat/test-jjbarstats.R` had 15 test blocks that had never once executed;
      pointing it at `library(ClinicoPath)` turned it into 40 real passing assertions and
      exposed 4 blocks asserting that a `list()` constructor throws.

      Remaining files with the same line:
        - `tests/test-swimmerplot.R`
        - `tests/testthat/test-swimmerplot.R`
        - `tests/testthat/test-jjridges.R`

      Fix: change to `library(ClinicoPath)` and then TRIAGE what it exposes - expect the
      newly-live assertions to fail, since they have never run. Do not simply delete the
      failures. Detection: `grep -rn "ClinicoPathJamoviModule" tests/` should return nothing.

- [x] **[MODERATE/jjsegmentedtotalbar] Explicit "Value Variable counts cases" control.** DONE 2026-08-13.
      `show_statistical_tests` ran a chi-square on cells that are `sum(y_var)`, which is a
      contingency table only when `y_var` is a frequency. Integrality does NOT separate a count
      from a whole-number measurement — measured on random, association-free costs: chi2 = 277.5
      / p = 7.7e-59 in dollars, chi2 = 27750.5 / p = 0 for the SAME money in cents.

      Implemented as `y_is_count` (Bool, `default: false`) in `jjsegmentedtotalbar.a.yaml`,
      gating both the `.u.yaml` control (`enable: (y_is_count)` on `show_statistical_tests`) and
      `.performStatisticalTests()` in the backend. The permanent table footnote naming the
      unit-scaling failure mode was kept; the per-run nag was dropped now that the user affirms.
      NEEDS `jmvtools::prepare()` + `devtools::document()` — until then the option is absent from
      the compiled header and the analysis falls back to "test not run" via `.optionOr()`.

- [x] **[MAJOR/jjbarstats] jjpiestats subtitle swap ported.** DONE 2026-08-13.
      On a sparse 2x2 the plot subtitle reported an uncorrected Pearson chi-squared and the
      assumptions panel had to tell the reader to disregard it. `.exactSubtitle()` (ported from
      `R/jjpiestats.b.R`) now replaces it with Fisher's exact p, the odds ratio and its CI, and
      the panel text is conditional on whether the swap happened. Grouped (`grvar`) charts are a
      patchwork whose per-panel subtitles cannot be replaced, so that path keeps the disclosure
      route. The decision is per dependent variable, so a sparse and a well-powered variable can
      carry different subtitles in the same figure. No yaml change; no regeneration needed.

- [x] **[MAJOR/module-wide] `@import jmvcore` masked `base::format`.** DONE 2026-08-13.
      jmvcore exports its own `format(str, ..., context)` — a string-template interpolator that
      substitutes `{}` placeholders and returns its input untouched otherwise. `@import jmvcore`
      puts it ahead of `base::format` for the WHOLE package (not just the importing file), so
      every unqualified `format(x, digits = 3)` / `big.mark` / `nsmall` silently dropped its
      formatting argument.

      Symptoms: "Y Mean 19.8349757678086" in a clinical summary table; "Cost Analysis (Per 10000
      Patients)" instead of "10,000"; "0.829075514952931 unit increase" in copy-ready text.

      Fixed by qualifying the call sites — **97 sites across 20 files** — with `base::format()`,
      plus a local `.fmtNum()` helper in `linechart.b.R`. `@import jmvcore` was deliberately left
      alone: it is central to the module and the narrower fix is at the call site.
      Regression-guarded by "no source file calls a bare format() with base-format arguments" in
      `tests/testthat/test-linechart-release-review.R`, which scans `R/` on every run.
      Verified no behaviour regression: decisiongraph tests were 48/45/4/2 both before and after.

- [ ] **[MODERATE/module-wide] Statistics in `type: text` columns bypass jamovi's GUI number formatting.**
      Raised 2026-08-13. jamovi lets users set decimal places and p-value format in the results
      GUI, and it applies those to table columns declared `type: number` (with `format: zto,pvalue`
      for p-values). A statistic written into a `type: text` column is a plain string, so the
      user's GUI preference does not reach it and the backend must hard-code the rounding.

      This is *correct* for mixed parameter/value tables — e.g. the kappa power table in
      `agreement.b.R` puts "Cohen's kappa" and 0.412 in the same `value` column, so it cannot be
      `type: number`. But where a column holds only a statistic, converting it to `type: number`
      in the `.r.yaml` would hand formatting back to the GUI and let the hard-coded rounding go.

      Worth a pass per analysis; needs `prepare()` after each `.r.yaml` change. Start by finding
      text columns whose every value is numeric.

- [~] **[MAJOR/module-wide] `.rda` object names that differ from the file name — 31 of 70 fixed.**
      `data(<name>)` loads `data/<name>.rda` and creates whatever objects are inside it. When
      those differ, `data(foo)` succeeds and `foo` still does not exist, so every example,
      vignette or test that follows `data(foo)` with `foo` fails with "object 'foo' not found".

      **Fixed 2026-08-13: 31 files** — statsplot2's two, plus 29 more where the inner name was
      referenced NOWHERE in `R/`, `tests/` or `vignettes/` (so renaming could not break anything).
      28 of those 29 had their FILE name referenced, i.e. they were broken in use. The object was
      renamed in place — data untouched, no regeneration of RNG-based generators — and the
      `save()` calls in `data-raw/` were corrected (32 call sites, 13 files) so the next
      regeneration keeps the fix. Verified: no test regression. jiwillsurvive was 12/39 and
      nomogrammer 85/11/1 both before and after.

      **39 remain, and they must NOT be mass-renamed:**
        - 4 are legitimate multi-object bundles (`onesurvival_test_data` holds 6 datasets,
          `outcomeorganizer_test_data` 9, `outlierdetection_test_data` 9,
          `simon_makuch_examples` 4). Renaming does not apply; only worth changing if something
          references the FILE name as an object.
        - 35 have their INNER name in live use, so renaming breaks working code unless every
          reference is updated at the same time. Automated replacement is unsafe here because
          several inner names are extremely generic — `lung`, `breast`, `colorectal`,
          `summary_stats`, `edge_cases`, `minimal_data`, `histopathology` — and a blind
          text substitution across 1785 source files would corrupt unrelated code.
          These need per-dataset review: rename the object AND update its references together.

      Detection: load each `data/*.rda` into a fresh env and compare `load()`'s return value
      against the file stem.

## Module-wide: `visible: (!option)` in .r.yaml never works

jmvcore only treats a `visible:` string as an expression when it starts with `(`
followed by a letter. A leading `!` fails that routing check, so the string is
returned as-is and read as truthy - the result item is ALWAYS visible. Confirmed
on `jamovi/benford.r.yaml` (welcome panel stayed on screen, empty, once a
variable was selected) and fixed there by moving visibility into `.run()` via
`setVisible()` with `visible: false` in the yaml.

There is no working negation idiom in .r.yaml; every functioning `visible:` in
this module is a plain `(option)`. The remaining occurrences are silent - they
show an item that should be hidden, so nothing errors:

- jamovi/advancedtrials.r.yaml:131
- jamovi/agepyramid.r.yaml:11
- jamovi/aivalidation.r.yaml:95
- jamovi/consortdiagram.r.yaml:10
- jamovi/epidemiosurvival.r.yaml:140
- jamovi/explainableai.r.yaml:315
- jamovi/explainableai.r.yaml:342
- jamovi/factoranalysis.r.yaml:69
- jamovi/factoranalysis.r.yaml:74
- jamovi/factoranalysis.r.yaml:172
- jamovi/haralicktexture.r.yaml:116
- jamovi/haralicktexture.r.yaml:123
- jamovi/ihcheterogeneity.r.yaml:10
- jamovi/jjpubr.r.yaml:21
- jamovi/partialcorrelation.r.yaml:41
- jamovi/partialcorrelation.r.yaml:111
- jamovi/relativesurvival.r.yaml:133
- jamovi/relativesurvival.r.yaml:268
- jamovi/tidyplots.r.yaml:10

Fix pattern: set `visible: false` in the .r.yaml and drive it from the backend
with `self$results$<item>$setVisible(TRUE/FALSE)`.

## jmvcore::format underscored-placeholder sweep — DONE 2026-08-22

Swept all 10 candidate files. Real bugs found and fixed in dendrogram.b.R (6)
and advancedraincloud.b.R (8) — paired placeholder+argument renames, zero
residuals, suites confirm behavior-neutral. The other 8 files were false
alarms: every hit sits inside glue::glue(), which handles underscores fine.
Detection rule going forward: grep hits must be paired with a jmvcore::format
context check. Memory: reference_jmvcore_format_no_underscore_placeholders.md

NOTE (pre-existing, unrelated to the sweep — verified by baseline run without
the sweep edits): test-dendrogram.R FAIL 11/12, test-dendrogram-critical-fixes.R
FAIL 5 + ERROR 13, test-advancedraincloud.R FAIL 4. dendrogram especially needs
its own audit/fix pass.

## dendrogram + advancedraincloud pre-existing failures — DONE 2026-08-22

dendrogram: universal crash fixed (Output option `clustOutput` had no matching
.r.yaml results item) + deleteRows guards + warning->notice; 50/50 green.
advancedraincloud: stale snapshots accepted after diff review; 210/210 green.
raincloud sibling: 2 test ERRORs from bare format() masked by jmvcore::format
under load_all -> base::format; 110/110 green.

## diagnosticmeta fix pass (critical/integration/statistical/code-quality) — DONE 2026-08-22

All audit categories fixed; suite 266 pass / 0 fail / 0 error (was 206/1/3).
BREAKING_CHANGE: zero_cell_correction option keys renamed
`treatment_arm`->`zero_cells`, `empirical`->`reciprocal_n` (old names were
Sweeting-2004 terms for procedures the code does not implement).
Deferred (out of scope, this function):

- [ ] i18n wrap: diagnosticmeta.b.R still has ~1 `.()` call in 3300 lines;
      run /prepare-translation diagnosticmeta (catalog refresh + wrap tables,
      notes, notices, panels) as its own pass. Note: catalog.pot/en.po/tr.po
      still index the DELETED option keys (treatment_arm/empirical titles) and
      lack the renamed ones - the jmvtools::i18nUpdate refresh in that pass
      clears this.
- [ ] The interpretation/about onboarding panels are long static HTML: consider
      trimming to the house style used by newer analyses.
- [ ] jamovi GUI smoke test after `jmvtools::prepare()` (menuGroup currently
      OncoPathT for testing; restore to OncoPath after).

## ihcheterogeneity check pass (/check-function, standard) — DONE 2026-08-23

Suite 194 pass / 0 fail / 0 error (was 175 pass + 11 hidden ERRORs, incl. a
test file that never ran due to a nonexistent CSV). Fixed: spatial-plot CV
pooled between-patient spread (contradicted its own table); Kruskal-Wallis
pseudo-replication (now per-case means, pinned vs kruskal.test); duplicate
rows on data-edit re-runs (clear-first on 6 tables); reference+1-region design
un-blocked (classic biopsy-vs-resection agreement; ICC(2,1) pinned exact vs
psych); zero-row blank screen -> reject; silent-empty spatial tables -> notes;
power-without-reference silent no-op -> warning; hardcoded 15/30 CV bands ->
user threshold everywhere (plot lines included); false "adjusted for sampling
design effects" claim removed; Html setNote latent crash; theme-unsafe white
cards; stale .icc_consistency; dead renderer warning()s.
Follow-up fix pass 2026-08-23 (suite 209 pass / 0 fail / 0 error):

- [x] report_sentences + assumptions gated behind new Bool options
      showReportSentences / showAssumptions (default false); generation skipped
      when off.
- [x] BREAKING_CHANGE: analysis_type level 'bias' removed (merged into
      'reproducibility', retitled "Reproducibility & Bias Assessment") - the
      two were computationally identical.
- [x] sampling_strategy pruned from every clearWith except interpretation
      (it shapes prose only).
Review pass 2026-08-23 (suite 215 pass / 0 fail / 0 error; checktor clean,
lintr bug-set clean, all gates clean; 3-agent adversarial verification):
- [x] Key Findings CV + correlation grades were still on fixed constants
      (15/30, 0.80/0.60) - now on the user thresholds like every other panel;
      spatial table/plot bands likewise; cross-panel pin at thr 5/20/50.
- [x] Regions with <2 cases now listed in a spatial-table note; header text no
      longer says "simulated biopsy samples"; UI label/enable touches.
- [ ] i18n: 10 `.()` wraps in ~2550 lines - needs its own /prepare-translation
      pass (po catalogs also still index the removed 'bias' level title).
Review 2026-09-19 (/review-function, then "apply action items"): proportional-bias check
(HC3 slope on an error-free level, judged at the 5th/95th percentiles), root-mean-square
within-case CV, spatial_id "one row per case", release-gate %n$ false positive - done.
Follow-ups (not done; the OncoPath library audit forbids TODO comments in the .b.R):
- [ ] Image state: the full analysed matrix is saved in all three image states (3x in the
      .omv). Only biopsyplot draws every value; variabilityplot needs (case mean, CV) and
      spatialplot one row per compartment.
- [ ] Optional clinical cut-off option: judge the fitted difference and category concordance
      at the user's cut-offs (ER 1%/10%, Ki67 20%/30%) - where a pathologist acts.
- [ ] Regression-based limits of agreement when the slope is shown (Bland & Altman 1999 s3.2).
Release review 2026-09-19 (/release-review-function): the level check is now block-only everywhere and
regresses on the reference (other-regions level dropped: shared site effects made unbiased regions MATERIAL,
sparse regions shrank the check). Follow-ups:
- [ ] Design question: the 5th/95th-percentile rule leaves a small cluster of large low-end discrepancies
      (e.g. 4 ER-low cases reading +10 points) unjudged; a clinical cut-off option would cover it.
- [ ] Cosmetic: when the 5th and 95th percentiles of the level are equal (>90% ties), the impact cell prints
      the same point twice ("+0.0 at 100.0, +0.0 at 100.0").
- [ ] Known trade-off: with a reference noisier than the regions, the reference-level slope (regression to the
      mean) withholds "met" more often as n grows (a2_k1_repro.R: loss 27 pp at n = 90, 84 pp at n = 300).
      Conservative, documented in the table note; revisit only with replicate readings.
- [ ] Manual: reopen a saved 1.0.81 .omv with a Spatial Region ID in jamovi - the spatial plot recomputes the
      root-mean-square CV from its state while the saved table may keep the old plain mean until re-run.
- [ ] Sibling analyses (out of scope here): agreement (R/agreement.b.R:8078), digitalvalidation
      (R/digitalvalidation.b.R:214), pathologyagreement (R/pathologyagreement.b.R:434) regress the difference on
      the pair mean with OLS errors and call p < 0.05 "significant proportional bias"; methodcomparison
      (R/methodcomparison.b.R:582) uses a correlation; pathologyagreement:443 states the direction whatever the
      slope's sign. Same artefacts as found here (pair-mean regression to the mean, OLS under level-proportional
      error) - review each with /review-function.
- [ ] Restore menuGroup: OncoPath after GUI testing (currently OncoPathT).

## kappaSize family — filed from the kappaSizePower release review (2026-08-23)

- [ ] [statistics] `kappaSizeCI` still detects sparse cells by grepping kappaSize's marginal
      `props[i] * n < 5` warning (`kappaSizeFixedN` and `kappaSizePower` fixed 2026-08-23 with
      Cochran's rule on the `P0..Pn` agreement cells). Verify `CIBinary`'s `.CalcIT` the same
      way, then port `.gofCells()`; also check whether its CI search can walk outside the model
      the way `FixedN*` does (negative agreement-pattern probabilities). 0 `.()` wraps there too.
- [ ] [ui] `jamovi/js/kappasizeci.js` is a lowercase rename leftover that nothing binds; wire as
      `kappaSizeCI.events.js` like its two siblings, or delete.
- [ ] [tooling] `tools/ui_harness/render_ui.sh` cannot render any analysis that has an events
      file (`require is not defined` — the harness serves the compiled `.src.js` without
      bundling). `waterfall`, `agreement`, and all three kappaSize analyses fail identically;
      a data-free calculator without events (`evalue`) renders fine.

## kappaSizeFixedN release review (2026-08-23) - out-of-scope follow-ups

- [ ] **[docs]** `vignettes/function-reference.Rmd` links three `.omv` downloads under
      `master/data/` for kappaSizeFixedN (and the same pattern for kappaSizeCI /
      kappaSizePower), but only 7 `.omv` files are tracked in `data/` module-wide and none of
      them is a kappaSize file. Every one of those download links is dead. Either commit the
      `.omv` artefacts the data-raw scripts produce, or drop the links.
- [ ] **[data]** Two generators write the same three files: `data-raw/kappasizefixedn_test_data.R`
      (verified to reproduce the shipped `.rda` byte-for-byte after this pass) and
      `data-raw/create_kappasizefixedn_test_data.R` (671 lines, different content, same output
      filenames). Whichever runs last wins. Delete one, or rename its outputs.
- [ ] **[data]** `kappasizefixedn_*` are pure prose tables for an analysis with
      `requiresData: FALSE` - no jamovi user can feed them to kappaSizeFixedN. Decide whether
      they should ship at all.
- [ ] **[refs]** `jamovi/kappaSizePower.r.yaml` and `jamovi/kappaSizeCI.r.yaml` name Donner &
      Eliasziw / Rotondi & Donner in their Methodology notices but cite only `kappaSize`. Add
      `donnerEliasziwKappaGOF` and `rotondiDonnerKappaCI` (now in `jamovi/00refs.yaml`) to both.
- [ ] **[docs]** `inst/examples/kappasizepower_example.R` and `kappasizeci_example.R` were not
      reviewed in this pass; check them for the same "minimum detectable kappa" framing that
      `kappasizefixedn_example.R` carried.
- [ ] **[upstream]** `kappaSize`'s `print`/`summary` methods judge sparseness on the outcome
      MARGINALS (`props[i] * n < 5`), which for a binary outcome only tests `props[1]`. That
      line can therefore appear in the Analysis result pane while the module's Notes panel
      (Cochran's rule on the agreement-pattern cells) stays quiet, and vice versa. Consider
      one sentence in the Methodology note explaining the two checks differ.

## kappaSizeCI /check-function pass (2026-08-23) - out-of-scope follow-ups

- [ ] **[i18n]** `R/kappaSizeCI.b.R` has **0 `.()` wraps across 69 prose strings** and 0 entries
      in `jamovi/i18n/tr.po`, while `kappaSizeFixedN` is 32 wraps / 31 po entries and
      `kappaSizePower` 38 / 38. One of the three analyses in the same "Power Analysis by
      meddecide" submenu renders untranslated in a Turkish session. The in-file TODO at
      `R/kappaSizeCI.b.R:502` says "bootstrap jamovi/i18n/" but the catalogs already exist, so
      the note is stale - the actual route is `/prepare-translation kappasizeci`.
- [ ] **[refactor]** `.gofCells` now lives in THREE files (`kappaSizeCI.b.R`,
      `kappaSizeFixedN.b.R`, `kappaSizePower.b.R`). The CI and FixedN bodies are byte-identical;
      Power differs only in `2L` vs `2` and an argument name, and all three agree to 0 (exactly)
      across 100 configurations. They are private R6 methods so the `Collate:` shadowing hazard
      does not apply, but the same 12-line closed form must now be kept in sync by hand. A
      shared helper in `R/utils.R` is the obvious ask from a reviewer.
- [ ] **[cleanup]** `jamovi/kappaSizeCI.a.yaml` carries 40 lines of commented-out schema - an
      inert duplicate of the live `outcome` option plus a `.u.yaml` fragment. Harmless (YAML
      comments) but noise. `remove_placeholders` was off in the profile used.
- [ ] **[lint]** Add a repo-wide gate for a literal `%` in any `.a.yaml` `description:` block.
      It becomes `\%` in the `.h.R` and `\\%` in the `.Rd`, where the parser eats the rest of
      the line - 70 characters vanished from `?kappaSizeCI` this pass and neither
      `tools::checkRd()` nor `R CMD check` flags it.
      **The other live instance is now identified:** `jamovi/decisioncurve.a.yaml`, option
      `weightedAUC`, `description.R`. `man/decisioncurve.Rd` currently renders
      "...it moved from 0.309 to 0.163 as the range widened from 5-20\ alongside it. Curves..."
      - the `%` after "5-20" eats the rest of that source line mid-sentence. One-token fix
      (write "percent"), then `prepare()` + `document()`. `waterfall.a.yaml` also has `%` in two
      `description.jamovi` strings, but its `description.R` strings already say "percent", and
      only the `R` key reaches the `.Rd`, so waterfall is NOT affected.
- [ ] **[style]** `R/kappaSizeFixedN.b.R:106` still pastes `signif(sparse_min, 2)` straight into
      the sparse notice, so it inherits the scientific-notation-in-prose wart that kappaSizeCI
      just fixed with `.fmtCount()` ("below 0.01"). Port `.fmtCount` to FixedN and Power.

## decisioncurve — deferred from the 2026-08-24 release review

- [ ] **i18n**: 0 `.()` wraps (siblings kappaSizeFixedN/kappaSizePower have 32/37). ~110 call
      sites in a 2,819-line file; needs `/prepare-translation decisioncurve` plus a
      `catalog.pot` regeneration for the renamed column titles. No user-visible effect while
      `tr.po` is 0.7% filled.
- [ ] **`tests/testthat.R` is missing** module-wide while `tests/testthat/` holds 801 files, so
      `R CMD check` runs no testthat file for the whole package. Needs its own pass — adding the
      driver switches on 801 unexercised files at once.
- [ ] `.u.yaml` still uses cost-benefit framing that the backend text deliberately softened to
      "exploratory monetary payoff".
- [ ] "Show reference line labels" renders no Treat All label, and the "standard" plot style does
      not visually distinguish the reference lines.
- [ ] Clinical Impact and Resource Utilization describe the same row from two angles
      ("net interventions avoided" vs "% fewer treatments"); both titles are now accurate but a
      note tying them together would help.
- [ ] Decision Consequences shows observed counts beside per-1000 projections with no note.
- [ ] `tools/check_state_guards.py` and `tools/theme_safe_html.py` return "0 findings" for this
      file without their patterns ever matching it — verify they actually cover it.

## enhancedROC — deferred after release review (2026-08-25)

Confirmed defects left open, with the reason each was not fixed in that pass.

- [ ] **21 `addRow(rowKey=)` sites build rows in `.run()`** rather than `.init()`. The correct
      fix (`rows: (predictors)` in `jamovi/enhancedROC.r.yaml` + `setRow(rowKey = predictor)`)
      was written and reverted: it hard-errors (`rowKey 'm1' not found`) until
      `jmvtools::prepare()` regenerates `R/enhancedROC.h.R`. Reapply together with the
      regeneration. Six of the 23 sites are genuinely data-dependent and must stay as `addRow`
      (cutoffAnalysis x3, multiClassAUC x2, decisionImpactSummary).
- [ ] **`sensitivityThreshold` / `specificityThreshold` defaults** changed in `.a.yaml` from 0.8
      to 0 (and `min` 0.1 -> 0) so the Youden search is unconstrained out of the box. Inert until
      `prepare()`; the backend notice that discloses a binding constraint is already live.
- [ ] **"Confidence bands" is pathologically slow** — 9 x `pROC::ci.coords` inside
      `.plotROCCurve`'s `renderFun`, ~87 s for 2 predictors at n=5000, recomputed on every
      redraw and resize. Move the computation into `.run()` and pass it via `setState`.
- [ ] **20 options are disclosed as NOT YET IMPLEMENTED** and guarded, but the jamovi UI gives no
      hint before the user ticks one. Consider greying them or grouping them under an
      "Experimental" collapse.
- [ ] **Notices are outside the translation catalog** — 162 `.()` wraps exist in
      `R/enhancedROC.b.R` but none of the 44 `.addNotice()` sites uses one, so every notice, the
      glossary panel and all plot text are English-only.
- [ ] **`splineKnots` and `nntCalculation` are declared but never read.** `nntCalculation` now
      has `enable: (clinicalImpact)`; both still need either an implementation or removal.
- [ ] **`jamovi/0000.yaml` lists 10 analyses twice** (`enhancedROC`, `psychopdaROC`,
      `classification`, `precisionrecall`, `jjridges`, `ordinalmixedmodel`, `patientdashboard`,
      `populationhealth`, `samplingerror`, `statsplot2`). Generated file, module-wide — belongs
      in a `prepare()` / `_updateModules.R` pass, not a single-analysis fix.

---

# Skill Usage

| Skill | Example |
| --- | --- |
| `$add-r-code` | `$add-r-code add reproducible R output to tableone` |
| `$audit-module` | `$audit-module audit the entire ClinicoPath module` |
| `$check-function` | `$check-function validate enhancedROC with the release profile` |
| `$check-function-full` | `$check-function-full deeply audit enhancedROC without repairing it` |
| `$check-module` | `$check-module validate all analyses` |
| `$checkpoint` | `$checkpoint add cancellation checkpoints to survival` |
| `$create-function` | `$create-function create a diagnostic analysis named newroc` |
| `$document-function` | `$document-function document enhancedROC` |
| `$fix-function` | `$fix-function diagnose and repair enhancedROC` |
| `$fix-notices` | `$fix-notices improve notices in enhancedROC` |
| `$generate-test-data` | `$generate-test-data create diagnostic fixtures for enhancedROC` |
| `$jamovi-playbooks` | `$jamovi-playbooks choose the right workflow for fixing enhancedROC` |
| `$jamovify-function` | `$jamovify-function migrate enhancedROC to safer jmvcore helpers` |
| `$prepare-translation` | `$prepare-translation prepare enhancedROC for Turkish` |
| `$release-review-function` | `$release-review-function review and repair enhancedROC for release` |
| `$review-article-stats` | `$review-article-stats review the statistics in this attached paper` |
| `$review-function` | `$review-function review enhancedROC without making changes` |
| `$security-audit-function` | `$security-audit-function audit enhancedROC for code injection and XSS` |
| `$social-media-promo` | `$social-media-promo write a LinkedIn post about enhancedROC` |
| `$update-refs` | `$update-refs synchronize references for enhancedROC` |

## enhancedROC / psychopdaROC concordance — open decision (2026-08-25)

The two ROC analyses now agree on every shared estimator. One default divergence is left open
BY DESIGN, because closing it either way changes a statistical default:

- [ ] **Direction at shipped defaults.** enhancedROC defaults to `direction: auto` and detects
      the orientation from the data; psychopdaROC offers only `>=` / `<=` and defaults to `>=`.
      On a marker where LOWER values indicate disease, at defaults, they report AUC 0.825 and
      0.175 for the same data. Both warn, and both warnings are good.
      Closing it requires a choice:
        (a) add `auto` to psychopdaROC and default to it — matches enhancedROC, but inherits the
            upward AUC bias of reading direction from the same data used for the estimate
            (a null marker at n=20 reports a mean AUC of about 0.59), OR
        (b) drop `auto` as enhancedROC's default — statistically cleaner, but changes behaviour
            for every existing enhancedROC user.
      The reviewer argued (b) is the better statistics and (a) is the better ergonomics. Not
      changed unilaterally: this is a clinical-defaults decision, not a defect.
      Implementation note for (a): `direction` is read at 18 sites in R/psychopdaROC.b.R and
      `R/utils.R:167` hard-stops on anything but `>=`/`<=`, so `auto` must be resolved ONCE into
      a private field early in `.run()` and every site switched to read that. Needs prepare().

## [ui-schema] 9 dead `enable:` expressions -- controls permanently enabled (2026-08-28)

Found while fixing `decisioncombine` I2. jamovi's client treats a value as a data binding
ONLY if it starts with `(` AND ends with `)` (`isValueDataBound`: `t.startsWith("(") &&
t.endsWith(")")`). A paren-less value is stored as a literal string, and controls disable
only on strict `=== false`, so the control is **permanently enabled** -- silently, with no
compiler error and no console warning.

Fix = wrap each in parentheses (note `(!x)` is correct, `!(x)` is not):

- [ ] `jamovi/advancedbarplot.u.yaml`   `stat_method`         `add_statistics` -> `(add_statistics)`
- [ ] `jamovi/advancedbarplot.u.yaml`   `value_format`        `show_values` -> `(show_values)`
- [x] `jamovi/advancedraincloud.u.yaml` `mcid_value`          `show_mcid` -> `(show_mcid)`
- [x] `jamovi/advancedraincloud.u.yaml` `effect_size_type`    `show_effect_size` -> `(show_effect_size)`
- [x] `jamovi/advancedraincloud.u.yaml` `baseline_group`      `show_change_scores` -> `(show_change_scores)`
- [x] `jamovi/advancedraincloud.u.yaml` `responder_threshold` `show_change_scores` -> `(show_change_scores)`
- [x] `jamovi/advancedraincloud.u.yaml` `cv_band_1`           `show_cv_bands` -> `(show_cv_bands)`
- [x] `jamovi/advancedraincloud.u.yaml` `cv_band_2`           `show_cv_bands` -> `(show_cv_bands)`
- [ ] `jamovi/clinicalalerts.u.yaml`    `custom_thresholds`   `!use_clinical_defaults` -> `(!use_clinical_defaults)`

Gate to add: the python walk in the audit transcript, or extend
`tools/check_uyaml_duplicate_names.py`.

## [docs] `jamovi_u_yaml_guide.md` teaches the broken paren-less `enable:` form (2026-08-28)

- [ ] `vignettes/jamovi_u_yaml_guide.md` lines ~204, 252, 268, 284, 302, 373, 562, 717, 883, 888
      show `enable: performBootstrap` (no parens), which never binds. Fix the examples and
      add two rules to the "Two schema traps" section (~line 413):
      1. the whole expression must be wrapped in outer parens (`isValueDataBound`);
      2. there is NO operator precedence -- operands fold strictly left-to-right, so
         `(a || b && c)` is `((a || b) && c)`. Parenthesize inner groups.
      Distinct from the R-side `.r.yaml visible:` routing trap -- different parser.

## [i18n] jmvtools::i18nUpdate() is incremental, not a full rewrite (2026-08-28)

- [ ] Record in `vignettes/` that `jmvtools::i18nUpdate()` touched only 77 lines per catalog
      and preserved all 193 tr.po translations. Prior guidance assumed it rewrites all
      ~28k entries, which discouraged running it; it is safe to run after adding msgids.

## [schema] 19 phantom analyses registered in jamovi/0000.yaml with no .a.yaml source (2026-08-28)

Found during the `decisioncombine` release review. `jamovi/0000.yaml` registers 420 analyses;
19 have no `jamovi/<name>.a.yaml` at all. `0000.yaml` is GENERATED, so the fix is a
regeneration (`jmvtools::prepare()`), not a hand edit -- but note prepare() appears to add
without removing, so the stale blocks may need deletion at the source before regenerating.

Why it matters beyond tidiness: each phantom's `description:` is still extracted into
`catalog.pot` / `en.po` / `tr.po`, so translators are asked to translate text for analyses
that do not exist. In `decisioncombine1`'s case the stale description promises
"state-of-the-art statistical methods" and "Provides actionable recommendations" -- language
the live analysis deliberately removed in favour of "descriptive ... not a clinical guide".
A menu entry or a translated string making that promise is a clinical-safety wording problem,
not just noise.

- [ ] ggoncoplot, jconsort, jflowchart, ggflowchart, datecorrection, jjstreamgraph,
      jjriverplot, jjsankeyfier, enhancednonparametric, flexiblebaseline, chisqposttestaddon,
      flexparametricadv, principalcox, flexparametricadvanced, powersurvival, powercomprisk,
      survivalPowerComprehensive, decisioncombine1, stagemigration1
- [ ] Gate: assert every `analyses:` entry in 0000.yaml has a matching `.a.yaml`.

## [i18n] decisioncombine Turkish translation is 2/206 and mixes languages in one table header (2026-08-28)

- [ ] Only "Specificity"->"Ozgulluk" and "Accuracy"->"Dogruluk" are translated, both inherited
      from other analyses. They sit in the SAME combinationTable header row as 15 untranslated
      siblings, so a Turkish user sees a half-Turkish header. Translate the whole
      `.metricLabel` family (R/decisioncombine.b.R:126-136) as one atomic unit, or none of it.
- [ ] `i18n-plans/decisioncombine-tr-translation-plan.md` tables 53-64 and 71-86: 8 of 24
      "English source" rows are not msgids anywhere in the catalog and 4 more belong to other
      analyses. Regenerate the tables mechanically from the 206 catalog entries whose `#:`
      refs contain decisioncombine.

## [release-review] Out-of-scope findings from the `survival` release review (2026-09-02)

### [bug] `visible: ((...)` never routes through jmvcore's binding parser — 7 sites outside `survival`

`jmvcore::Options$eval()` routes a `visible:` expression only when it matches
`^\([\$A-Za-z].*\)$`. An expression starting with `((` fails that regex, falls through to
`jmvcore::format()`, and comes back as the RAW STRING; `ResultsElement$.update()` then sets
`visibleValue <- (length(vis) > 0)` — i.e. **always visible**, silently. Verified empirically
against jmvcore. Rewrite each as `(<scalarOption> && (<parenthesised group>))`.

- [ ] `jamovi/multisurvival.r.yaml:1857,1863` — `((ac || hr) && showExplanations)`
- [ ] `jamovi/nonparametric.r.yaml:456,472,511`
- [ ] `jamovi/survivalcont.r.yaml:1048,1054` — starts with `(((`
- [ ] Add a gate: fail on `grep -n "visible: *((" jamovi/*.r.yaml`. The 2026-08-14 sweep fixed
      the leading-`!` variant of this same routing bug but not the leading-`((` variant.

### [bug] `survminer::ggsurvplot(..., facet.by=)` is broken with the installed ggplot2

`surv_summary()` returns only a combined `strata` column, so ggplot2's `combine_vars()` aborts
with "At least one layer must contain all faceting variables" — at PRINT time, inside the
device, so the renderer still returns TRUE and jamovi draws a blank white panel. Fixed in
`R/survival.b.R:.plotAgeStratifiedKM` by drawing the facets from `survfit()` directly.

- [ ] Sweep for other `facet.by` uses: `grep -rn "facet.by" R/*.b.R` and confirm each still
      produces a non-blank image (render to PNG and check the file size, not the return value).

### [robustness] survival: minor items deliberately left alone

- [ ] `R/survival.b.R` `.calculateCalibration()`: `bh_at_time` picks the baseline hazard at the
      NEAREST `basehaz` time to the calibration horizon. The step function should be evaluated
      at the largest time <= the horizon; the nearest-neighbour lookup can read a value from
      just after it.
- [ ] `R/survival.b.R` `.calculateRMST()` uses a hard-coded `1.96`; prefer `stats::qnorm(0.975)`.
- [ ] `personTimeTable` mixes three kinds of row (overall / per-group / per-interval) in one
      `interval` column with no type column, so the person-time column is not additive down the
      table. Add a "Scope" column or split into two tables.
- [ ] `jamovi/survival.u.yaml`: `bootstrapValN` and `rate_multiplier` have no `enable:` while
      their siblings (`seed`, `time_intervals`) do.

## [check-function] singlearm follow-ups (2026-09-02)

### [i18n] one new untranslated string

- [ ] `jamovi/i18n/tr.po`: `msgid "Survival time from dates"` (singlearm's `tint`
      checkbox label) has an empty `msgstr`. It replaced the inherited `.a.yaml` title
      "Using dates to calculate survival time", which the gate rejects as action-phrased.

### [ui] the same action-phrased title still ships in three sibling analyses

- [ ] `survival`, `survivalcont` and `multisurvival` still inherit
      `tint: title: 'Using dates to calculate survival time'` from their `.a.yaml`.
      singlearm was fixed with a `.u.yaml` `label:` override so the shared `.a.yaml`
      title and its existing Turkish translation stayed intact. Do all four together —
      either add the same override to each, or rename the `.a.yaml` title once and
      retranslate. Do not fix them one at a time.

### [gate] `tools/theme_safe_html.py` cannot see concatenated styles

- [ ] The tool reported singlearm CLEAN while `.singlearmNoticeHTML()` set an opaque
      pastel `background-color` on every notice, because the style was assembled with
      `paste0("<div style='background-color: ", style$bg, ...)` and the regex only
      matches a literal hex in the source line. Teach it to flag a `background-color:`
      whose value is an R variable, or at least to report the file for manual review.

## [i18n] singlearm: 65 newly translatable strings await Turkish (2026-09-02)

`/fix-function singlearm --apply` wrapped the whole notice layer in `.()`, so
`jmvtools::i18nUpdate()` harvested 65 new msgids into `catalog.pot` / `en.po` / `tr.po`,
all with an empty Turkish `msgstr`. singlearm now has 329 catalog entries with 16
translated (5%).

- [ ] Translate the 65 new singlearm entries in `jamovi/i18n/tr.po`. Prioritise the
      validation/refusal messages a clinician actually hits: plot-axis and cutpoint
      errors, the date-parsing family, the zero/negative/implausible follow-up checks,
      and the competing-risk median refusal.
- [ ] Two message sources remain untranslated on purpose and are NOT in this count:
      `res$error` from `survival_utils.R::.defineEventIndicator()` (shared by five
      analyses — needs one module-wide pass), and `data_quality$warnings[i]`, whose
      producer `.assessDataQuality()` always returns `character()`. That loop in
      `.run()` is dead code; delete it rather than translating it.

## [process] `.a.yaml version:` is a DERIVED field in this repo (2026-09-02)

`_updateModules.R:514 update_yaml_a_files()` rewrites every analysis `.a.yaml`
`version:` to the first three components of the package version
(`DESCRIPTION 1.0.8.06` -> `version: '1.0.8'`). Per-analysis bumps are therefore
overwritten on the next module update, which is why three separate bumps of
`singlearm`/`survival` (1.0.9, 1.0.10, 1.0.11) all reverted.

- [ ] The release-review gate says "bump `.a.yaml` version whenever the analysis
      changes materially". That is unachievable while the field is synced from
      `DESCRIPTION`. Decide which is authoritative and say so in `CLAUDE.md`:
      either stop syncing `.a.yaml` versions and bump them per analysis, or keep
      the sync and drop the per-analysis-version expectation from the gate.
      Right now 30 analyses share `1.0.8` and cannot be told apart by version.

## multisurvival — /review-function 2026-09-02, fixes applied by /fix-function --apply the same day

Runtime-confirmed bugs (one-line fixes, none applied):

- [x] [BUG] `R/multisurvival.b.R:5087` `.plotRiskGroups` competing-risk branch references undefined `cif_df` (data frame is `cif`) -> "object 'cif_df' not found" whenever risk groups are plotted on a Fine-Gray model. Fix: `max(cif$time, na.rm = TRUE)`.
- [x] [BUG] `R/multisurvival.b.R:3517` `.nomogram` `rms::datadist(mydata[, var_names])` drops to a bare vector for ONE predictor -> nomogram silently blank ("variable x does not have limits defined by datadist"). Fix: `drop = FALSE`.
- [x] [BUG] `R/multisurvival.b.R:2838` `.personTimeAnalysis` uses the option label (`Sex`) to index janitor-cleaned cleanData (`sex`) -> per-group person-time rows never appear for capitalised/spaced names. Fix: index with `cleaneddata$myexplanatory_labelled[1]`, keep the option value for the label.
- [x] [BUG] `R/multisurvival.b.R:4388,5816` `.plot3`/`.plot_adj` call `private$.isCompetingRisk()` without `plotData`; after an .omv reopen a Censored/Event/Competing hand-off is drawn as an ordinary Cox forest / "Adjusted survival". Fix: `private$.isCompetingRisk(plotData)`.
- [x] [BUG] `R/multisurvival.b.R:3705` `.plot_nomogram` reads only `private$.nom_object` (never `image$state`) -> blank nomogram after .omv reopen. Fix: `setState()` the nomogram in `.run()` and read state first.
- [x] [TEST] add regression tests using a CAPITALISED variable name (person-time group rows), a single-predictor nomogram, and Fine-Gray + plotRiskGroups render.

Clinical/statistical text:

- [x] `survMetricsTable` prints "Good/Acceptable/Limited discrimination" cut-offs while the glossary says there are no universal C-index cut-offs; drop the verdict words or align them.
- [x] `.plot_adj` competing-risk branch ignores `byplot` (standard branch honours it).
- [x] `.todo` welcome text says survival time must be "in months" and cites ggstatsplot (no longer used); `analysistype` description omits `dfs`; roxygen class doc claims ML / frailty / spline / decision-tree features that do not exist.
- [ ] Pre-fit and post-fit EPV notices plus the validation "low events" notice overlap (3 notices for one problem on small data); consolidate.
- [x] `.getData()` rejects with an HTML `<div>` message (unique in the module) — verify jamovi renders it, else use plain text.
- [x] finalfit header cell literally reads "Dependent: Surv(mytime, myoutcome)"; relabel with the user's variable names.

i18n / theme / hygiene:

- [ ] 202/209 `.()` strings untranslated in tr.po; `.todo` and all seven "Understanding ..." panels plus `.populateInteractionTables` prose are outside `.()` entirely; 2 `.()` strings carry a leading space, 1 contains `\n`, several are paste0-glued fragments ("with", "out of").
- [ ] dark hex heading colours (#856404, #0056b3, #1976D2, #34495e ...) on translucent tints in ~40 style attrs -> low contrast in dark theme; add `color: inherit`.
- [x] `timetypedata` is in NO clearWith; `timetypeoutput` missing from survMetricsTable/nomogram_display/cox_phTable/riskScoreTable etc. (113 entries added). Still open: `plot_adj` clearWith lists options the renderer never reads.
- [ ] dead code: `.formatErrorMessage`, `.sanitizeStringInput`, `.processDataInChunks`, `.competingRiskCumInc`, `.createHRTable`, `.restoreOriginalNamesInMultiSurvivalTable`, `.assessClinicalSignificance`, DEFAULT_* tree/ML constants, ~300 lines of commented-out methods (5681-5725, 5984-6105, 6505-6758, 7866-7921); `n_complete` unused (`:138`, `:2410`).
- [ ] `R/multisurvival-metrics.R:48` hardcoded bootstrap `seed = 1234` (withr::local_seed) with no user-facing option.
- [x] `warning()` at `:7860` reports a failed clinical summary only to the R console; use a notice. Also: nomogram risk-axis ticks are now adaptive (fixed 0.1-0.9 grid crashed plot.nomogram for a null single predictor) and the draw is guarded.
- [ ] `.init()` hides/restores ~30 items that already carry declarative `visible:` expressions (library-review anti-pattern).
- [x] .u.yaml/.a.yaml labels: `medianline` titled "medianline", `risktable` "Risktable", "Plot risk group survival", "Using dates to calculate survival time"; many Title Case control titles.
- [ ] menuGroup is currently `SurvivalT` (JamoviTest routing for this review); move back to `Survival` after testing.

## multisurvival — implement review recommendations (2026-09-02)

Phase 1 (behaviour + hygiene), each slice verified with parse + full multisurvival tests:

- [x] Delete dead helpers (.formatErrorMessage, .sanitizeStringInput, .processDataInChunks, .competingRiskCumInc, .createHRTable, .restoreOriginalNamesInMultiSurvivalTable, .assessClinicalSignificance, uncalled .addExplanations/.setExplanationContent), unused constants, commented-out method blocks.
- [x] Dark theme: `color: #hex` text on translucent tints -> `color: inherit` (keep borders).
- [x] `seed` option (Integer, default 1234) wired to the optimism bootstrap.
- [x] Consolidate small-sample notices into one post-fit EPV notice; keep the data-validation note.
- [x] Timepoints beyond observed follow-up -> info (not warning); invalid entries stay warnings.
- [x] Nomogram: one risk axis per valid `cutp` timepoint; scoring guide parses every "Total Points" block and drops the hardcoded 12-month header; summary names all timepoints with the unit.
- [x] `.init()`: drop imperative setVisible duplicates; add input-validity guards to renderers; fix survival-plots explanation visible expr to include km.
- [x] `plot_adj` clearWith: drop 4 unused entries; add timetypedata to todo/risk_score_analysis(2)/adjustedSurvTableSummary/adjustedMedianSummary.
- [x] Verify: visibility snapshot diff vs baseline; prepare(); scenarios.
Phase 2 (i18n):
- [x] Wrap remaining user-facing strings in `.()` (welcome, glossary, assumptions, explanation panels, interaction explanation, nomogram guide, narrative summaries); fix leading-space and `\n` strings; no paste0 fragments.
- [x] `jmvtools::i18nUpdate("en")`/("tr"), refresh catalog.pot, fill Turkish msgstr for multisurvival strings; validate placeholders. (725 strings translated; only the 4 literal defaults/package names left untranslated on purpose.)

## multisurvival — /release-review-function 2026-09-02 (after the review/fix passes above)

Verified independently (scratchpad scripts, not committed): finalfit and adjusted-Cox HR/CI strings equal `survival::coxph` (qnorm(0.975)); standardised adjusted-survival table equals manual g-computation via `survfit(newdata)` at every tabulated timepoint (<6e-4); optimism-corrected C-index reproducible with `seed` and equal to a hand-written Harrell bootstrap (apparent to 1e-8, optimism to 1e-6); landmark HRs equal coxph on the manually filtered/shifted data; DFS/OS/cause/compete event counts match the four-bucket coding; person-time overall and per-group rows equal hand sums; nomogram risk axis `1 - s0^exp(lp)` equals `survfit(cph, newdata)` to 1e-8.

Fixed in this pass:

- [x] `.run` completion notice: reverse-KM median follow-up counted competing events as censoring events in competing-risk mode (understated follow-up). Now only the `Censored` level is the reverse-KM event.
- [x] `endplot` (default 60) silently truncated KM/adjusted curves when follow-up is longer (day-scale data cut at day 60). Info notice "Plot horizon shorter than follow-up" when `km || ac` and `endplot < max(mytime)`.
- [x] `.a.yaml` `version:` 1.0.8 -> 1.0.9 (material changes since a665bbb17: seed option, dfs, notice consolidation, nomogram axes). Needs `jmvtools::prepare()` + `devtools::document()`.
- [x] Regression tests appended to `tests/testthat/test-multisurvival-release-review.R` (reverse-KM competing censoring; plot-horizon notice present/absent).

Still open (not blocking release):

- [ ] `.plot`/`.plot3`/`.plotKM` grid.text fallback messages (~10) are outside `.()`; new notice strings above need `jmvtools::i18nUpdate("en"/"tr")`.
- [ ] `.a.yaml` R `usage:` block is fully commented out, so `man/multisurvival.Rd` ships no example.
- [ ] `sty` still lists a commented-out ggstatsplot style (`t2`) and `.r.yaml` carries `# visible: (sty:t2)`; harmless.
- [ ] Landmark keeps events at exactly the landmark time (`mytime >= landmark`, time 0 after shift); matches the Zabor tutorial, documented here only.

## OncoPath release preparation (2026-09-02, from docs/audit/MODULE_AUDIT_REPORT_20260902-2017.md)

- [x] waterfall: person-time column titles; bootstrap gate on evaluable n; disclaimer STRONG_WARNING; missing-inputs ERROR; multiplicity note; warning()/message() -> notices/caption; i18n leaks + fragments; a.yaml sentence-case titles; events.js timeVar override removed; showResponseDuration moved to Clinical Reporting box
- [x] diagnosticmeta: NA column guard; funnel explanation; notices (missing inputs, zero cells under none, bivariate failure, Deeks k, AUC thresholds); I2 from metafor; dead %||%; r.yaml clearWith + dead schema; a.yaml titles; geom_errorbarh -> geom_errorbar(orientation="y"); i18n pass (197 strings)
- [x] swimmerplot: fast-path as.character; head() instead of 1:min; debug_mode; censorVar description; clearWith; multiplicity note; warning() sites; raw-mode INFO; i18n; Export titles; wizard comment
- [x] ihcheterogeneity: notices element + helpers; n<10 / ICC-not-estimable STRONG_WARNING; Levene wording; p=0 -> NA; Spearman inflation all rows; consistent observed r; psych_missing target; reject() .(); htmlEscape notes; interpretation clearWith; titles; tr.po 3 strings; i18n pass (264 strings)
- [x] dark hard-coded text colours -> inherit (waterfall 10, ihc 10, swimmer 4)
- [x] jmvtools::prepare() (0.7 min) + jmvtools::i18nUpdate(); devtools::document() run at the end
- [x] Verify: all four release-review test files pass in the sourced harness (waterfall 111, swimmerplot 100, ihcheterogeneity 65, diagnosticmeta 65 expectations)
- [x] Routed the 4 analyses back to menuGroup: OncoPath
- [ ] USER: run `Rscript _updateModules.R` to push the fixed sources to ../OncoPath, then build/install and smoke-test the four analyses in jamovi
- [ ] Not done (content work): fill the Turkish msgstr for the ~900 new msgids in jamovi/i18n/tr.po
- [ ] Left as is (cosmetic): three vestigial bare `{ }` blocks in diagnosticmeta; `magrittr` in OncoPath Imports (pipes come through dplyr)

### Working notes

- `jmvtools::prepare(".")` took 0.7 min today (memory said 20-25 min); document() timing in scratchpad/document.log
- Harness for tests without an installed package: source R/utils.R + <fn>.h.R + <fn>.b.R, gsub("ClinicoPath:::?", "") in the test file, setwd("tests/testthat") for relative data/yaml paths

## meddecide release review (2026-09-02: /check-module meddecide, agreement, decisioncurve, lassologistic)

- [x] check-module meddecide: 12/12 production analyses complete, parse, byte-identical to ../meddecide; findings filed below
- [x] agreement: cor() failure no longer replaced by an all-zero matrix in case clustering (surfaces via table note); undefined pair correlations counted in a note; warning() in Krippendorff handler removed; 2 regression tests
- [x] decisioncurve: NA ribbon rows filtered (rule curve); modelNames NULL guard; clinical rule bootstrapped like models; simultaneous sup-t band (Mandel & Betensky 2008) computed alongside pointwise, new `ciBand` option selects which is drawn; full i18n pass (2 -> 236 `.()`); release-review test file with dcurves as reference (33 expectations)
- [x] lassologistic: deleteRows() reset for all 10 tables (rows doubled on option toggles); intercept row on original scale; bootstrap replicates use the same stratified/capped fold rule as the main fit; coefficients read off the CV path (no single-lambda refit); precision NA when undefined; entities -> \u{}; importance uses the ZERO_TOL rule + truncation note; variables-vs-terms wording; model-comparison refit failures noted; pROC::plot.roc() explicit; "Sullivan" renamed Max-scaled (key `sullivan` -> `maxscaled`, column `points_sullivan` -> `points_maxscaled`) BREAKING for saved .omv; release-review test file (7 tests, glmnet/pROC reference)
- [ ] USER: `Rscript -e 'Sys.unsetenv("ELECTRON_RUN_AS_NODE"); jmvtools::prepare()'` then `devtools::document()` — decisioncurve `ciBand` option, lassologistic `maxscaled` key/column and MandelBetensky2008 ref are source-only until then; then `jmvtools::i18nUpdate("en"); i18nUpdate("tr")` for the 234 new decisioncurve msgids
- [ ] USER: decide menuGroup routing (agreement/decisioncurve were moved back to `meddecide` during the session); lassologistic left at `meddecide`
- [ ] kappaSizeCI/FixedN/Power: umbrella says `PowerT #meddecide`, ../meddecide ships stale `Power #meddecide` copies — finish testing and re-route, or prune from the submodule before release
- [x] enhancedROC: `splineCalibration`/`splineKnots` implemented (natural cubic spline of logit(p), knots-1 df; curve on the calibration plot; ICI/E50/E90/Emax columns in the calibration summary, Austin & Steyerberg 2019); knots box moved next to its checkbox and gated
- [ ] enhancedROC: the other 12 "NOT YET IMPLEMENTED" toggles (Harrell/Uno C, dynamic AUCs, competing risks, E/O ratio, Nam-D'Agostino, GND, calibration belt/density, optimism correction, external validation, decision impact, NB regression, model updating, transportability, bootstrap pAUC/cutoff CIs) still ship as live controls
- [ ] modelval.b.R:454, predmodel.b.R:433, clinicalnomograms.b.R:868: bare `plot(roc_obj)` is masked by spatstat.explore's plot.roc in the umbrella -> `pROC::plot.roc()`
- [ ] agreement: ~20 remaining `error = function(e) NULL` handlers skip rows silently (honest but silent); review case by case
- [ ] test-decisioncurve.R and test-decisioncurve-comparison.R skip entirely under plain Rscript (`skip_on_cran()`); run with `NOT_CRAN=true`

### Working notes

- jmvcore `.()` truncates any string at a space followed by `[` (translator msgctxt rule) — see memory `reference_jmvcore_translate_bracket_context_truncation`
- `devtools::load_all()` + one test file took ~20 min per run in this session

- [ ] vignettes: 14 generated `explorationt-*-comprehensive.Rmd` files carry the JamoviTest `T` routing suffix as their domain prefix, which no `domain_mapping` entry recognises, so none is distributed to a submodule. Rename to the `clinicopath-descriptives-` domain (filed 2026-09-04 from /check-function-full vartree).

## venn check (2026-09-04: /check-function venn --profile=standard)

- [x] `summary` table doubled on every re-run: `rows: 0` + `addRow()` with no `deleteRows()`, and the top-level `clearWith` covers the variables and plot options but none of the panel toggles (`showGlossary`, `clinicalSummary`, `showSetCalculations`, `showMembershipTable`, `explanatory`, ...). Ticking any of those re-entered `.run()` against the retained rows. Measured: 3 variables -> 3/6/9 rows over three `$run()` calls, then `summary$asDF` died with `duplicate 'row.names'`. Fixed with one `deleteRows()` in the reset block at the top of `.run()` (covers the early returns too); regression test in `test-venn-release-review.R`.
- [x] four HTML headings carried hardcoded hex text colours that fail WCAG in one theme or the other (`#6f42c1` 2.17:1 on dark, `#27ae60` 2.87:1 and `#e67e22` 2.85:1 on light) -> `color: inherit`, matching the rest of the file. Note `tools/theme_safe_html.py` does NOT catch this class (it only looks for an opaque `background-color` with no `color:`); grep `color: *#` yourself.
- [x] `menuGroup: Exploration` -> `ExplorationT` (JamoviTest routing per CLAUDE.md). USER: move it back after testing.
- [x] WON'T DO - `summary` rows are option-determined and the library audits flagged them for `.init()`, but three tests assert the table stays EMPTY when validation fails, and that is the correct UX: a red validation error above a table of named rows with blank counts reads as a half-finished analysis. `deleteRows()` in the reset block gives the same protection against row accumulation without that cost. Revisit only if the empty-on-failure behaviour is itself reconsidered.
- [x] an explicit `<NA>` factor level (`addNA()`, `factor(exclude = NULL)`) was counted as a NEGATIVE, not as missing. Correction to the note filed in the first pass: the comparison does not return `NA` — `Ops.factor` compares level CODES, so `f == var1true` is plain `FALSE` for the NA-level case, `is.na()` is `FALSE` so `naOmit()` keeps the row, and the case inflated `falseCount` and the denominator of every percentage while the CASE EXCLUSION warning stayed silent. Measured on 5 cases with 2 NA-level: variable A reported 3/5 = 60% positive, actually 3/3 = 100% with 2 excluded. Fixed by re-levelling factors without the NA level before `naOmit()`, so the existing exclusion warning discloses them; regression test in `test-venn-release-review.R`. Reachable through the R API; jamovi's own UI does not create `<NA>` levels.
- [x] optional variables 3-7 skipped the "contains only missing values" check that `var1`/`var2` get (`.validateVariables`); an all-NA optional variable errored with `Available levels:` and an empty list instead of naming the real problem. Same branch added for 3-7; the stale `- allow skipping if all NA` comment above the loop (which said the opposite of what the code did) removed. Regression test added.
- [x] `membershipTable` was populated (up to 500 `addRow()` calls) even when hidden. `.generateMembershipTable` now returns straight after `.writeMembershipGroups()` when `showMembershipTable` is off, so the data output costs nothing extra. The Output write moved into that new helper, which is also where the failure notice lives.
- [x] `test-venn-integration.R`: removed 12 `skip_if_not_installed("ClinicoPath")` guards plus a `skip_if_not_installed('jmvReadWrite')` that guarded nothing (ClinicoPath is not *installed* under `devtools::load_all()` or a sourced tree, so all 12 skipped silently in the normal dev loop). Un-skipping exposed that 11 of them asserted only `expect_s3_class(result, "vennResults")` despite names like "logical encoding is correct" and "percentage calculations match expected values" - every expected value was written in the comments and never asserted. Filled them in from those comments: 12 -> 45 expectations. Two setups were broken and are fixed: "all FALSE values" built `factor(rep("No", n))` with no "Yes" LEVEL, so it duplicated the absent-level test instead of testing the zero-positive path (levels now declared); "overlap counts" set the three `calculate*` toggles but never `showSetCalculations`, so the panel it asserted against was never built.

### venn deep audit (2026-09-05: /check-function-full venn)

Differential runs: every option toggled default-vs-changed with its prerequisite enabled in BOTH arms, digesting 24 components including an MD5 of each rendered PNG (styling options act in the renderer, not in `setState()`, so a state-only digest reports them all as non-effective). All 48 options effective. Two are effective only in combination and their controls stay enabled regardless:

- [x] `labelPrecisionDigits` gated with `enable: (regionLabels:percent || regionLabels:both)`. `fillColorMapping` turned out to be a real BUG rather than a gating problem: `build_palette_scale()` returns NULL for both "no palette chosen" AND "mapping off", and the fallback applied afterwards is itself a count -> colour gradient, so unticking a box labelled "Map fill colors to intersection sizes" left the regions still shaded by size. The off state now flattens the scale (low == high). `colorPalette` gated with `enable: (fillColorMapping)`, the real dependency direction. Regression test compares rendered PNGs.
- [x] `membershipGroups` write was wrapped in `try(..., silent = TRUE)`. `type: Output` options are client-driven — jmvtools emits `OptionOutput$new("membershipGroups")` with no value argument and omits the name from the generated wrapper's formals (48 formals, verified), so `venn(membershipGroups = TRUE)` is silently dropped and the branch is reachable from jamovi ONLY. That made it the single path no test, example or `asSource()` call can enter, and the silent `try` left it with no safety net: write fails -> no column -> no message anywhere. Now `tryCatch` with a `.addNotice("WARNING", ...)`. A coverage test reaches the branch by setting the OptionOutput value the way the client does (`o$.__enclos_env__$private$..membershipGroups$value <- list(value = TRUE)`).
- [x] prevalence advisory had a low tail only: `<5%` warned, `>95%` silent. Verified on n=60 — a variable positive in 2% drew two notices, the same variable at 98% and two variables at 100% drew none. Added `Very High Prevalence` alongside `Low Prevalence`; a balanced set still raises neither.
- [ ] i18n half-done: 75 `.()` calls cover the plots and most notices, but every message in the validation channel is English-only — 13 `private$.errors`, 2 `.warnings`, 2 `.info` writes, the `.addNotice` calls at `venn.b.R:1010` and `:2070`, the summary `setNote("levels", ...)`, and the welcome / glossary / set-calculations / copy-ready-sentences HTML. Route through `/prepare-translation venn`.
- [ ] i18n tooling (MODULE-WIDE, not venn-specific): 42 `catalog.pot` msgids are stored as the literal `\u{...}` escape while R parses that to the character before `.()` sees it, so those entries can never match at runtime. venn 4, chisqposttest 13, decisiongraph 12, sequentialtests 7, swimmerplot_html 2, ihcheterogeneity 2, enhancedROC 1, benford 1. Harmless while every `msgstr` is empty; it will silently defeat the first translator who fills them.
- [x] `analysisInfo` moved to the last item in `.r.yaml`, below everything it describes.
- [x] the `todo` item is removed from `.r.yaml` entirely; its one message (the ggvenn fallback) now goes through `.addNotice("INFO", ...)` like every other message, which also drops an HTML `<div>` out of the notice path.
- [x] `viridis` and `RColorBrewer` added to `plotGgVennDiagram`'s `refs:` (both already present in `00refs.yaml` with complete entries).
- [ ] the `membershipGroups` FAILURE branch still has no test: the Output results item cannot be swapped for a throwing stub (`results$...$private$.items[[...]] <-` is rejected), so only the success path is covered.

Clean: all 49 options wired and present in `.u.yaml`; all 19 results items populated; 5/5 `refs:` resolve in `00refs.yaml` with non-empty years; no dead schema, `if (FALSE)`, TODO/FIXME or debug scaffolding; no `.events.js`; roxygen examples verified against the shipped `histopathology` (columns and levels all match); library-review gates all pass. NOTE: the playbook's section E prescribes `jmvcore::Notice` + `self$results$insert()`, which CLAUDE.md forbids (protobuf serialization crash) — venn already uses the sanctioned Preformatted + `.addNotice()`/`.renderNotices()` channel and must not be migrated.

### venn code review (2026-09-05: /review-function venn)

- [x] `seq_linter`: `seq_len(length(group_labels))` -> `seq_along(group_labels)` in `.writeMembershipGroups`. The only real lintr finding; the other 52 are style (quotes/braces/infix spaces/pipe) and non-blocking.
- [x] Set Calculations now enumerates EVERY intersection order from 2 up to k, lowest order first, instead of the C(k,2) pairwise ones plus the single k-way. The row count is bounded by 2^7 - 7 - 1 = 120 because the analysis takes at most seven variables, so no size cap was needed. Regression test walks all 11 intersections of a 4-set run and checks each count against a hand-computed `rowSums(...) == length(idx)`; it fails 4/12 against the previous behaviour. The "Enable calculations" blurb no longer says "pairwise (and all-way)".
- [x] Set Calculations percentages go through one `pct()` helper using `formatC(format = "f", digits = 1)`, so a whole number prints "50.0%" rather than "50%" beside "23.5%". Covers the intersection rows and the union line.
- [x] both `which.max()` calls replaced by "every variable at the maximum". `.generateClinicalSummary` and `.generateClinicalInterpretation` now name all tied variables and switch to a plural sentence ("A, B were equally the most common (30 cases each, 30%)"); the singular wording is kept for the untied case, as a second complete `.()` sentence rather than a spliced fragment.
- [ ] 8 of the 12 `jmvcore::reject()` messages are not wrapped in `.()` (the 7 per-variable "Error processing variable" rejects and the duplicate-variable reject) - part of the i18n item above, listed here because the library gate calls out `reject()` specifically.

Verified during this review, not taken on faith:

- one denominator across engines: ggVennDiagram region labels now read share-of-all-cases (A-only 28 of 100 = "28%"), not its native share-of-union (28/66 = 42.4%), so they agree with the summary table, the ggvenn labels and the ComplexUpset bar labels.
- `sprintf`/`gettextf`: `sprintf_linter` CRASHES on this file (lintr `str2lang` cannot reconstruct the multi-line `sprintf` with an inline `if` at `.generateReportSentences`), so the check was done by walking the AST instead - 34 literal-format calls, 0 format/argument mismatches.
- lintr's two R6 blind spots checked by hand: no `&`/`|` in any scalar `if()`/`while()` condition; `codetools::checkUsage` over every private and public method reports no undefined or unused locals beyond the injected `self`/`private`.
- `<<-` at `venn.b.R:2180` is a FALSE POSITIVE: `add()` is defined in the same method frame as `advisories`, so `<<-` writes that frame, not `.GlobalEnv`. Changing it to `<-` would silently drop every advisory.
- performance is not a concern: `.run()` on 4 sets takes 0.06s at n=20000; the row-wise `paste` used to find the largest intersection costs 0.04s and runs twice per render.

### venn release review (2026-09-05: /release-review-function venn)

- [x] `.a.yaml` `version:` bumped `1.0.8` -> `1.0.9`. `../ClinicoPathDescriptives/jamovi/venn.a.yaml` still says `1.0.8` and its `R/venn.b.R` differs from the umbrella copy, i.e. two builds claimed the same analysis version while behaving differently - exactly what the version gate exists to prevent. **The submodule copy is still stale; `_updateModules.R` has to run before release.**
- [x] `asSource()` emitted a stray blank argument line: jmvcore's `.asArgs()` already returns a leading `"\n    "` and the copy-pasted `paste0(',\n    ', args)` added another. Cosmetic (the syntax parses and round-trips) but it is what the user copies out of the syntax pane. Regression test asserts no blank line, the exact opening, every `varNtrue = NULL`, and that the emitted call re-runs.
- [ ] the same `paste0(',\n    ', args)` idiom is copy-pasted into 6 more analyses and produces the same blank line there: `chisqposttest`, `contTables`, `contTablesPaired`, `crosstable`, `jjbetweenstats`, `statsplot2`. Left alone to keep this review scoped.
- [ ] `tools/ui_harness/render_ui.sh` CANNOT validate `enable:`/`visible:` binding expressions. Control-tested on venn: a deliberately malformed `enable: (regionLabels:percent |& broken` and an `enable: (noSuchOption)` both print exactly the same `placeholder present = false ; errors = undefined` as the correct file. The harness only detects the grey-skeleton / duplicate-control-name class, so a harness pass is NOT evidence that a binding expression parses. Worth stating in `vignettes/jamovi_library_review_guide.md`.

Verified in this pass (independent references, not the code's own arithmetic):

- 34 numeric comparisons in `scratchpad/verify_venn.R`, all MATCH, on n=250 / 3 sets. The reference formulation is deliberately different from the backend's: venn uses a logical matrix + `rowSums`, the check uses base-R set algebra over index sets (`Reduce(intersect/setdiff/union)`), plus `ComplexUpset::upset_data()` as a third opinion. Covered: per-variable true counts and percentages vs `table()`; all 4 intersections of orders 2-3; the 3 unique-member counts; the union; all 7 ggVennDiagram region counts AND percent labels; all 8 ComplexUpset exclusive-intersection sizes including "Outside of known sets".
- Three apparent mismatches in the first run were all faults in the verification script, not the backend (a `grab()` regex matching the TAIL of "A &amp; B" for label "B", and a mis-keyed all-negative region). Corrected, then everything matched.
- naming/case gate clean: `vennClass` is defined where the generated wrapper calls it, all 8 `venn.*` paths carry exact case, no case-colliding tracked paths, `test-zzz-analysis-file-naming.R` passes.
- metadata gate clean: `compilerMode: tame`; no committed `.tar.gz`/`.jmo`; every `clearWith` entry is a declared option; all 4 `renderFun:` are real methods; all 7 `refs:` keys resolve with exact case and carry title/author/url.
- `private$.asArgs` is inherited from `vennBase`, not a phantom method (checked because the phantom-`private$.` bug class is real here).

### crosstable audit fixes (2026-09-05: /check-function crosstable + /check-function-full crosstable)

- [x] `.u.yaml`: `pcat` control was `enable: (sty:finalfit || sty:arsenal)` although the backend honours it in gtsummary since the release review - the Fisher fix was unreachable from the UI. Widened to include gtsummary.
- [x] `.r.yaml`: `errorNotice` cleared on `sty`/`cont`/`pcat`/`p_adjust` too; title "Cross Table" -> "Cross Tables".
- [x] default `sty` nejm -> gtsummary (only style honouring every option); analysis version 1.0.9; NEWS entry.
- [x] `excl = TRUE` was silent: exclusion count now reported (WARNING above the table when > 20% of rows, INFO below otherwise); the > 20% missing-data warning is computed on the pre-exclusion data (it could never fire with exclusion on).
- [x] validator returns typed messages; severity no longer parsed out of the message text with a regex. Low expected counts: STRONG_WARNING when a chi-square is actually run (arsenal/finalfit with chi-square, all tangram styles), WARNING noting the automatic Fisher switch under gtsummary, not raised when Fisher is selected.
- [x] INFO notices moved below the table into a new `notes` Preformatted item; `analysisInfo` folded into it; `varNameWarnings` (warning about names that are handled correctly) removed with its checks.
- [x] SMD table: numeric codes labelled "continuous (numeric codes)"; `.crosstableIsCategorical` header comment no longer claims the SMD table uses it.
- [x] tests: special-character name round-trip (4 engines) + 5 audit-fix regressions in `test-crosstable.R`.
- [x] `/review-function`: `<<-` accumulator -> environment; unused `cleaned_names_mapping`/`sample_size` removed; lintr bug-class linters 0; SMD formulas match `tableone::ExtractSmd` to 6 dp.
- [x] `/review-function` recommendations: four engine branches split into `.tableArsenal/.tableFinalfit/.tableGtsummary/.tableTangram` (snapshot-compared byte-identical over 48 option combinations); `p_adjust`/`showSMD`/`showSummary` in a collapsed Advanced box; new `showSummary` copy-ready paragraph (p-values read from each engine's object, recomputed for tangram and cross-checked against the printed P=); skewness INFO note for Mean (SD) on |skewness| > 1.
- [x] `/release-review-function`: 23/24 independent reference checks matched base R across all four engines (the 24th was tangram printing "P<0.01" where the probe expected "P=0.00"; the number is right); SMD matches `tableone` to 6 dp; UI harness renders the panel with no swallowed exception; duplicate-name, naming, Collate and artefact gates clean. Fixed: phantom "Ghost" column for an empty group level (gtsummary/finalfit/tangram; chi-square NaN), finalfit/arsenal engine crashes on all-missing and single-valued variables (now named in a WARNING and left out where the engine cannot hold them), tangram summary p for continuous variables now uses the rank-based F the table prints.
- [ ] `VariableTargetListBox` suggested in the review does not exist in jamovi (0 hits in the dev docs; 352 `.u.yaml` files use `VariablesListBox` + `maxItemCount: 1`). Dropped.
- [ ] effect sizes / pairwise post-hoc (review enhancement 3): deferred - pairwise chi-square post-hoc already exists as the `chisqposttest` analysis; a per-row effect-size column needs its own design.
- [ ] translation: ~35 strings are `.()`-wrapped; the HTML panels, validator messages, SMD note and welcome text are not, and the new strings are absent from `catalog.pot`/`tr.po`. `/prepare-translation crosstable`.
- [ ] `_updateModules.R` must run before release so ClinicoPathDescriptives picks up 1.0.9.

### categorize audit fixes (2026-09-05: /check-function categorize + /check-function-full categorize)

- [x] friendly "Invalid manual break points" message was unreachable (generic validation fired first); check moved before the computation.
- [x] Break Points / Category Frequencies tables `deleteRows()` before refill (addRow appends; same defect as agepyramid).
- [x] standalone `test-categorize.R` sources `R/utils.R` again (`.fmt()` was missing, 4 tests failed silently); special-character variable-name round-trip test (Ki-67 (%), Unicode, quote) evaluating the generated R code.
- [x] `/check-function-full`: 15/16 options effective by differential run (`addtodata` is an Output, not reachable from the R API); packaged example matches base R and classInt exactly.
- [x] notices added: > 20% missing (WARNING), custom labels selected but empty (INFO), new variable name already in the data (STRONG_WARNING), `Output$set()` failure (WARNING instead of a silent nominal `<var>_cat`).
- [x] imbalance advice is method-aware: under quantile it names the tied value and its share instead of recommending quantiles to a quantile user.
- [x] Missing / Not-categorized rows carry NA (blank) instead of NaN (jamovi prints "NaN") in the percent columns; notices rendered by severity.
- [x] `refs:` now cites classInt (new 00refs entry) and Royston/Altman/Sauerbrei 2006 (`dichotomizing`) beside the module.
- [ ] `.plot` builds the ggplot twice (`ggplot_build()` only to place the break labels); left as is - one 600x400 image, and `density()`/`hist()` peaks do not match ggplot's 30 bins so labels could overlap the tallest bar.
- [ ] translation: no `.()` wrapping anywhere in `categorize.b.R` (welcome text, error boxes, notices, R-code box); `/prepare-translation categorize`.
- [ ] jamovi behaviour when the Output column name equals an existing column is untested in the GUI (the R snippet overwrites; a STRONG_WARNING now says so).

### categorize code review (2026-09-05: /review-function categorize)

- [x] BUG: a single manual cut-off never worked (`length(breaks) > 1` guard skipped the range extension; "Insufficient break points" on screen, two categories in the generated code). Guard is now `>= 1`; regression test.
- [x] Inf/-Inf crashed the run (sd() -> NaN -> `if (NA)`); now treated as missing, counted, and reported.
- [x] messages: fewer than two non-missing values is no longer called "constant value"; single manual break + exclusion gets a specific message; `.validateBreaks()` dropped its unused `method` argument.
- [x] `.a.yaml` help: mean +/- SD cuts at the mean too (four bands, SPSS Visual Binning convention); manual entries sorted/de-duplicated.
- [x] hygiene greps: no `<<-`, `library()`, `par()`/`options()`, non-ASCII; `\value` present; `::` packages all in Imports (`questionr::` is roxygen prose only). lintr bug-class linters 0; lifted-method object_usage/vector_logic 0 real (aes NSE names are in globalVariables).
- [ ] `set.seed(20240101L)` at the Jenks subsample (n > 20000 only): RNG state is saved/restored, the seed pins an approximation rather than a stochastic estimate. Left as is; a user-facing `seed` option would only matter for checking approximation stability on very large data - decide whether to expose it.
- [ ] review recommendations not implemented (separate pass): plain-language **Summary** option (copy-ready sentence with cut points and group sizes, off by default, as in crosstable); move the INFO notes below the tables into a `notes` item so the top panel carries only errors and warnings; "About / caveats" panel (when categorisation is defensible: pre-specified clinical thresholds vs data-driven cut-points, no outcome-based optimal cut-point search here).
- [ ] i18n: none of the backend strings are `.()`-wrapped (`/prepare-translation categorize`); YAML strings are already in tr.po (103 entries).

### categorize release review (2026-09-05: /release-review-function categorize)

- [x] 22 independent reference checks (base R quantile/seq/cut/prop.table/cumsum, classInt fisher) match; mean+/-SD band drop and the closed-lower-bound manual interval verified by hand.
- [x] gates: state guards, duplicate control names, theme-safe HTML, entities, setVisible/warning, rendering contract (6/6), file naming (3/3), wrapper-class/Collate/case checks module-wide, UI harness renders with no JS error; every clearWith entry is an option, renderFun exists, compilerMode tame, refs carry title/author/url, no archives committed.
- [x] 204/204 tests under devtools::load_all() (60 + 97 + 47); `.a.yaml` version 1.0.8 -> 1.0.9.
- [ ] USER: run `jmvtools::prepare()` + `devtools::document()` for the version bump (0000.yaml does not carry the analysis version, so expect a nil or one-line diff); then `_updateModules.R` so ClinicoPathDescriptives ships 1.0.9.
- [ ] manual GUI checks: (a) the added column really appears under the typed name as ordinal/nominal - categorize is the only analysis in the module that calls `Output$set()`; (b) typing the source variable's name as the new name (the strong warning is verified in R, the GUI outcome is not); (c) dark theme rendering of the notice boxes.
- [ ] `data/categorize_test.rda` is not in `_updateModules_config.yaml` data_files; no test depends on it, so it stays umbrella-only unless a vignette needs it.

### statsplot2 check (2026-09-06: /check-function statsplot2, standard profile)

- [x] args wiring: all 13 options read; `distribution` was IGNORED by the split-by (`grvar`) paths - `grouped_ggbetweenstats`/`grouped_ggscatterstats` were called without `type =`, so a "Robust"/"Nonparametric" choice silently became parametric in every split panel (verified: Welch vs Wilcoxon, Pearson vs Spearman now differ).
- [x] outputs wiring: notices/todo/ExplanationMessage/plot all populated; stale notices now cleared at the top of every `.run()` (early returns never re-rendered them).
- [x] validation: removed `.validateDesignDataMatch` - its "perfectly balanced groups suggest independent data" warning fired on every VALID long-format repeated dataset, and its divisibility check is meaningless for wide-format alluvial data; the Subject ID path already validates structure precisely. Group-balance check now keyed on the inferred type (character / integer-coded groups were skipped by `is.factor()`).
- [x] variable safety: `[[ ]]` + `rlang::sym()` throughout, no string formulas; names with spaces, `/`, `'`, `%`, `()` render in every path (smoke harness).
- [x] library-review gates: state guards, theme tool, entities, setVisible (option-driven welcome only), warning(), addRow, `visible:(!`, rendering contract 6/6. Ten dark hex text colours (`#424242/#616161/#757575`) on translucent tints -> `inherit`.
- [x] ggalluvial: `infer.label = TRUE` (deprecated, warned on every render) -> `aes(label = after_stat(stratum))`; benign "Some strata appear at multiple axes" muffled around `print()` only.
- [x] dead code: `.optionOr` (options are compiled), unused `.detectAnalysisType()` in `.init`, empty conditionals in `.plot`; render-path label now matches `.plotTypeLabel` so ERROR notices de-duplicate.
- [x] `jmvtools::prepare()` OK, `devtools::document()` OK; `0000.yaml` byte-identical to its pre-prepare snapshot; `.h.R`/`.Rd` deltas are the two description edits only.
- [x] tests: 16 pre-existing errors were stale repeated-design calls without the (earlier-added) required `subjectID`; fixed at 16 sites (one-arg where data has `patient_id`, subject columns added to three ad-hoc visual datasets, two tests now assert the rejection). 314 expectations, 0 failed, 0 errors, 31 skipped (26 vdiffr doppelgangers never reach a plot via the R wrapper).
- [x] split-by `grouped_ggbetweenstats` hard-coded `p.adjust.method = "bonferroni"` while the unsplit call used ggstatsplot's default (Holm); override removed so both paths report Holm (verified via `extract_stats()`).
- [ ] labelled parity (oddsratio pattern): n/a - plots use raw jamovi column names; no cleaned-name/label mapping exists here.
- [ ] i18n: no backend string is `.()`-wrapped (`/prepare-translation statsplot2`).
- [ ] `.getMissingPackages()` checks packages that are all in Imports, so the "Optional Packages Missing" branch can never fire in jamovi; harmless.

### statsplot2 full audit (2026-09-06: /check-function-full statsplot2, report-only)

- [x] HIGH (fixed 2026-09-06 /fix-function): every numeric read as categorical now posts a WARNING naming the variable and its distinct-value count; new `forceContinuous` option ("Treat all numeric variables as continuous") overrides the inference. Example in the .a.yaml usage block shows it on `histopathology$Grade`.
- [x] MEDIUM (fixed): split levels are `unique(na.omit())`, rows selected with `which()`; the dead empty-level block and its render-only notice are gone. Test asserts no NA stratum and no third panel.
- [x] MEDIUM (fixed): `.run()` now counts complete rows per split level and posts a STRONG_WARNING naming the omitted level(s).
- [x] LOW (fixed): stale `pairwise.comparisons` argument removed from `ggwithinstats`.
- [x] LOW (fixed): the dropped-rows line says the rows appear as an 'NA' stratum for alluvial diagrams.
- [x] LOW (fixed): summary prints "Statistical approach: not applicable (categorical comparison)" for factor x factor.
- [x] LOW (fixed): normality reminder downgraded to INFO; outlier screen now runs within each group (test: an outlier hidden by the pooled IQR is caught).
- [x] LOW (fixed): empty dataset also posts an ERROR notice.
- [x] LOW docs (partly fixed): roxygen title now "Automatic Plot Selection"; `.Rd` gains two runnable `histopathology` examples plus a commented Subject ID example; .a.yaml titles for the three sampling controls are sentence case. Left: comprehensive vignette does not mention `subjectID`/`sampleThreshold`/`sampleSize`; three legacy duplicates (`statsplot2_documentation.md`, `statsplot2-documentation.md`, `testing_statsplot2.md`) still in vignettes/.

### statsplot2 review (2026-09-06: /review-function statsplot2, report-only)

- [x] reference agreement: Welch ANOVA, Kruskal-Wallis, Welch t, Pearson, chi-square, paired t and the alluvial flow counts all match base R to 1e-6 on the same data.
- [x] hygiene greps clean (seed is the user option; `<<-` only in a comment; `jjstatsplot::`/`jmv::` are advisory text inside strings); lintr bug linters 0; codetools on lifted methods 0; stray brace pair in the outlier block removed.
- [x] tooltips added for `subjectID`, `sampleThreshold`, `sampleSize`, `seed`.
- [ ] i18n: left for `/prepare-translation statsplot2` (own playbook; regenerates module-wide catalogs). 0 backend strings wrapped; 36 of 54 catalog entries untranslated in tr.po.
- [x] UI: sampling controls and `forceContinuous` moved into a collapsed "Advanced" box; new "Output" group with `showSummary` / `showExplanations`. Checkbox labels kept: per the library-review guide's exception, a verb is right when the box acts on the data (excluding rows, subsampling, reading numerics as continuous).
- [x] clinician UX: `summary` item ("Result sentence", `showSummary`, default off) quotes method, statistic, df, p, effect size with interval and n from `extract_stats()` - one sentence per split panel; explanation/interpretation panel now behind `showExplanations` (default off, module convention). The figure is built once in `.run()` and cached for the renderer.
- [x] duplicated HTML small-sample block removed; n<10 now escalates the notice to "Very Small Sample" (descriptive statistics only).
- [x] Bayesian: interpretation states the default prior; the sentence reports `prior.distribution`/`prior.scale` from statsExpressions. NEW: a test that fails inside ggstatsplot (e.g. Bayesian one-way comparison errors in performance:: for 3+ groups here) now posts a STRONG_WARNING instead of a silent statistics-free figure.
- [ ] performance: n=30,000 violin 11.7 s full vs 3.3 s sampled (render included); acceptable, sampling stays opt-in.

- [x] fallback subtitle now "No statistical test is available for this combination"; `.safeHtmlOutput` escapes only the four structural characters (apostrophes and slashes rendered as `&#x27;`/`&#x2F;` in the sentence source).
- [ ] USER: GUI smoke pass in jamovi (new Output/Advanced boxes, result sentence, dark theme), then `_updateModules.R` and remove the `T` menu suffix.

### statsplot2 release review (2026-09-06: /release-review-function statsplot2)

- [x] verdict: ready after the two user actions below. Reference agreement extended to 20 quantities (Spearman, Mann-Whitney, robust t1way tr=0.2, Bayes t with rscale 0.707, Friedman, paired Wilcoxon, RM-ANOVA GG, Cramer's V adj.) - see report; the four p-values that differ from base R in the 4th decimal are exact-vs-asymptotic (statsExpressions always uses the asymptotic Wilcoxon) and t-approximation-vs-AS89 (Spearman).
- [x] identifier-like grouping variable (more than 20 levels and more than one level per two rows) is rejected up front; more than 20 groups gets a STRONG_WARNING with the pairwise-test count (200 one-row levels previously ran 25 s then died with "not enough observations").
- [x] `.init()` removed: it wrote install guidance into ExplanationMessage (now hidden unless `showExplanations`) and could never fire in jamovi (every checked package is in Imports); `.run()` already posts the notice.
- [x] example no longer calls `data("histopathology", package = "ClinicoPath")` (lazy data; the literal package name would fail `R CMD check --run-donttest` in jjstatsplot).
- [x] `.a.yaml` version 1.1.0 (working copy had drifted 1.0.9 -> 1.0.8 outside this session); NEWS.md entry added.
- [x] gates: UI harness renders (no JS error), duplicate control names, state guards, theme, entities, warning(), addRow, visible(!, class/Collate/case, file-naming test, rendering contract 6/6, lintr bug+brace 0, codetools 0.
- [x] tests: `devtools::load_all()` + statsplot2 files: 288 expectations, 0 failed, 0 errors, 28 skipped (26 vdiffr doppelgangers never reach a plot via the R wrapper, 2 optional data files). Sourced harness 358/0/0 (over-counts in four files).
- [ ] USER: `Rscript -e 'devtools::document()'` - `man/statsplot2.Rd` still carries the old example line (headers and 0000.yaml were regenerated at 13:23 by a prepare() run outside this session, so they are current).
- [ ] USER: `menuGroup` was moved back to `JJStatsPlot` outside this session (HEAD has `JJStatsPlotT`); left as set. GUI smoke pass, `_updateModules.R` for jjstatsplot, then commit.
- [ ] open (unchanged): i18n via `/prepare-translation statsplot2`; family uses lowercase `showexplanations` in 5 jj* analyses vs camelCase `showExplanations` here and in 57 others; vignette does not mention `subjectID`/sampling options; `cowplot` fallback and ref are dead code (patchwork is in Imports).

### jjbarstats check (2026-09-06: /check-function jjbarstats, standard profile)

- [x] args wiring: 26 options; `pairwisecomparisons` + `pairwisedisplay` REMOVED - not formals of `ggstatsplot::ggbarstats()` 1.0.0 (`...` is "Currently ignored"), so the summary/report/preset/notice/performance-note narrative about post-hoc tests described a test that never ran; all of it deleted. `padjustmethod` was first kept and moved under "Proportion tests" - then removed by the `/check-function-full` pass below (it is dead too, see there).
- [x] outputs: 10/10 items populated. `balloonPlot` item-level `clearWith` removed - `Analysis$.createImage()` returns early on a filled image, so the old PNG stayed after a counts/excl/grvar change.
- [x] escape vars: `composeTerm` in xtabs formulas, `rlang::sym` for ggbarstats, raw names for `[[`, `deparse()` in `asSource`, `htmlEscape` in HTML panels; special-character tests already in edge-cases + correctness files.
- [x] labelled parity: N/A - ggstatsplot wrapper, no finalfit/labelled table; the oddsratio pattern does not apply.
- [x] gates: no `image$state`, entities `&lt;` only, no `setVisible(FALSE)` / `warning()` / `addRow` / `visible: (!`, Imports complete in umbrella and jjstatsplot; three dark `h4` colours removed (theme tool blind spot).
- [x] small: NA no longer counted as an outcome level on the weighted branch; bare `reject()` wrapped in `.()`; UI labels (Bayes factor message + parametric-only `enable:`; "Confidence level"; "Palette"); `.a.yaml` 1.0.9 -> 1.0.10.
- [x] tests: `devtools::document()` clean (`man/jjbarstats.Rd` regenerated); `devtools::load_all()` + 7 jjbarstats files + jjstatsplot-module-review: 304 passed / 0 failed / 2 skipped / 4 errors. The 4 errors (edge-cases: all-NA outcome, single-level outcome, single-level group, zero counts) reproduce identically on a detached HEAD worktree - stale `expect_match(todo)` expectations on `jmvcore::reject()` paths, which the R wrapper raises; converted to `expect_error()` (same decision as the in-flight negative-counts test). Edge-cases file after: 33 / 0 / 0.
- [x] prepare(): clean. `R/statsplot2.h.R` restored from the pre-run snapshot afterwards: prepare wrote `version = c(1,0,8)` from the drifted `jamovi/statsplot2.a.yaml` (worktree 1.0.8, HEAD 1.0.9, NEWS/TODO/header 1.1.0).
- [ ] USER: set `jamovi/statsplot2.a.yaml` `version:` to 1.1.0 (drifted to 1.0.8 again; not touched here). GUI smoke pass in jamovi (Statistical Method box, balloon plot after changing counts, dark theme), `_updateModules.R` for jjstatsplot (tests, example and data-raw generator changed too), remove the `T` suffix, commit.
- [ ] open: presets override `resultssubtitle` / `proportiontest` invisibly (the checkbox keeps showing the manual value); `vignettes/module-development-jamovi.Rmd` still quotes the old jjbarstats yaml with pairwise options as a teaching example; `docs/` pkgdown copies regenerate on the next build; if real post-hoc tests are wanted, `chisqposttest` already exists - link to it from the interpretation panel rather than re-implement.

### ClinicoPathDescriptives module check (2026-09-06: /check-module ClinicoPathDescriptives, standard profile, batch)

- [x] scope: 14 production analyses (`menuGroup: Exploration`): agepyramid, alluvial, benford, categorize, checkdata, chisqposttest, crosstable, dataquality, outlierdetection, reportcat, summarydata, tableone, vartree, venn. Three more sit in `ExplorationT` (nonparametric, pcacomponenttest, pcaloadingtest) and were not checked.
- [x] structure: 14/14 have all five files; 42 yaml + 28 R files parse; every `.h.R` option set matches its `.a.yaml`; ../ClinicoPathDescriptives is byte-identical for `.a/.r/.u.yaml` + `.b.R` (+ `utils.R`); `.h.R` differs only in the two `package=` namespace lines.
- [x] wiring: every option is read in `.b.R` (outlierdetection `sampleThreshold`/`sampleSize` through `.optionOr()`) and has a UI control; no dangling or duplicate `.u.yaml` controls; every `enable:` is paren-wrapped; every result item is referenced (crosstable `tablestyle1-4` via `switch`, chisqposttest `plot` via `renderFun: .plot` reading `self$data`); all `refs:` defined in 00refs.yaml; no phantom `private$.x()`, `$setRows`, i18n `[..]` context, or underscored `jmvcore::format` placeholders.
- [x] notices: 0 live `jmvcore::Notice`/`insert(999`/`warning()`/`stop()` in any of the 14 (every grep hit is a comment). 11 use `.addNotice()` -> Preformatted `notices`; categorize/checkdata/reportcat write Html `notices`/`todo`/`error` directly; outlierdetection/tableone use `jmvcore::reject()`. All 14 have a user-facing path for empty data / wrong type / no variables.
- [ ] MEDIUM (3, one pattern): `vars` in alluvial, summarydata, vartree is the only `Variables`/`Variable` option (3 of 31) without `default: NULL`, so `alluvial(data)` etc. from R throws "argument 'vars' is missing, with no default" instead of showing the welcome pane (GUI unaffected). Fix: add `default: NULL` under each, then `jmvtools::prepare()` (snapshot the dirty `.h.R` + 0000.yaml first) and `_updateModules.R`. summarydata's description says the argument "is required" - decide whether that is intended before changing it.
- [ ] USER: 10 files of these analyses are modified-uncommitted in the umbrella (categorize/tableone `.b.R`; alluvial/categorize/crosstable `.h.R`; alluvial/categorize/chisqposttest/crosstable yaml) but already identical in ../ClinicoPathDescriptives - the shipped module reflects the working tree, not HEAD. Commit them.
- [ ] out of scope (umbrella only, not shipped in this module): `ihcpredict` and `mixedmodelanova` are each defined twice at top level (`R/<name>.b.R` and the generated `R/<name>.h.R` wrapper); Collate order picks one silently (memory: duplicate-toplevel-function-shadowing). Delete the `.b.R` copies.
- [ ] not run: testthat (2-9 files per analysis exist; `devtools::load_all()` takes ~20 min here, outside the static standard profile). Run `/check-module ClinicoPathDescriptives --profile=release` before the next jamovi-library submission.

### jjbarstats full audit (2026-09-06: /check-function-full jjbarstats, after the /check-function pass)

- [x] differential runs (24 options, direct-construction harness, `data/jjbarstats_test.rda`): every option changes an output EXCEPT `excl` (both branches run `complete.cases`; only the setup sentence differed) and `padjustmethod` (holm / none / bonferroni all left the per-bar p-values at 0.03, 0.03, 2.4e-04 = raw; Holm would be 0.052, 0.052, 7e-04 - `p.adjust.method` is forwarded into `statsExpressions::contingency_table()`, whose `...` ignores it). `typestatistics` nonparametric and robust produce a subtitle IDENTICAL to parametric (no such variants exist for contingency tables); only bayes differs.
- [x] FIXED (own regression from the morning pass + notices enforcement): `padjustmethod` removed everywhere; summary/report/about now say the proportion tests are unadjusted; new INFO notices "Rows with missing values excluded" (the `message()` in `.prepareData` never reached the user), "Proportion tests are unadjusted" (k groups x k outcomes tests) and "Several outcomes tested"; the "(cached)" tag (always true after `.getCachedData()`) and the false "(missing values will be handled by statistical functions)" text replaced by the dropped-row count. Tests: `padjustmethod` loops removed, invalid-List-value test now uses `label`.
- [x] agreement: aggregated `counts` run reproduces the row-level subtitle exactly (chi2(4)=24.77, V=0.19, n=300) and identical plot data; sparse 2x2 subtitle Fisher p=0.190 = `fisher.test()`; McNemar path + 3x3 rejection correct; extreme-prevalence notice fires (2.0%); balloon palettes distinct; n=30,000: frequentist plot 1.0 s, Bayes 3.5 s.
- [x] gates: rendering contract 6/6, refs (ggstatsplot, statsExpressions, ggpubr, ClinicoPathJamoviModule) all resolve in 00refs.yaml, no option read outside the schema, prepare()/document() clean, 293 passed / 0 failed / 0 errors / 2 skipped.
- [x] (fixed 2026-09-06, "fix issues") [option] `excl` REMOVED - was non-effective: rows with any NA in a selected variable are dropped on both branches. Either delete the option (the notice now reports the count) or make `excl = FALSE` keep the rows (ggbarstats drops them anyway, so the honest fix is deletion).
- [x] (fixed: list is now Frequentist (chi-squared) / Bayesian; old values rejected by the wrapper) [option] `typestatistics`: "Nonparametric" and "Robust" are aliases of "Parametric" for a contingency table. Collapse the list to Frequentist (chi-squared) / Bayesian, or relabel; the summary already reports "Pearson's chi-squared" for all three.
- [x] (fixed: sparse-2x2 STRONG_WARNING now raised once per run in `.emitDataQualityNotices`, absorbs the old low-expected-count warning, skipped for paired/Bayes; prefix "STRONG WARNING:") [notices] three overlapping warnings on one sparse 2x2 ("Small Group Sizes", "Low Expected Counts", "Chi-squared assumption violated"): merge the second into the third. `.renderNotices` prints STRONG_WARNING and WARNING with the same "WARNING:" prefix - use "STRONG WARNING:" so the paired-data and prevalence notices stand out.
- [x] (fixed: descriptions added, main description rewritten, `R: usage` example restored -> `\donttest`) [docs] six options (`dep`, `group`, `grvar`, `excl`, `typestatistics`, `originaltheme`) have no `description.R` (Rd shows "."); `description.main` carries literal quotes into the Rd; no `\examples` in the help page while `inst/examples/jjbarstats_example.R` exists (re-enable the commented `R: usage` block in the `.a.yaml`).
- [x] (fixed: backend overrides removed; new `jamovi/js/jjbarstats.events.js` sets the checkboxes on preset change in the GUI; `clinicalpreset` description says so) [ux] presets switch `resultssubtitle` (and `proportiontest` for riskfactor) on invisibly - the checkboxes keep showing the manual value. Mirror the preset into the setup text ("Preset X enabled: statistics in subtitle") or drop the overrides.
- [x] verification after "fix issues": prepare() x2 clean (description folded to one paragraph in 0000.yaml), document() clean (`man/jjbarstats.Rd` has `\donttest` example and option descriptions), 7 jjbarstats files + module-review: 284 passed / 0 failed / 0 errors / 2 skipped; run-time notice checks: one STRONG WARNING per sparse 2x2 (subtitle swapped / Fisher p quoted / split-panel caveat), none for paired or Bayes, cell counts for a 3x3; `clinicalpreset` via R leaves `resultssubtitle` FALSE.
- [ ] [upstream] report to ggstatsplot: `ggbarstats(p.adjust.method=)` is documented but has no effect on the proportion-test labels in 1.0.0.
- [x] `jamovi/statsplot2.a.yaml` set to 1.1.0 (reverted to 1.0.8 once at 15:20 by something outside prepare(), which never writes .a.yaml; re-set 15:23 and stable since). USER:  GUI smoke; `_updateModules.R`; remove `T`; commit.

### jjbarstats review (2026-09-06: /review-function jjbarstats, after the three earlier passes)

- [x] hygiene greps: no set.seed / <<- / library() / par() / options() / raw non-ASCII; `\value` present; all `::` packages in Imports. lintr review set: 0 real-bug linters fire (40 quotes_linter + 1 brace_linter are style). codetools on every lifted R6 method: 15 notes, all false positives (glue `{}` interpolation of `prep_time`/`error_context`, purrr `~` lambdas, jamovi render signature `image`/`theme`, unused `e` in handlers). Manual `&`/`|`-in-`if` scan: none. No unreferenced private methods. Rendering contract 6/6.
- [ ] [stats] interpretation guide quotes Cohen's df=1 thresholds (0.1 / 0.3 / 0.5) for Cramer's V; the subtitle's V is the bias-corrected one and for an r x c table the thresholds are 0.1/0.3/0.5 divided by sqrt(min(r, c) - 1) (3x3: 0.07 / 0.21 / 0.35, so V = 0.19 on the example data is near "medium", not "small"). Compute df* per table in `.generateInterpretationGuide()` and print the scaled thresholds; say "bias-corrected".
- [x] [clinical] McNemar has no discordant-pair guard: `.validatePairedData()` checks total n >= 10 only. Add a STRONG_WARNING when b + c < 25 (exact binomial on the discordant pairs is the right test there) and an ERROR when b + c == 0. **Superseded 2026-10-01:** Fagerland et al. 2013 recommend the mid-p or asymptotic McNemar at any b + c, never the exact binomial; see the jjpiestats/jjbarstats follow-up near the top of this file. **Resolved 2026-10-02** by that fix (notices at b + c = 0, <= 3 and < 10; no exact advice).
- [ ] [notices] "Small Group Sizes" (< 5 rows per group) is not a chi-squared criterion and now overlaps the expected-count notice; reword as a data note or drop it.
- [ ] [ui] `addGGPubrBalloon` title "Add balloon plot (ggpubr)" starts with an action verb (no .u.yaml override) -> "Balloon plot (ggpubr)"; "Quick Clinical Setup" CollapseBox sits above the VariableSupplier -> move it below (library rule: supplier near the top).
- [ ] [ux] copy-ready report's `<button onclick=...>` is inert in exported documents and may be blocked in the results webview; drop it (the text is selectable).
- [ ] [palette] ggbarstats default palette "Set1" is red/green heavy; expose `palette` (a real ggbarstats formal) with a colour-blind-safe default such as "Dark2".
- [ ] [i18n] 10 `.()` wraps (all `reject()` messages) vs 12 notices and 11 HTML panels in plain English; tr.po carries the yaml strings but every msgstr is empty -> `/prepare-translation jjbarstats`.
- [ ] [jjpiestats] same family: `typestatistics` still offers Nonparametric/Robust, which ggpiestats treats as Parametric on a contingency table (proved for ggbarstats 2026-09-06); `pairwisecomparisons`/`padjustmethod` may be dead there too - run `/check-function jjpiestats` (out of the jjbarstats scope).
- [ ] USER (unchanged): GUI smoke pass, `_updateModules.R`, remove `T`, commit.

### ClinicoPathDescriptives module audit (2026-09-06: /audit-module ClinicoPathDescriptives, standard profile)

- [x] report: `../ClinicoPathDescriptives/docs/audit/MODULE_AUDIT_REPORT_20260906-1526.md` (1,634 lines; 14 analyses, sources byte-identical to the umbrella so every line number applies here too). 14/14 READY, 0 HIGH security, 4 MEDIUM + 4 LOW.
- [ ] MEDIUM security (2 x D, 2 x I): `gtExtras::gt_plt_summary()` emits raw variable names / factor levels into an Html item in `reportcat` (R/reportcat.b.R:253) and `summarydata` (R/summarydata.b.R:380-386) - `<img onerror>` verified live; `chisqposttest` `sprintf("%d")` on fractional weighted counts aborts the run (6 sites); `venn` a set variable named "Group"/"Row" clobbers the membership table's fixed columns (R/venn.b.R:1986-2011). `/security-audit-function` each.
- [ ] robustness: `checkdata` detects Inf/-Inf (L226) then crashes in `.computeSkewness` (L73 via L2030) and L885; `vartree` pruned-branch report describes the hierarchical tree even in pattern/sequence mode; `crosstable` arsenal `digits.count = 1` prints "21.0 (52.5%)"; `alluvial` ggalluvial x-axis shows continuous ticks; `dataquality` rounds before threshold comparison. `/review-function` alluvial, crosstable, dataquality, vartree; `/fix-function checkdata`.
- [ ] package gates (no per-function tool): drop `vcd` from Imports (unused); `outlierdetection` "Robust Mahalanobis" needs `bigutilsr` which is not in this module's Imports (declare it or remove the option); 5 dead helpers ship in `R/utils.R` (`.escapeVariableNames`, `.stripBackticks`, `raw_to_prob`, `bootstrapIDI`, `clinicopath_startup_message`); 1 imperative checkbox title (`tableone` `nonnormal`); 14 synced-but-uncommitted files in the sibling repo.
- [ ] cross-cutting: `vars` without `default: NULL` in alluvial/summarydata/vartree; i18n NONE in categorize/dataquality and PARTIAL in 10 others (`/prepare-translation`); `.run()` > 120 lines in 12/14 (LOW); dark heading colours on tints in checkdata/chisqposttest/dataquality (theme tool blind spot).
- note: two earlier reports today in the same folder (07:15, 14:05) predate 20 source-file changes; this one supersedes them.

### jjbarstats release review (2026-09-06: /release-review-function jjbarstats)

- [x] verdict: READY after the user actions below. Independent verification (base R / effectsize / BayesFactor) agrees with every subtitle quantity: Pearson chi2(4) = 24.77, p = 5.60e-05; bias-corrected Cramer's V 0.187 -> "0.19", two-sided CI [0.07, 0.26]; Fisher p = 0.190, OR 10.29 [0.40, 930.25]; McNemar chi2 = 0.26 / p = 0.61 = `mcnemar.test(correct = FALSE)` (base R default 0.11 / 0.74 - label fixed), Cohen's g 0.04; log(BF01) = -5.76 = `contingencyTableBF(indepMulti, rows, prior 1)`; per-bar proportion tests = raw GOF p (2.40e-04, 0.032, 0.026); aggregated counts reproduce row-level exactly.
- [x] gates: naming/case (wrapper class, Collate, case-only duplicates) OK; versions DESCRIPTION = 0000.yaml = CITATION.cff = 1.0.8.12, analysis 1.0.10; no committed archives; compilerMode tame; clearWith entries and renderFuns real; refs resolve with title/author/url; u.yaml controls == a.yaml options; events.js refs real; duplicate-name, state-guard, theme, entity, setVisible/warning/addRow/visible! checks clean; rendering contract 6/6. UI harness cannot render an analysis with a .events.js (documented blind spot); the two `enable:` bindings use the `(opt)` / `(opt:value)` forms shipped elsewhere in the module.
- [x] fixed in this pass (.b.R only, no regeneration needed): McNemar labelled as "chi-squared without continuity correction" in the summary method line, the assumptions bullet and the discordant-pair notice.
- [x] tests added (release-review file): subtitle vs base R/effectsize, df-scaled V cut-offs (3x3 vs 2x2), discordant-pair guard (b+c = 8 warns, 30 does not) + correction wording, palette reaches ggbarstats as package::palette with no warning and Dark2 != gdoc, removed options rejected. Suites: 284 / 0 / 0 / 2 before the additions; release-review 48, module-review 46, edge-cases 33 after, 0 failures.
- [ ] USER: GUI smoke pass in jamovi (preset flips the checkboxes; sparse 2x2 notice; balloon after changing counts; dark theme; Turkish UI), `Rscript _updateModules.R` for jjstatsplot (ships tests, example, generator, `jamovi/js/jjbarstats.events.js`), remove the `T` suffix, commit.
- [ ] open, non-blocking: i18n (`/prepare-translation jjbarstats`); jjpiestats sibling has the same alias/dead-option pattern; ggstatsplot upstream report on the inert `p.adjust.method`.

### ClinicoPathDescriptives audit fixes (2026-09-06: "fix all detected issues" from MODULE_AUDIT_REPORT_20260906-1526.md)

Acceptance: every finding in the 14 per-function sections and the module-wide gates is fixed or explicitly declined; parse-clean; `jmvtools::prepare()` clean; the 14 analyses' testthat files green; sibling regenerated by `_updateModules.R`.

- [ ] per-function fixes (one agent per analysis, owns only `R/<name>.b.R`, `jamovi/<name>.{a,u,r}.yaml`, `tests/testthat/test-<name>*.R`): security (D/I), jmvcore migration, `default: NULL`, clearWith, enable drift, notices gaps, math/presentation items, labels, theme colours, setVisible(FALSE)-as-error, option-determined addRow in .run, i18n (`.()` sweep + fragments). EXCLUDED on purpose: `.run()` length refactor (report labels it a non-defect; 12 files, pure churn).
- [ ] package gates: `vcd` -> `prune_imports` for ClinicoPathDescriptives in `_updateModules_config.yaml`; `bigutilsr` -> sibling DESCRIPTION Imports (+ importFrom shim so R CMD check does not NOTE); move `raw_to_prob`/`bootstrapIDI` -> `R/psychopdaROC_utilities.R`, `clinicopath_startup_message` -> `R/zzz.R`, `.escapeVariableNames` -> `R/survival_utils.R`, `.stripBackticks` -> new `R/formula_utils.R` shipped to jsurvival/meddecide/JamoviTest.
- [ ] Codex planning step skipped: MCP returned "gpt-6-astra requires a newer Codex CLI"; the audit report's per-finding root causes + fix pointers are the plan.
- [ ] verify: parse all changed files; snapshot `R/*.h.R` + `jamovi/0000.yaml`; `jmvtools::prepare()`; `devtools::load_all()` + testthat for the 14; `jmvtools::i18nUpdate()` catalog refresh; `Rscript _updateModules.R`; NEWS.md entry.
- note: menuGroup left at `Exploration` (not routed to JamoviTest) - moving all 14 would empty the shipped module on the next sync.

## jjbetweenstats — out-of-scope observations (from /check-function, 2026-09-07)

- [ ] **[i18n]** `R/jjbetweenstats.b.R` welcome `todo` string wraps a multi-line literal in
  `.()` (embedded newlines + leading indentation), which the library-review gate forbids.
  NOT reflowed here because the msgid is already registered in `jamovi/i18n/catalog.pot`,
  `en.po` and `tr.po` — changing it orphans the Turkish translation. Fix together with a
  catalog regeneration (`i18nUpdate` → fill → `msgfmt`).
- [ ] **[plots]** `.applyTheme()` appends `scale_fill_viridis_d()`/`scale_color_viridis_d()`
  on top of the scales ggstatsplot already set, so ticking "Use colorblind-safe palette"
  emits "Scale for fill is already present..." into the Analysis Notes on every render.
  Replace the scale instead of stacking it.
- [ ] **[export]** `.generateCopyReadyReport()` renders a `<button onclick=
  'navigator.clipboard.writeText(...)'>`. Script-driven clipboard writes do not survive
  Word/PDF export and are unreliable in the results iframe — the button reads as broken.
  Render the template as selectable text (e.g. a `<pre>`) instead.
- [ ] **[perf]** `.prepareData()` now digests `self$data` values (was dim + names, which
  missed cell edits). Measure on ~1e5 rows; if the digest is material next to the
  ggstatsplot render, key on a cheaper column-wise summary rather than reverting.

### jjbetweenstats — declined during /fix-function (2026-09-07), revisit separately

- [ ] **[stats]** Assumption checks (Levene + Shapiro/skewness) run only when
  `typestatistics == "parametric"`. The nonparametric path gets none, though Kruskal-Wallis
  assumes similar distribution shapes across groups. Adding one is new statistical
  functionality, not a bug fix — scope it deliberately.
- [ ] **[docs]** `man/jjbetweenstats.Rd` has no `\examples`; the whole `description.R.usage`
  block in the `.a.yaml` is commented out (43 lines), presumably to dodge
  `R CMD check --run-donttest`. Decide whether to restore them behind `dontrun: true`.
- [ ] **[ux]** `conflevel` allows `min: 0.5` (a 50% CI) and `ggpubrAddStats` is the only Bool
  defaulting `true`. Both are judgment calls, not defects — confirm they are intended.

### hullplot — remaining after /check-function + /check-function-full (2026-09-07)

- [ ] **[theme]** Module-wide sweep: 43 `.b.R` files still set dark hex text
  (`color: #0c5460`, `#155724`, `#856404`, `#e65100`, `#bf360c`, `#495057`) inside
  `rgba()` translucent panels — unreadable in jamovi's dark theme.
  `tools/theme_safe_html.py` reports these CLEAN (it only flags an opaque hex
  *background* with no `color:`), so it needs a mirror-case rule before the sweep.
  9 further files (`datetimeconverter`, `datevalidator`, `ggprism`, `groupedforest`,
  `missingdata`, `raincloud`, `outlierdetection`, `summarydata2`, `tidydensity`)
  build zebra table rows from an opaque `"#ffffff"`/`"#f8f9fa"` variable, which the
  scanner also misses because the colour is not a literal in the `style=` string.
  (hullplot itself is now clean.)
- [ ] **[deps]** `hullplot.b.R` calls `requireNamespace("V8")` but `V8` is in neither
  `Imports` nor `Suggests`. It currently arrives transitively via `concaveman`
  (which *is* in `Imports`), so the guard works — decide whether to declare it or
  drop the separate check and rely on `concaveman` alone.
- [ ] **[i18n]** The four `jmvcore::reject()` messages are now `.()`-wrapped, but the
  ~100 user-facing HTML strings (welcome panel, interpretation guide, assumptions
  guide, copy-ready summary, notice titles and bodies) are still untranslatable.
  Candidate for `/prepare-translation`; the catalog needs regenerating either way
  now that four new msgids exist.
- [ ] **[ux]** `group_var` and `color_var` permit `numeric`, and both are hard-cast to
  a factor with a discrete palette, so a genuinely continuous variable gets one
  legend key per distinct value. A WARNING notice now fires for both above 10
  levels, which makes the failure visible rather than silent. Tightening
  `permitted:` to `factor` would be stronger but would block legitimate
  integer-coded groups typed as continuous. Decide deliberately.
- [ ] **[results]** The stale-panel bug fixed in hullplot is latent across its siblings.
  `jjscatterstats.r.yaml` declares `todo`, `presetInfo`, `explanations`, `warnings` and
  `plot2` with **no `clearWith` at all**, which is exactly the shape that left hullplot
  showing a previous variable selection's results underneath the "select your variables"
  welcome panel. Sweep the `Continuous vs Continuous` subgroup (`jjcorrmat`, `jscattermore`,
  `jjscatterstats`, `robustcorrelation`) and then the rest of JJStatsPlot.
- [ ] **[stats]** hullplot's outlier detection is a **marginal** 1.5 x IQR rule applied to X
  and Y separately, then unioned. The output panel now says so explicitly, which closes the
  misleading-label problem, but the rule still cannot see a point that is unusual only in its
  X-Y *combination*: on a perfectly correlated cloud a point at marginal z = (1.19, -1.23),
  visibly outside its hull, is reported as "0 potential outliers". Switching to a per-group
  Mahalanobis distance against a chi-square(2) cutoff would match what the plot shows and is
  roughly four lines, but it changes what "outlier" MEANS in a clinical output, so it is a
  deliberate statistical decision rather than a bug fix. Decide before the next release.
- [ ] **[hygiene]** Four stale editor/agent backups are sitting in `R/`
  (`decision.b.R.20260829-002026.bak`, `jjdotchart.b.R.bak-20260907-131327`,
  `jjpiestats.b.R.bak-20260907-073841`, `jjpiestats.b.R.bak-20260907-100147`). `R CMD build`
  only collects `.R/.r/.q/.s/.S` so they are inert, but they are easy to commit by accident.
  Delete them or add the pattern to `.gitignore`.
- [ ] **[build]** `jjbarstats`, `jjdotplotstats`, `jjwithinstats` and `lollipop` have a
  committed `.h.R` whose `version = c(...)` is AHEAD of the `version:` in their
  `.a.yaml` (1.0.10 / 1.0.9 vs 1.0.8). Any `jmvtools::prepare(".")` silently
  rewrites those four headers *down* to 1.0.8 — it did so during this session and
  the change was reverted as out of scope. Either bump the four `.a.yaml` versions
  or accept the downgrade, but the drift will keep reappearing in unrelated diffs
  until one of the two is done.
- [x] **[data]** DONE 2026-09-08. Five bounded columns in two `jjscatterstats_*` demo
  datasets held biologically impossible negative values (56 values total): a negative Ki-67
  labelling index, a negative PD-L1 TPS, negative tumour mutational burden. Root cause was
  two-fold in `data-raw/jjscatterstats_test_data.R`: some columns were never clamped, and
  two that WERE clamped at creation had the clamp undone by a later `case_when` that
  subtracted from them. Fixed with `pmax`/`pmin` at the right point (percentages bounded
  0-100, rates/scores at 0). Verified: the four unaffected datasets regenerate
  content-identical (clamping consumes no RNG), every designed correlation moves by at most
  0.009, and `R/data_jjscatterstats_docs.R` now documents the real ranges.
- [ ] **[docs]** Every `vignettes/<fn>_documentation.md` ("Feature Mapping Specification",
  75 of them) is an UNFILLED template. All 37 rows of the jjscatterstats one read
  `X | UI Control X | self$options$X | Output item / Table` -- the option name restated four
  times, with a constant "Target Result Item" column -- so the table carries nothing that
  `<fn>-documentation.md` does not already give with types and descriptions. Worse, each ends
  in a pre-ticked "Verification Checklist" asserting the backend "references all declared
  options safely" and that results "correspond to populated output containers"; for
  jjscatterstats both claims were false on 2026-09-08 (the ggpubr panels hard-errored on any
  non-syntactic column name, and .plot3 ran a different statistic than its label declared).
  A checklist that ticks itself is worse than none. Either teach `/document-function` to fill
  the mapping from the real `.u.yaml`/`.b.R`/`.r.yaml` wiring, or drop the artefact -- but it
  is a module-wide decision: `README.Rmd` links `<fn>_documentation.html` for every function,
  so deleting the files without updating those links breaks the published site.
  (NOT a jjscatterstats duplicate: `-documentation.md` and `_documentation.md` are two
  distinct `/document-function` outputs and all 75 functions carry both.)

## From /check-function pathsampling (2026-09-09)

- [ ] **[test-infra, module-wide]** The generated test template is wrong in two ways, in ~195
      `tests/testthat/test-*.R` files. (a) `expect_true(is.list(model))` and
      `expect_true(inherits(model, 'jmvcoreClass'))` — a jamovi analysis returns an R6
      `<fn>Results` object (`Group` / `ResultsElement` / `R6`); both assertions are always
      FALSE. (b) The "Verify and Export OMV" block calls `jmvReadWrite::write_omv(model, path)`,
      but `write_omv()`'s first argument is `dtaFrm`, a *data frame* — passing a results object
      always errors with "Input data are either not a data frame or have incorrect dimensions".
      These stay invisible wherever the analysis crashes earlier in the same `test_that()`.
      Fix the generator, then re-emit. Corrected in `test-pathsampling.R` only.
- [ ] **[generated]** 61 `R/*.h.R` files still carry `version = c(1,0,8)` while DESCRIPTION is
      1.0.81. `jmvtools::prepare(".")` refreshes them all; reverted here to keep this change set
      scoped to pathsampling.
- [ ] **[i18n]** `R/pathsampling.b.R` has zero `.()` translation calls — every user-facing
      string is untranslated. Run `/prepare-translation pathsampling`.
- [ ] **[cleanup]** `pathsampling.b.R` is 4.9k lines with a ~3.8k-line `.run()`; the
      `.styleConstants` + `.buildStyle` layer costs ~350 lines of plumbing to emit CSS that a
      single `<style>` block would carry. See the ponytail-review notes from the same session.
- [ ] **[stats, module-wide]** `VGAM::Coef()` (capital C) returns parameters on the NATURAL
      scale; only `coef()` (lowercase) is on the link scale. `pathsampling` applied
      `logitlink(inverse = TRUE)` on top of `Coef()`, double-transforming every beta-binomial
      mu and rho (mu 0.481 reported as 0.618; rho, being in [0,1], always squashed into
      [0.5, 0.731], so zero overdispersion read as 0.5). Fixed here — grep the rest of the
      module for the same pattern: `grep -rn 'logitlink(.*Coef(' R/`.
- [ ] **[feature]** `appendVariables` / `appendPrefix` were removed: `enhanced_data` was computed
      and discarded (the file's own TODO said so), and the block sat inside
      `.populateOmentumAnalysis()` referencing `.run()` locals, so it could never have worked. A
      differential run confirmed zero observable effect. To do this properly jamovi needs a
      `type: Output` option in the `.a.yaml`, which writes columns back to the spreadsheet —
      re-add it that way if the feature is still wanted, and `htmlEscape` the user-supplied
      prefix before it reaches any column-name string.
- [ ] **[dead code]** The `targetConf <= 0 || targetConf >= 1` branch in `.b.R` is unreachable:
      the schema clamps `targetConfidence` to [0.5, 0.99], so both the wrapper and the GUI
      reject out-of-range values first. Harmless defence in depth; delete if tidying.
- [ ] **[citations]** `pathsampling` cites 0 references via `refs:` while siblings cite 1-6
      (`waterfall` 1, `decision` 5, `survival` 5, `crosstable` 6). Tomlinson 2007, Pu 2021,
      Yoon 2025, Malpica 2019, Maglalang 2025, Skala 2015, Ates 2025 and Zhou 2022 all appear
      in the panel HTML but are absent from `jamovi/00refs.yaml`, so they never reach jamovi's
      reference list or any export. Run `/update-refs pathsampling`.
- [ ] **[module-wide]** `compilerMode: tame` is set in neither this module's `jamovi/0000.yaml`
      nor the `meddecide` sibling. The library reviewer checks for it. Module-level decision.

## Out-of-scope findings from the survivalPower release review (2026-09-10)

- [ ] **[refs]** `jamovi/00refs.yaml`: `Schoenfeld1983`, `lan1983`, `obrien1979`, `pocock1977` have `url: null`.
      Add verified DOIs so analyses can cite the method papers without failing the library gate
      (survivalPower cites `LachinAndFoulkes1986` + `gsDesign` in the meantime).
- [ ] **[plots]** Module-wide sweep for `ggplot(...) + ... + if (cond) { plot <- plot + layer }`: the layer is
      silently dropped while the renderer returns TRUE (found in survivalPower's sensitivity plot).
      Candidates: `grep -nE '\+\s*$' -A3 R/*.b.R | grep -E '^\S+-\s+if \('`.
- [ ] **[lifecycle]** Module-wide sweep for `private$.checkpoint()` inside `tryCatch(error = ...)`: the restart is
      an error-class condition and is swallowed unless re-raised with `if (identical(e$code, "restart")) stop(e)`.
      Only `decisioncurve.b.R` and `survivalPower.b.R` re-raise today.
- [ ] **[i18n]** `jamovi/i18n/*` were not regenerated for survivalPower's renamed titles because the catalogs
      carry other uncommitted edits; run `jmvtools::i18nUpdate()` (no argument) once those are committed.

## stagemigration: review action items applied (2026-09-10)

- [x] Clinical NRI row restored (`threshold = risk_threshold`)
- [x] Time-dependent ROC: timeROC slot indexed by time, `sqrt(SE)` removed, paired `timeROC::compare`, `survival` attached around timeROC calls
- [x] NRI / IDI censoring-weighted (IPCW) with pooled risk tertiles and bootstrap SE; IDI table CI/p-value now populated
- [x] Fine-Gray: Aalen-Johansen CIF columns, complete-case design matrix, coefficients matched by name, fit failures noticed
- [x] Analysis-type skips and analysis failures -> notices; 59 debug `message()` calls removed
- [x] `seed` option (all resampling); added to 131 `clearWith` lists
- [x] Duplicate visibility key, 4 `seq_len` fixes, 92 unused locals removed (formula-string locals kept)
- [x] 11 stray UI controls placed in their groups; action-verb labels renamed; sentence-case control labels
- [x] Dark-theme: 79 low-contrast text colours, 4 white panels, 1 gradient
- [x] Deleted dead `test_stagemigration.R`, `test_stagemigration_minimal.R` (kept `skip_on_cran()`: `devtools::test()` sets NOT_CRAN)
- [x] 132 backend strings wrapped in `.()`; catalogs refreshed (`i18nUpdate` en/tr, `catalog.pot` synced)
- [x] Backend split: `stagemigration.b.R` + `stagemigration-part1..5.R` (R6 chain, identical method source)
- [ ] Turkish msgstr for 1,248 untranslated stagemigration entries (needs clinical translation review)
- [ ] Resync JamoviTest (`Rscript _updateModules.R`) - part files added to its r_files
- [ ] Tooling that reads only `R/<fn>.b.R` (playbook greps, theme_safe_html.py, check_state_guards.py) does not see the part files

Results: corrections suite 39 tests / 118 expectations; test-stagemigration.R 18/26 (NOT_CRAN); rendering contract 4/6; runtime battery (ROC = timeROC, NRI/IDI = helper, Fine-Gray = cmprsk, seed reproducible, formula-string methods populate); `prepare()` and `document()` clean.

## stagemigration: release review (2026-09-10)

- [x] Restored 29 deleted assignments used only inside formulas (Will Rogers, survival-comparison plots, frailty, cut-point, homogeneity); guard test added
- [x] Migration direction: one `.stageDirection()` scale; undefined (with notice) when the two systems' label sets differ; label-based "unchanged"
- [x] Likelihood-ratio table: nested tests through the combined model (was a negative non-nested statistic with another test's p)
- [x] C-index difference: paired variance via survival::concordance(old, new) (was independence / Spearman heuristic)
- [x] Statistical summary: removed hardcoded 0.0178, "[-0.0341, +0.0698]", p = 0.501
- [x] Enhanced LR table duplicated rows; Fisher rows mislabelled; chi-square p "< 2.22e-16"
- [x] RMST, Stage Migration Effect and glossary computed without advancedMigrationAnalysis (tables were empty)
- [x] All-censored cohort message; `curePlateauThreshold` labelled not implemented; glossary white panels theme-safe; harrell2015 url; analysis version 0.0.32
- [ ] User: run `jmvtools::prepare()` then `devtools::document()` (a.yaml version bump; 00refs.yaml url)
- [ ] `git add` R/stagemigration-part1..5.R before committing (listed in Collate)
- [ ] Turkish msgstr for new/changed stagemigration strings; 288 addRow calls outside .init(); advanced tier (~15 min) not exercised end to end

Results: test-stagemigration.R 27 tests / 45 expectations; statistical-corrections 45 / 164; rendering contract 4 / 6; release battery: RMST = survival rmean at module tau, nested LR = anova(), paired C-index CI/p = concordance(old, new), direction/edge cases as specified, no leaked warnings.

## survival_utils.R distribution audit (2026-09-16)

- [x] OncoPath needs only `.medianFollowUp` (swimmerplot.b.R is the sole production caller); r_symbol_files trimmed from 5 symbols, pinned in test-oncopath-library-audit.R
- [x] Generator `deparse(control = "keepInteger")` shipped NA_real_ as logical NA; default control + parse-tree round-trip stop() in `distribute_selected_r_symbols()`
- [x] `_updateModules.R` R-file copy errors now stop the run (were warnings; old generated file stayed and the module still installed)
- [x] `.fmtTimeLabel` uses `base::format` (jmvcore::format returned numeric 25 in the umbrella vs "25.0" in jsurvival)
- [x] Stale expectation `prune_r_files` contains zzz_imports.R removed (test had failed since e020d34d9)
- [ ] USER: run `Rscript _updateModules.R` so OncoPath/jsurvival/JamoviTest pick up the regenerated/updated survival_utils.R
- [ ] OncoPath cannot install: `DESCRIPTION` Collate lists 12 deleted stagemigration*.R files (stagemigration re-routed to OncoPathT); `NAMESPACE` still `export(stagemigration)`; 22 untracked `man/stagemigration*.Rd`. Delete the Collate block + stale Rd, re-document. The updater never touches Collate
- [ ] jsurvival `tests/testthat/test-jsurvival-library-audit.R:3` still lists lassocox (now SurvivalT) -> 6 errors; config still ships lassocox_*.rda to jsurvival
- [ ] `optimalcutpoint` (menuGroup ClinicoPathT) matches no production or JamoviTest pattern, so it ships nowhere
- [ ] JamoviTest stale since 2026-09-10 (TEST: false): old `.defineEventIndicator` text, orphan lassocox/multisurvival/survivalPower .h.R
- [ ] `check_shared_helper_distribution()` scans only .b.R callers (misses companion files, helpers passed as values) and its message tells r_symbol_files modules to use r_files
- [ ] `distribute_selected_r_symbols()`: first-match on duplicate definitions (R keeps the last), config-order emission, no callee-closure check, `definition_name` errors on `pkg::f(a, b)` top-level calls

Results: test-update-modules-dependency-guard 34/0, test-oncopath-library-audit 60/0 (1 skip), test-median-followup 81/0, multisurvival release-review 36/0 + verification 47/0. Temp-copy regeneration: OncoPath survival_utils.R = `.medianFollowUp` only, identical() to umbrella, fallback CI typeof double; `check_shared_helper_distribution` passes, and fails when a `.medianFollowUpText()` call is injected.

## _updateModules redesign: plan -> apply -> verify, owner-named helpers (2026-09-16)

- [x] S0 OncoPath stale Collate removed; `tools/submodule_smoke.R ../OncoPath` PASS (was install failure)
- [x] S1 `_updateModules_plan.R` (registry, exact routing, symbol-resolved helpers, managed-set pruning, diff) + `test-update-modules-plan.R`
- [x] S2 `_updateModules.R` rewritten as a ~80-line driver (`--dry-run`, `--no-install`, `--config=`, module args); apply/build/verify/install in utils; end-of-run summary (modules, analyses added/updated/removed, test/pending lists)
- [x] Four menuGroup categories: production / tests `T` (JamoviTest) / pending `P` / drafts `D`; 59 T analyses moved to P
- [x] S4 helper reorganisation: `survival_utils.R` split (utils-followup/-eventindicator/-formula, multisurvival-formula, survival-competingrisks); renames to `utils-*.R` / `<analysis>-*.R` / `data-*.R`; dead stagemigration-competing-risks/-discrimination, treeProgressBar, tutorial builder deleted; survivalPower_distributions -> tests helper; duplicate `%||%`/wrappers/header copies removed; no @include/Collate
- [x] S5 1,206 lines of retired utils removed (r_files/r_symbol_files/companion/prune/backup/vignette-copy machinery); config is a registry; mirror tool uses the planner; docs/skills updated
- [ ] USER: `jmvtools::prepare()` + `devtools::document()` in the umbrella (0000.yaml menu groups for the T->P move; man/ source headers already regenerated)
- [ ] USER: review + commit umbrella and sibling changes
- [x] Empty JamoviTest (0 T analyses) failed planning (`R/.b.R does not exist`); fixed: empty modules are pruned, reported EMPTY, not built
- [ ] Dead exported helpers (API change, needs NEWS): `enhanced_wrapper_example.R`; 8 in `enhancedROC-errors.R`, 8 in `utils-ihc.R`, 2 in `decisiongraph-utils.R` (lint `naming_pending`)
- [ ] `tools/release_gate.py` / `promotion_screen.py` still re-derive routing from suffixes (now D/P/T-aware); could read the planner instead
- [ ] `DESCRIPTION.backup.<timestamp with spaces>` files in ClinicoPathDescriptives/JamoviTest never match the prune regex
- [ ] Pre-existing failures (identical on HEAD): test-nomogrammer.R 7+1 err; test-outcomeorganizer-audit-2026-09.R "few-events warning ... missing values"

Results: plan tests 32/32; updater dependency-guard 19/19; naming lint 11/11; 21 touched suites 1,420 expectations (only the 2 pre-existing failures). Routing identical to legacy for all 6 modules; helper sets identical to the old r_files for jj/md/js/CPD. Split files' parse trees identical to the originals; umbrella NAMESPACE unchanged after document(). Sandbox (APFS clones): idempotent second run; injected failures stop at verify/build with exit 1.

## diagnosticmeta release review — remaining before release (2026-09-20)

Verdict: **ready after the specified actions**. Statistics independently verified against `mada` 0.5.12 and
`metafor` 5.2.1 to 0.00e+00; all 23 options wired end to end; 359 assertions across 10 files, 0 failures.

- [ ] **USER: `jmvtools::prepare()` then `devtools::document()`.** Two option descriptions - `method` and
      `confidence_level` - are newer in `jamovi/diagnosticmeta.a.yaml` than in the generated
      `R/diagnosticmeta.h.R` and `man/diagnosticmeta.Rd`. The `.r.yaml` `clearWith` addition
      (`bivariate_analysis`) and the five new `refs:` keys are also not yet compiled, so **those two fixes are
      not active in jamovi until this runs**. (The retracted false sentence about the publication-bias path
      never reached the generated files - checked.)
- [ ] **USER: `jmvtools::i18nUpdate()`.** 61 of 238 msgids in the backend are absent from
      `jamovi/i18n/catalog.pot`; 12 of those carry two or more conversion specifiers and need `%n$` or
      order-preserving translation. Verified today: a Turkish run of six configurations produces no error and
      no stray format specifier, and untranslated strings fall back to English cleanly - but a Turkish user
      currently sees a mix (titles translated, the reworded bodies English).
- [ ] **USER: move `menuGroup` back from `OncoPathT` to `OncoPath`**, then re-run `_updateModules.R`.
      `../JamoviTest/R/diagnosticmeta.b.R` is stale relative to the umbrella; OncoPath ships no copy while
      the analysis is routed away.
- [ ] **Manual check in the jamovi app** (cannot be done from R): untick and retick *Bivariate
      random-effects model* and confirm the table refreshes rather than showing the previous fit's cells;
      reopen a saved `.omv` and resize the SROC and funnel plots.
- [ ] `.a.yaml` `version:` is still `1.0.81` although the analysis changed materially today. The updater owns
      this field (`test-oncopath-library-audit.R` enforces it), so it must not be hand-bumped - but the
      release should carry a bump.
- [ ] Module-wide, not this analysis: `compilerMode: tame` is absent from `jamovi/0000.yaml`, and 222 of 390
      `.b.R` files use bare `ggplot2::aes()` column names that are not in `utils::globalVariables()`
      (diagnosticmeta contributes 9). Both are package-level CRAN/library-review items.
      Note 2026-10-17 (meddecide R CMD check): R CMD check never walks R6 method bodies, so aes() names in a
      `.b.R` raise no NOTE and need no `globalVariables()` entry - the list is package-wide, `R/utils.R` ships to
      every module, and each name hides that name's free use everywhere. Only top-level helpers are checked, and
      those should use `.data$` (`R/utils-diagnostic-comparator.R` does now).

## diagnosticmeta deep audit — what the fix pass left (2026-09-20)

`/check-function-full diagnosticmeta` fixed everything it found except the items below. The audit itself
found no wrong numbers: pooled estimates, heterogeneity and Deeks' test reproduce `mada` 0.5.12 and
`metafor` 5.2.1 to 0.00e+00.

- [ ] **Three bare `{ ... }` blocks** in `.performPHMSROCAnalysis`, `.performHeterogeneityAnalysis` and
      `.performPublicationBiasAssessment` - leftovers from removed `requireNamespace()` wrappers whose guards
      were hoisted. They add a full indent level to roughly 550 lines. Deliberately NOT removed: reindenting
      that much would bury the behavioural diff of this pass. Do it alone, as a whitespace-only commit.
- [ ] **`jmvtools::i18nUpdate()` has not run since this session's two passes.** Counted, not estimated:
      `R/diagnosticmeta.b.R` has 237 msgids, 57 of which are absent from `jamovi/i18n/catalog.pot`, and 55 of
      those 57 were added by the release pass and this audit pass. Turkish falls back to English for them, with
      no runtime risk today (every msgid that IS translated passes the sprintf-compatibility check, including
      the two GT00 zero-cell sites, which use positional `%n$`). **12 of the 55 carry two or more conversion
      specifiers**, so when they are translated the translator must either keep the order or use `%n$` -
      that is the failure mode that killed `ihcheterogeneity` in Turkish. Check those twelve specifically
      after the catalog is regenerated. The Turkish coverage claim in `vignettes/testing_diagnosticmeta.md`
      stays qualified until this runs.
- [ ] **`.r.yaml` and `.a.yaml` changes need `jmvtools::prepare()`** before they take effect: the
      `bivariate_analysis` addition to `bivariateresults.clearWith` and the five new `refs:` keys live in the
      generated `.h.R`/`0000.yaml`, which this pass did not touch. The guard for it is a source-level
      assertion in `test-diagnosticmeta-audit-fixes.R`, not a runtime test.
- [ ] **`.u.yaml` grouping**: `show_individual_studies` sits under Analysis Options, `show_plot_explanations`
      under Visualization Options, and the other three display toggles under Reporting Options - three homes
      for one family. Left alone because moving controls between panels is a UI change users will notice.
- [ ] Manual check in the jamovi app: untick and retick **Bivariate random-effects model** and confirm the
      "disabled by user option" footnote is gone (needs `prepare()` first), and reopen a saved `.omv` to
      confirm the gated panels come back when their boxes are ticked.

## diagnosticmeta release review — findings NOT fixed (2026-09-20)

**Update 2026-09-20 (`/fix-function diagnosticmeta --apply`): every D-finding in this section is now
closed.** D15 turned out to have been addressed by an earlier pass (the panel's lead-in already disowns
the bands and points to the prediction region) and D26 by the disclosure added in the audit pass; the
other nine were fixed here. Each carries a regression test in
`tests/testthat/test-diagnosticmeta-audit-fixes.R`; six of the new blocks fail on the pre-fix backend.
The three `USER:` items below are unchanged and still required.

29 of the 40 findings from the 2026-09-18 OncoPath audit were fixed (see NEWS, and
`tests/testthat/test-diagnosticmeta-release-fixes.R`). These eleven remain open; none is a wrong number, all
are presentation or interpretation defects. Evidence for each is in
`quality-reports/oncopath-release-2026-09-18/findings.json`.

- [x] D15 (moderate) The Clinical Interpretation panel contradicts the analysis's own I-squared guidance
      (the bivariate note disowns the univariate I-squared; the panel then grades it into bands)
- [x] D16 (moderate) The copy-ready summary and the summary headline give point estimates with no CI, no
      prediction interval and no k - the one block a user pastes into a manuscript
- [x] D17 (moderate) Accuracy bands are stated as fitness-for-use verdicts ("good for screening purposes"),
      which no meta-analysis of accuracy alone can support (needs prevalence and the cost of each error)
- [x] D22 (moderate) The normal-approximation Reitsma model is biased with sparse or zero-cell data; no
      exact-binomial alternative is offered and no caveat is given
- [x] D28 (moderate) Meta-regression table: unlabelled logit scale, no reference category named, no CI, and
      the intercept row reads like a covariate effect
- [x] D29 (moderate) Pooled results table does not state the confidence level, the number of studies or the
      number of participants
- [x] D30 (minor) Heterogeneity and PHM tables build their fixed row sets in `.run()` with
      `deleteRows()` + `addRow()`; per the repo convention those belong in `.init()`
- [x] D31 (minor) Measure names are spliced into translatable sentences (`sprintf(.("%s meta-regression..."),
      measure)`) - the splice is not on the DEFERRED list, so word order is wrong in some languages.
      Note: this pass ADDED four such sites in `fit_meta_regression` (D12 fix); fix them together
- [x] D33 (minor) Forest-plot explanation says "Higher on Y-axis = higher study estimate" while rows are
      ordered by the mean of sensitivity and specificity
- [x] D34 (minor) Plot explanation panels describe forest and funnel features that are not drawn
- [x] D35 (minor) Panels refer to output that is not shown (funnel explanation with no funnel plot; the
      basic summary points to tables that are switched off)

Also open, from this pass rather than the audit:

- [ ] `jmvtools::i18nUpdate()` has not been run since these fixes: roughly 40 new or changed msgids in
      `R/diagnosticmeta.b.R` are not in `jamovi/i18n/catalog.pot` or `tr.po`, and 51 pre-existing ones were
      already missing. Turkish output falls back to English for them (no runtime error - all 233 msgids that
      ARE translated pass the sprintf-compatibility check, including the two GT00 zero-cell sites, which use
      positional `%n$`)
- [ ] `menuGroup: OncoPathT` - move back to `OncoPath` and regenerate OncoPath when testing is finished
- [ ] Manual check in the jamovi app: reopen a saved `.omv` and resize the SROC and funnel plots (the funnel
      renderer now fits its own regression line from state; the SROC curve is clipped at `.run()` time)

## swimmerplot — `/check-function --profile release`, 2026-09-20

**Verdict: NOT release-ready.** The 2026-09-18 audit filed 49 findings (S00-S48). A five-way triage
against the current file this session found **47 still open**; S46/S47 (the ggplot2 `size=` deprecation)
had been fixed earlier. This pass fixed the critical one and the worst of the censoring cluster and left
the rest — 44 findings — open. They are listed below so the next pass does not re-triage them.

**Fixed and verified this pass** (regression tests in `tests/testthat/test-swimmerplot-check-fixes.R`,
all three blocks fail on the pre-fix file):

- [x] **S00 (critical)** — above 1000 rows the data.table fast path seeded `censor_value`/`group_value`
      with a bare logical `NA`, so one patient with a missing censor or group value killed the ENTIRE
      analysis: no plot, no tables, and the user saw data.table's internal message
      "Column 6 of result for group 2 is type 'double' but expecting type 'logical'". Reproduced exactly,
      then fixed with a typed NA (`x[NA_integer_]`). `response_value` was already `NA_character_`, which is
      why a missing response never triggered it.
- [x] **S05 (major)** — censoring coded 1/2 (survival::Surv's convention) was read as ALL events: the
      reverse Kaplan-Meier was abandoned and the median follow-up came out ~50% low in silence. Both
      codings now return 30 on the audit's 10-patient example, matching `survival::survfit` exactly.
- [x] **S04 (partial)** — the 1/2 half is fixed and the inferred convention is now disclosed in a notice
      (0/1 and 1/2 each say which value was read as the event). **Still open:** a Yes/No or TRUE/FALSE
      column whose semantics are inverted (an 'Ongoing' flag where Yes means still on treatment) is still
      read with the wrong polarity — that needs the user to state the meaning, not a better guess.

**Update — response-rate cluster closed (2026-09-20).** S01, S02, S06, S20 and S38 are fixed and
carry regression tests in `test-swimmerplot-check-fixes.R` (all three new blocks fail on the pre-fix file).
The denominator decision, taken from RECIST 1.1 section 4.9.1 read verbatim from the guideline PDF:

- **ORR/DCR now divide by every patient in the analysis**, not by the CR/PR/SD/PD "evaluable" subset. NE,
  unrecognised labels and unrecorded responses stay in the denominator as non-responders. On the audit's
  12-patient cohort ORR went 44.4% (4/9) to 33.3% (4/12) and DCR 77.8% to 58.3%. **Rates can only fall or
  stay equal — a user who published a number from an earlier version will find it lower.**
- Per-category rows, the Fisher group test and the copy-ready sentence now use that same denominator, and
  each summary row carries its own `n/N` so the page can be reconstructed by hand (printed percentages round
  independently and need not sum to exactly 100; the counts do).
- Best overall response stops at the first PD, ordered by episode start time. Four patients who all
  progressed before a later CR/SD went from ORR 50% / DCR 100% to 0% / 0%.
- Deliberately NOT done, recorded as decisions: response confirmation and an SD minimum duration (this
  analysis has no assessment-date semantics, so either would be a silent assumption), and an iRECIST option.

**Update — group-comparison cluster closed (2026-09-20).** S08, S09, S10, S11, S12, S24 and S34 fixed,
with regression tests in `test-swimmerplot-check-fixes.R` (all three new blocks fail on the pre-fix file):

- The odds ratio **names its direction and carries its interval**: `OR (B vs A) = 13.25, 95% CI 1.31 to
  239.40`. It was a bare `OR = 1.30` built by `table()` on a CHARACTER group, so the rows sorted
  alphabetically and renaming a group inverted the estimate; `fisher.test`'s own CI was computed and thrown
  away. The 2x2 is now built on the user's factor level order with a fixed outcome-column orientation. The
  direction was verified numerically rather than reasoned: with rows = groups and columns = (non-responder,
  responder), `fisher.test` estimates row 2 relative to row 1.
- Per-group counts (`A: 2 of 10 responded (20.0%)`) now sit beside the test, so it can be checked against
  the rates above it.
- S08/S09 were closed by the denominator work: the test and the reported ORR now use the same rule (all
  patients with a group; NE, unrecognised and unrecorded responses are non-responders).
- The low-cell warning only describes a test that actually ran, and a table that cannot be tested says why
  instead of appearing empty. A degenerate 2x2 (every patient a responder, or none) is now screened out
  rather than running a meaningless test - a case the fixed column orientation would otherwise have created.

**Update — censoring / follow-up cluster closed (2026-09-20).** S03, S04, S07, S14, S17, S18 and S19
fixed, with regression tests in `test-swimmerplot-check-fixes.R` (all four new blocks fail on the pre-fix
file; the first fixture had to be rebuilt because its two patients shared a follow-up time, which made
swapping their statuses symmetric and the test vacuous):

- **Status now comes from the patient's LATEST episode**, not the last row in the file. It was read with
  `tail()`/`[length()]` in storage order while the arrow's POSITION already used `which.max(end_time)` - so
  re-sorting the same rows moved both the arrows and the reverse-KM median. One helper now serves all three
  sites, and the result matches `survival::survfit` computed from latest-episode statuses.
- **A patient with no censoring value is excluded from the reverse KM**, not counted as a completed
  follow-up. `status %in% "censored"` is FALSE for `NA`, so `as.numeric()` silently made them events and
  biased the median downward; neither existing check counted them. The exclusion is now stated.
- **"No censoring information" is no longer shown when a censoring variable was supplied.** Where every
  value classified and the reversed curve simply never reaches 50%, the row reads "reverse Kaplan-Meier not
  estimable" and the estimator's own `reason` - which had no consumer anywhere in the module - is displayed
  beside it. S03 and S19 are the same defect from different angles and are closed together.
- **An unreadable Custom Reference Date is reported.** It fell through to the same silent offset fallback as
  an empty box, so the reference line was drawn somewhere the user never asked for. The notice names the
  Date Format that was applied, which is what makes an ISO string against dmy data fail.
- S04's numeric half (1/2 coding) closed earlier; its remaining half - a Yes/No or TRUE/FALSE "Ongoing"
  flag read with inverted polarity - stays open below, because it needs the user to state the meaning.

**Update — display-mode cluster closed (2026-09-20).** S13, S16, S28, S29 and S48 fixed, with three
regression blocks in `test-swimmerplot-check-fixes.R` (all three fail on the pre-fix file):

- **Milestone and event times are measured from each patient's own start in every display mode.** The
  tables converted the plot's x coordinate straight to a number, so with "Absolute (use actual start
  times)" a "Median Time" was a study-time POSITION: five patients starting 0/10/20/30/40 whose surgery
  was ~3 months in published 22 (range 3-41) instead of 3 (range 1-4), while the identical timeline
  entered as dates gave 3 in both modes. One rule now covers all four modes - subtract each patient's
  SMALLEST start_time in whatever coordinate system start_time currently uses, which is a no-op under
  Relative. That also retires the `match()` lookup, which re-based a patient's episode-1 milestone on
  whichever episode the file listed first. The two columns are retitled "… from Start".
- **Median and protocol reference lines are withheld on an absolute axis, and the note says why.** The
  suppression was gated on date scales alone, so raw times with Relative off drew "Median: 12.5" off the
  left-hand end of lanes spanning study time 100-256, and protocol lines at 3/6/9/12/18/24 before any
  patient existed - silently, with the validation note hidden. The predicate is now "does x measure
  duration", which keeps the lines when every patient starts at the same time (there the absolute axis
  IS the duration axis).
- **Person-time and follow-up no longer move with the display mode.** Under Relative the times had
  already been rewritten as durations measured from the patient's anchor, and a calendar month measured
  from the anchor is not the same length as one measured from the episode's own start; end-of-month
  cycles summed to 3.98 months relative against 4.02 absolute (calendar answer 4.0207). Both estimators
  now work from the original Date/POSIXct values whenever the relative conversion kept them.

Out of scope, filed here: `patient_data$segment_duration` (set from `.getDurations()` in
`.summarizeByPatient`, then dropped again ~150 lines later) has no reader anywhere - `.getDurations` has
exactly one caller and its result is never used. Dead weight, safe to delete in a cleanup pass.

**Update — silent-loss cluster closed (2026-09-20).** S15, S30, S33 and S44 fixed, with three regression
blocks in `test-swimmerplot-check-fixes.R`. Every one of the file's 19 blocks now fails against the
committed backend and passes against the working copy, so no block in this session's work is vacuous.

- **Event markers outside a patient's window are reported, not just deleted.** They disappeared from the
  plot AND the event table, and the table's percentages were then taken over the survivors: 10 events
  with three Deaths after the last end and one scan before the first start printed "Scan 4 (80%),
  Toxicity 1 (20%)" with no Death row at all. Recording a death after follow-up ends is the normal way
  a death is recorded, so the notice names that case specifically and scopes the table to what remains.
- **The validation panel counts patients.** Every check in `.validateClinicalData` counted rows while
  saying "patients" - six patients on two lines each were told "6 duplicate patient IDs" and "6 patients
  with missing response data (50.0%)" beside a summary that classified all six. Follow-up length is now
  a patient's whole span, a response is missing only when none of that patient's rows has one, and the
  <3-per-category hint tabulates the same best response every other table uses. Each message names its
  denominator ("for 1 of 3 patients"), which also settles the plural.
- **Three silent ways to lose a milestone are disclosed.** A slot above "Maximum milestones" was never
  reached; a blank name skipped a slot that had a variable; two slots sharing a name collapsed into one
  row, so two different 10-event columns read as one "Surgery" of 20. Labels are now resolved once
  before the loop: blank falls back to the variable name, collisions are qualified with it, and each
  case adds a notice.
- **Sort Variable silently beat Sort Order.** duration_desc, duration_asc and patient_id all produced an
  identical picture. The precedence is unchanged; it is now stated when the two disagree.

**Update — option-control cluster closed (2026-09-20).** S21, S22 and S23 fixed, with two regression
blocks in `test-swimmerplot-check-fixes.R`. All 21 blocks in that file fail against the committed backend.

- **Each option now controls what its label says.** ORR and DCR required BOTH "Person-time analysis" and
  "Response analysis", so unticking person-time deleted the headline response rates - while the
  interpretation kept a "Person-Time Analysis: Total person-time ..." paragraph for a table that no
  longer existed. In the other direction, unticking "Response analysis" left the ORR/DCR Fisher tests
  reporting p-values and person-time still broken down by response. Each family is gated by the option
  that names it, in `.advancedMetricLabels`, `.updateAdvancedMetrics`, `.updatePersonTimeTable`,
  `.updateGroupComparisonTests` and `.generateInterpretationOutput`.
- **A visible, empty table says why.** `personTimeTable` and `milestoneTable` were empty and unexplained
  in the DEFAULT configuration. `visible:` now requires the variable each table needs
  (`showEventMarkers && eventVar`, any `milestoneNDate`, `groupVar && responseVar && responseAnalysis`,
  `personTimeAnalysis && responseAnalysis && responseVar`, and `advancedMetrics` on either family), and
  every data-driven early return sets a note giving the reason.
- **The group test asks the option, not the column.** `.summarizeByPatient` always emits a `response`
  column - all NA when no variable was chosen - so the column test passed and the table published
  "A: 0 of 4 responded" for data that records no responses at all.

Needs `jmvtools::prepare()` before it reaches the GUI: the five `visible:` expressions and
`groupComparisonTest`'s `clearWith` are uncompiled. The backend gating is independent of them, which is
why the R-side tests pass either way.

**Update — figure cluster closed (2026-09-20).** S26, S27, S31 and S45 fixed, with four regression
blocks in `test-swimmerplot-check-fixes.R`. All 25 blocks in that file fail against the committed backend.

- **Lanes are coloured by the normalised response label.** They used the RAW factor while every table
  tabulated the normalised one, so a file mixing "complete response", "Complete Response" and "CR" drew
  six colours and six legend keys for the three rows the summary reported. A `response_label` column is
  built once in `.validateAndProcessData`, ordered CR, PR, SD, PD, NE then anything else - clinically,
  not alphabetically, which had put PD between PR and SD.
- **High Contrast no longer destroys the plot above 8 categories.** `scale_color_manual()` with 8 fixed
  values ERRORS at build time when the data has more levels, and the renderer's catch-all turned that
  into the simplified fallback - the whole swimmer plot replaced, silently. Those cases now use Viridis
  and say so. The `.u.yaml` also disables the palette control when no response variable is selected,
  where it did nothing at all.
- **The y axis reads in the sort order, from the top.** ggplot places factor level 1 at the BOTTOM, so
  all four sort orders were upside down: "Duration (Longest First)" put the longest lane last. Patient
  ID also sorted lexicographically (1 10 2 20 3) and now sorts numerically when every ID is a number.
- **The status arrow explains itself.** ggswim's arrow layer maps no aesthetic, so it produces no legend
  key; the only explanation lived in a glossary panel that is hidden by default and does not travel with
  an exported image. A caption is drawn whenever arrows are, and every description now says "censored /
  still at risk at the data cutoff" rather than "ongoing treatment" - any censored or alive status draws
  one.

Not done, and deliberately: `sortOrder` could carry `enable: (!sortVariable)` in the `.u.yaml`, but
negating a Variable option in the binding grammar is unverified here and the INFO notice already states
the precedence.

**Update — diagnostics and cost closed (2026-09-20).** S25 and S32 fixed, with two regression blocks in
`test-swimmerplot-check-fixes.R`. All 27 blocks in that file fail against the committed backend and none
passes, so nothing in this session's work is vacuous.

- **A parsing failure names its cause.** The raw-mode date sniffer knows only YYYY-MM-DD, NN/NN/YYYY and
  YYYY/NN/NN, and only looks at the first three start values, so "1/5/2023" and "15.01.2023" fell
  through to `as.numeric()`, became NA, and died in the validity filter as "end times are >= start
  times" - an ordering message for data containing no numbers at all. Raw mode now counts values that
  were non-blank before the conversion and NA after, quotes one of them, and says to switch to
  Date/Time. Datetime mode separates "the cell was empty" from "this Date Format cannot read it" and
  names the format. And the date-detected branch, which stops the analysis, now adds an ERROR notice -
  previously the only notice on the page was "Time units" while every value came out NA.
- **The timeline export is bounded.** jmvcore's `addRow()` is quadratic in the rows already present:
  measured on a bare Table, 250 rows cost 2.1 s, 500 cost 8.3 s and 1000 cost 32.9 s, with the values
  themselves free (`setRow` on pre-added rows is identical, so there is no cheaper Table API). A
  2000-patient cohort spent 135 s of every run inside that loop. The on-screen export now stops at 500
  patients and says so, naming the full cohort size and that everything else uses all of it.

**Update — clinical wording and presentation closed (2026-09-20).** S36, S37, S41, S42, S43, S35, S39
and S40 fixed, with six regression blocks in `test-swimmerplot-check-fixes.R`. All 33 blocks in that
file fail against the committed backend and none passes.

- **The glossary states RECIST 1.1.** PD read ">=20% increase in sum of target lesion diameters" - no
  nadir reference, no 5 mm absolute increase, no new lesions, all three of which section 4.3.1 requires.
  SD named no reference point and CR omitted the <10 mm short-axis node rule. The panel now also says
  that PR is measured against BASELINE while SD and PD are measured against the nadir, that the category
  shown is the best overall response over target, non-target and new lesions, and cites Eisenhauer 2009.
- **A half-reached follow-up interval is kept.** The CI cell was blanked whenever EITHER bound was NA,
  and with a reverse Kaplan-Meier the upper bound routinely is not reached: survfit's "28 (95% CI 22 -
  NA)" printed as an empty cell, discarding the useful half. `.followUpCIText()` prints "22.00 - NR",
  and the copy-ready sentence now carries the interval it had always computed and dropped.
- **Person-time by response is labelled for what it is.** Follow-up Density is exactly 100/Mean Time in
  the same row, which the note now says, and splitting follow-up by BEST response is the textbook
  guarantee-time bias, which nothing warned about. The note names it and points at a landmark or
  time-dependent analysis.
- **The static panels are theme-safe.** 20 headings and paragraphs carried fixed hues measuring 1.73:1
  to 2.58:1 against the dark background - under WCAG's 4.5:1 floor. Hue is kept only in borders and
  translucent tints.
- **The time unit is translated.** `self$options$timeUnit` is the option key, spliced into 16 translated
  sentences, so each one translated while the unit stayed English - the failure only a non-English user
  sees. `.timeUnitWord()` serves display; lubridate keeps the key. Markup is also out of all five msgids
  that carried it.
- **The plot state carries only what the renderer draws from.** It held the whole `stats` list, with a
  row per patient in `patient_summary`, plus `interpretation`, which no renderer reads: 0.30 MB at 2000
  patients, written into every .omv and read back on every resize. Now 0.13 MB and four scalars.

**All 49 audit findings are closed.**

**Still open — 0 findings.** Severity counts from the audit:

*major (15)*

- [x] S01 — Headline ORR/DCR (Advanced Metrics and copy-ready manuscript text) use a 'RECIST-evaluable' subset, which RECIST 1.1 section 4.9.1 says conclusions must not be based on
- [x] S02 — Best overall response counts responses recorded after progression
- [x] S03 — Follow-up row says 'no censoring information' when a censoring variable was supplied, and the fallback reason is thrown away
- [x] S04 — Censoring/status coding is guessed: 1/2 coding and Yes/No or TRUE/FALSE 'ongoing' flags silently give wrong arrows and a wrong median follow-up
- [x] S06 — Three different response denominators in one output: summary rates, the ORR row and the Fisher tests do not reconcile
- [x] S07 — A Custom Reference Date that cannot be parsed silently falls back to 'earliest start + Custom Reference Time', including the description's own example format
- [x] S08 — Fisher ORR/DCR group test uses a different denominator than the ORR/DCR it sits beside
- [x] S09 — The group comparison Fisher tests count NE and unrecognised responses as non-responders, while the reported ORR/DCR exclude them
- [x] S10 — Group-comparison odds ratio: direction fixed alphabetically and never stated, no CI, no per-group rates, so Drug 70% vs Placebo 10% prints 'OR = 0.06'
- [x] S11 — Group-comparison odds ratio has no reference group, no CI, and flips with group names
- [x] S12 — Fisher odds ratio is printed without its direction
- [x] S13 — Milestone and event 'Median Time' change meaning with the display mode
- [x] S14 — Per-patient censoring status depends on row order, not on the latest episode
- [x] S15 — Event markers outside a patient's start-end window are dropped from the plot and the event table without any notice
- [x] S16 — In raw mode, switching timeDisplay to 'absolute' turns the milestone and event 'Median Time' into a raw axis position

*moderate (18)*

- [x] S17 — Missing censoring status is silently treated as a terminal event in reverse KM
- [x] S18 — Median follow-up fallback says 'no censoring information' when a recognised censoring variable was supplied, and the computed reason is never shown
- [x] S19 — A supplied censoring variable is labelled 'no censoring information' when reverse KM is not estimable, and the reason is hidden
- [x] S20 — Summary '<X> Rate (%)' rows use a different denominator from ORR/DCR
- [x] S21 — Person-time and response options do not control what their labels say
- [x] S22 — Group Comparison, Person-Time and Milestone tables can be visible but empty with no explanation, including in the default configuration
- [x] S23 — Unchecking 'Response analysis' still reports ORR/DCR Fisher tests and person-time by response
- [x] S24 — Low-cell Fisher warning appears when no Fisher test was run
- [x] S25 — Timeline Data export takes 34 s at 1000 patients and 135 s at 2000 (quadratic growth)
- [x] S26 — Lane colours use raw response labels while every table uses normalised labels, so one category gets several colours
- [x] S27 — 'High Contrast' palette with more than 8 response categories replaces the whole plot with the simplified fallback
- [x] S28 — Raw times with absolute display: Median and Protocol reference lines are drawn at duration values on the absolute study-time axis
- [x] S29 — Median/protocol reference lines are placed at duration values on a raw absolute axis
- [x] S30 — Data-quality messages count rows as 'patients': multi-episode data reports '6 patients with missing response (50%)' when none are missing
- [x] S31 — Sort orders read in reverse top-to-bottom, and Patient ID sorting is lexicographic
- [x] S32 — Unrecognised date text in raw mode, and unparseable dates in datetime mode, get error messages that point to the wrong cause
- [x] S33 — Milestone and sort options are silently truncated, skipped or overridden
- [x] S34 — Group-comparison table is shown but empty, or quietly drops the ORR row, with no explanation

*minor (12)*

- [x] S35 — Fixed text hues in the Instructions, Glossary and About panels are unreadable in one of the two themes
- [x] S36 — Clinical glossary misstates RECIST 1.1 PD (and CR/SD) definitions
- [x] S37 — Glossary PD definition is incomplete against RECIST 1.1
- [x] S38 — Summary 'CR/PR/... Rate (%)' rows use all patients as denominator, contradicting the ORR row and the notice on the same page
- [x] S39 — i18n: untranslated option key spliced into every translated sentence; HTML inside 5 msgids
- [x] S40 — Plot state carries the per-patient summary and other data the renderer never reads
- [x] S41 — Person-time by best response: 'Follow-up Density' is exactly 100/Mean Time, and there is no guarantee-time (responder-vs-non-responder) caveat
- [x] S42 — The median follow-up CI is blanked when its upper limit is not reached, and the copy-ready text never reports it
- [x] S43 — Reverse-KM CI is dropped when its upper bound is not reached
- [x] S44 — Validation panel counts rows but reports them as patients
- [x] S45 — Arrows have no legend key and are described as 'ongoing treatment' although any censored/alive status triggers them
- [x] S48 — Datetime person-time still shifts with timeDisplay

Evidence for every one is in `quality-reports/oncopath-release-2026-09-18/findings.json`; the location
line numbers are stale, so re-locate by content.

### swimmerplot — post-audit fixes (2026-09-21)

The `/check-function-full` pass raised five findings (F1-F5); a five-agent research round then found
six more and corrected one of mine. All applied, 38 regression blocks now fail against HEAD and none
passes.

- [ ] **F1 withdrawn, and it was my error.** I bumped `.a.yaml version` to 1.0.82 on the generic rule
      "bump when the analysis changes materially". This repo enforces a stricter invariant instead -
      `test-oncopath-library-audit.R:47` asserts every OncoPath analysis version equals the first three
      components of `DESCRIPTION: Version` (1.0.81.01). The bump turned that test red, so it is reverted.
      The version moves with the PACKAGE release, not per analysis; `_updateModules_config.yaml` already
      names `1.0.82.06` as the next target, so this rides along with that bump.
- [x] **F2** citations. **My audit was wrong**: I reported "zero citations" because my crosswalk only
      inspected per-item `refs` and never looked at the document root - `swimmerplot.r.yaml` already
      carried six analysis-level keys. The real gap was narrower and is now closed: `survival` added at
      analysis level (it is reached only through the shared helper `R/utils-followup.R`, so a package
      scan of the `.b.R` misses it), a new `ClopperPearson1934` entry in `00refs.yaml` for the exact
      binomial intervals (every field verified against Crossref), and item-level `refs:` on the five
      items that actually report a method - plot, summary, advancedMetrics, groupComparisonTest,
      copyReadyReport. The other 13 items stay ref-free deliberately.
- [x] **F3** `STRONG_WARNING` printed as `WARNING:`, so the level had no effect in the output. Now
      `STRONG WARNING:`, matching the two siblings that already distinguish it. `": "` is composed
      OUTSIDE `.()` because the bare words are existing msgids already translated (HATA / GÜÇLÜ UYARI /
      UYARI / NOT) - putting the colon inside would have minted new msgids shipping with empty msgstrs.
- [x] **F4** `advancedMetrics` accumulated duplicate rows on repeated `.init()`. The `rowCount == 0`
      guard used four lines above for `summary` would have been the WRONG fix: this row set is
      option-dependent, and `.run()` fills it with `setRow()`, which REJECTS a missing key - a frozen
      set would abort the analysis rather than merely duplicate rows. `deleteRows()` before the loop
      instead. (An agent read jmvcore's source and the jamovi engine binary to confirm the engine never
      re-enters `.init()`, so this was latent, not live.)
- [x] **F5** three severity channels collapsed into one. `warningNotice` and `validationReport` are
      **retired from the schema**; the Fisher low-cell warning, the absolute-axis reference-line note,
      the custom-reference note and the data-quality block all go through `.addNotice()` now. Side
      effect worth having: **no `setVisible(FALSE)` remains in the file**, so that house rule now holds
      by construction rather than by review.
- [x] **C1** `inst/examples/swimmerplot_example.R` - the SHIPPED example - used 15 argument names that
      do not exist (`milestone1`, `sortBy`, `plotTitle`, `showReferenceLine`, ...) across 19 calls, so
      essentially every call died with "unused argument". Worse than the agent reported: it also passed
      six invalid enum values (`colorPalette = "Set2"`, `dateFormat = "YYYY-MM-DD"`). The whole file now
      executes end to end.
- [x] **C2** the `.run()` reset cleared 4 items; the other 9 were cleared inside their own `.update*()`
      methods, which all run AFTER the four validation early-returns. A spreadsheet edit that breaks
      validation changes no option, so `clearWith` never fires and the error appeared above the previous
      run's fully-populated tables.
- [x] **C3** `summary` never pruned a response row whose category had disappeared. Measured: deleting
      the last SD patient left a stale "SD Rate (2/8)" row with its old value and **the rates summed to
      125%**, contradicting the table's own footnote promising the counts add to the denominator.
- [x] **C5** five `.a.yaml` option descriptions documented behaviour that the last two sessions changed
      (colorPalette claimed to colour groups, referenceLines silent about being withheld on an absolute
      axis, exportTimeline silent about the 500-patient cap, sortVariable silent about overriding Sort
      order, sortOrder silent about being ignored).
- [x] **C6** the missing-variable block in `.init()` was dead: `.run()` blanks `.noticeList` and
      `instructions` and then re-creates both verbatim, and jamovi always calls `.run()` after `.init()`.
- [x] **C8** `interpretation` switches its follow-up estimator on the censoring classification exactly
      as `copyReadyReport` does, but only `copyReadyReport` listed `censorVar` in `clearWith`.
- [ ] **C7 declined** (recorded, not done). Hiding `milestoneTable` when every assigned slot sits above
      `maxMilestones` would mean re-introducing `setVisible(FALSE)`, which F5 just eliminated. That state
      is already explained twice - an INFO notice naming the slot and the cap, and the table's own empty
      note pointing at it.
**Adversarial verification changed four of these.** Six agents were told to REFUTE the applied fixes;
five came back refuted and the regression sweep came back MAJOR. What that bought:

- **C3 shipped a NEW bug in the same class it fixed.** A response level literally spelled `missing`
  produces the key `response_missing` - exactly the key the no-response row used - so the category row
  was added and then silently overwritten. Measured: three patients had no row at all and the rates
  summed to **62.5%**. The no-response row now uses `no_recorded_response`, which `paste0("response_",
  x)` cannot produce.
- **C3's pruning branch was redundant and fired on every run.** `.resetSummaryTable()` at the top of
  `.run()` already leaves only the five fixed rows, so `present` was always empty, the branch always
  fired, and it threw away the five rows it had just been handed. Removed. My regression test passed
  only because it called `.updateSummaryTable()` directly, bypassing `.run()` - it now exercises the
  production path.
- **F4's unconditional `deleteRows()` had its own failure mode.** jmvcore's `Table$deleteRows()` clears
  `.rowKeys` and `.rowCount` but NOT `.rowNames`, so rebuilding to an EMPTY set leaves phantom row names
  that `Table$fromProtoBuf` indexes out of bounds. Now rebuild-if-different, so `deleteRows()` never runs
  on the repeat path at all.
- **The `.run()` blanking loop called `setRow()` on rows that may not exist.** When a selected column is
  missing from a reopened `.omv`, `Analysis$init()` rejects before `.init()` runs, `run()` skips init on
  the error status, and the loop then hit an empty table: "Table$setRow(): rowKey 'median_followup' not
  found", which masks the real cause. Guarded.
- **I had reverted a standing i18n fix.** Splitting `.("<p><strong>Error:</strong> {message}</p>")` into
  `"<p><strong>", .("Error:"), "</strong> "` is precisely what `test-oncopath-library-audit.R:122-123`
  exists to prevent: the house rule is that `.()` wraps a COMPLETE sentence, which outranks the
  "no markup in a msgid" preference that motivated the split. Restored at both sites, and my own S39 test
  - which asserted the opposite - was narrowed to catch FRAGMENTS rather than any markup.
- **C1 was worse than the audit said.** Beyond 15 invalid argument names it also passed six impossible
  enum values, and eight calls supplied `eventVar`/`eventTimeVar` without `showEventMarkers = TRUE`, so
  "Adverse Event Timeline" rendered a plot with zero events. Example 11, titled "Date/Time Format
  Handling", passed `timeType = "raw"` with numeric day columns and never touched the dataset's real
  date columns. All fixed; the file executes and a new test validates names, levels and the event flag.

**Before you run `_updateModules.R`, read this.** All four OncoPath analyses are currently routed to
`OncoPathT`, so OncoPath plans to **0 analyses** and the updater would DELETE eight files from the
sibling - the whole swimmerplot analysis plus the shared `R/utils.R` and `R/utils-followup.R`
(verified with `--dry-run`). Move `swimmerplot` and `diagnosticmeta` back to `menuGroup: OncoPath`
first. The three remaining failures in `test-oncopath-library-audit.R` are this same routing and clear
with it.

- [ ] **OncoPath catalog:** the four severity prefixes (ERROR / STRONG WARNING / WARNING / NOTE) are
      translated in the umbrella `jamovi/i18n/tr.po` but absent from `../OncoPath/jamovi/i18n/tr.po`, so
      until `jmvtools::i18nUpdate()` runs there a Turkish user sees an English prefix on a translated
      title. One new msgid also needs translating: "Small cell counts in Fisher's exact test".

- [ ] **Module-wide follow-up, out of scope here:** 32 of the 34 analyses with a notice renderer collapse
      `STRONG_WARNING` into `"WARNING: "`, exactly as swimmerplot did. Only `jjbarstats` and
      `nogoldstandard` distinguish it. Worth one sweep.

### swimmerplot — /review-function findings, fixed (2026-09-21)

A five-lens review (statistics vs reference implementations, clinical, i18n, architecture, lint) with
every non-minor finding handed to a separate agent told to refute it: **23 findings, 23 held**. All are
now fixed. 180 blocks / 519 assertions pass; the 7 new blocks all fail against the pre-fix snapshot.

**Correctness**

- [x] **Mixed `Date` + `POSIXct` destroyed person-time.** `.asNumericTime()` returned each class's own
      raw epoch unit - DAYS for Date, SECONDS for POSIXct - and all six call sites compare a start
      against an end. Measured **104,106,728 months reported beside a correct Mean Duration of 2.5**;
      truth is 5. `.getDurations`/`.calculateFollowUp` build a lubridate interval on the originals and
      were immune, which is why only one number looked wrong. One scale (epoch seconds) everywhere.
- [x] **Milestones were never checked against the patient's window.** The event path filters and says
      what it dropped; this one never compared a milestone to the timeline. In the module's OWN
      `swimmerplot_test`, **13 of 49** milestone values fall outside it - drawn floating past the end of
      the lane and pooled into the summary median. Markers are kept (a progression after the last
      follow-up line is real) and the reader is now told, with a per-label breakdown.
- [x] **The group comparison printed "0 of 19 responded (0.0%)" for a non-RECIST response**, directly
      contradicting the warning above it that said rates "have been omitted rather than reported as 0%".
      It now applies the same `.responseRates()` guard `.updateAdvancedMetrics` uses.
- [x] **A continuous grouping variable ran silently.** A time column produced a 24-group Fisher test,
      every group "1 of 1 responded". Now a STRONG_WARNING when groups exceed 10 or any has n < 2, and
      patients dropped for a missing group value are disclosed (the note said "over all 24 patients"
      while the ORR above covered 30).
- [x] **An odds ratio of Inf lost its whole interval.** `!all(is.finite(ci))` discarded a finite lower
      bound of 1.20 - the half carrying the evidence. Each bound is formatted independently now, the
      same pattern `.followUpCIText` already used for the reverse-KM median.
- [x] **The implausibility guard covered only days and months**, so weeks and years skipped it
      entirely: the same data under `years` published "median follow-up 332.0 years" with no notice.
- [x] **The capped export shipped the wrong 500 patients** - my own fix from the previous session.
      `.applySorting` sets levels to `rev(ordered_ids)` because ggplot draws level 1 at the BOTTOM, so
      `per_patient[1:500]` took the plot's bottom 500: with the default `duration_desc` that is the 500
      SHORTEST timelines, and **the 100 longest-followed patients were the ones dropped**, under a note
      claiming the order matched the plot.

**Reconciliation and disclosure** - all verified cases where two numbers on one page disagreed

- [x] Summary table: Mean Duration and Total Person-Time are on different definitions (9.33 x 3 = 28
      against a reported 22 on a gapped fixture) and the table carried no note at all unless a response
      variable was selected. It now always carries units and the definition difference.
- [x] Person-Time table rows summed to 50 against a reported 60; the missing patients had no recorded
      response and were named nowhere. Disclosed with the figures.
- [x] "Follow-up Density" interpretation claimed `100 / mean duration`; it divides by mean PERSON-TIME
      (27% apart when patients have gaps).
- [x] Event Marker "Percentage" divides by event RECORDS, not patients - one patient with three markers
      made "80%" out of 2 of 3 patients. Denominator and unit now named.
- [x] A notice promised an evaluable-subset rate "reported beside it"; `orr_evaluable`/`dcr_evaluable`
      were computed and read by nothing. The figures are now printed in the notice itself.
- [x] "Most common response" ignored patients with no recorded response (3 CR + 5 NA read "CR 37.5%"
      beside a summary row saying "No recorded response 62.5") and broke ties silently. Both fixed.
- [x] Copy-ready text said "1 patients" and carried no small-sample caveat, under a heading offering it
      for direct use in a manuscript.
- [x] The status arrow was "ongoing treatment" in three notices and "censored / still at risk" in the
      glossary and plot caption. One name everywhere.
- [x] The reverse-KM interval is survfit's default `conf.type="log"`, never stated, in a column that
      also carries Clopper-Pearson intervals. Named, with the log-log difference called out.

**Performance** - `n = 10 000` went from **91.6 s to 3.7 s**

- [x] The data.table fast path split its own finished one-row-per-patient aggregate into n one-row
      tables purely so the shared `bind_rows()` could reassemble them - 70% of the whole run.
- [x] `segment_duration` was computed for every row and read by nothing; removing it orphaned
      `.getDurations()`, which is gone too.
- [x] The plot state carried 10 patient_data columns where the renderer reads 4 (2609 KB -> 337 KB at
      5000 patients), plus a `colorPalette` field nothing read.
- [x] `.normalizeResponse` was driven element-by-element over every row at four sites (0.93 s vs
      0.010 s per 40 000 values); vectorised.
- [x] ERROR notices rendered LAST, under routine NOTEs. Sorted by severity.
- [x] The catch-all `tryCatch` left a fully-populated Summary table beside its red error box. The
      handler now blanks what it may have written.

**i18n**

- [x] `R/utils-followup.R` has 72 string literals and zero `.()`, and its English `reason` was pasted
      onto a translated sentence. It cannot call `.()` (a file-level helper has no `self`), so it now
      returns a `reason_code` and the R6 caller picks the translated wording. `reason` is kept, so the
      **8 other analyses** that read it are unaffected.
- [x] The raw `dateFormat` key ("ymd") was spliced into three translated sentences while the control
      the user is sent to shows "YYYY-MM-DD" - the class `.timeUnitWord()` already fixed for timeUnit.
- [x] Four exclusion reasons were verb-less fragments glued with "; " inside another sentence's
      parenthesis; now complete sentences.
- [x] Two notice titles ended in a colon, rendering "WARNING: ...:".
- [x] Turkish: the glossary defined **OYO** for ORR while every table printed **ORR**. Made consistent
      on the English abbreviation, which is what Turkish oncology writing uses - **say if you prefer
      OYO and I will switch all of them instead.** Also `Odds Oranı (OO)` -> `(OR)`.

**Not fixed, deliberately**

- [ ] `private$.checkpoint()` is still absent. The review measured 43-116 s runs, but the data.table fix
      took `n = 10 000` to 3.7 s, so the case is much weaker - and every candidate site sits inside the
      catch-all `tryCatch`, which would swallow the restart (it is an error-class condition). Worth
      doing together with narrowing that tryCatch, which is its own change.
- [ ] **85 of 341 msgids are in no catalog** (94 against the shipping OncoPath one) - the text the last
      three sessions wrote. At pure defaults, 21 of 96 strings reaching a Turkish user are English,
      including the notice severity headers. This needs `jmvtools::i18nUpdate()`, below.
- [ ] `release_gate.py` computes only `catalog - used`, never `used - catalog`, which is exactly why
      those 85 pass at "0 blocking". Two-line addition to `check_i18n_catalog_scope`.

### swimmerplot — release review (2026-09-21): READY AFTER MINOR ACTIONS

Gate results for promotion out of `OncoPathT`:

- `tools/promotion_screen.py`: **swimmerplot debt = 0**, and it ranks **1st of 40** candidates
  (score 14.45, wired 1.00, 21 test files, 9 vignettes, 6 refs). Nothing it carries would fail the
  gate on promotion.
- `release_gate.py`: 1 blocking module-wide, and swimmerplot is **not** in it - the FAIL names 23
  shipped Images in advancedraincloud / jjdotchart / jjdotplotstats / jjsegmentedtotalbar /
  multisurvival / oddsratio / singlearm.
- §21 column formats: `pc` and `zto,pvalue`, both valid comma-separated tokens.
- §22 user column name as regex: 5 `grepl` sites, all with HARDCODED patterns and user data only
  ever as the target - clean.
- §20 fabricated statistics: none in swimmerplot.
- 6c case/naming: wrapper calls `swimmerplotClass` and `.b.R` defines it; no case-only duplicate
  paths; no Collate field to drift.
- `tools/ui_harness/render_ui.sh swimmerplot`: renders, `placeholder present = false`,
  `errors = undefined` (no `.events.js`, so the harness is valid here).
- Data flow: 42/42 options read and present in `.u.yaml`; 16/16 result items written; 0 dangling
  `clearWith`; `renderFun: .plot` resolves.

- [x] **§23 plot colours** - the one rule swimmerplot did not follow. `ggtheme` is a parameter of
      `.plot()` and was discarded, and no palette came from `jmvcore::colorPalette(n, theme$palette)`.
      Added a `jamovi (follow global)` level to `colorPalette` and wired it, threading `theme`
      into `.createGgswimPlot()`. **Default unchanged.** Note: no other analysis in this module uses
      `jmvcore::colorPalette` - swimmerplot is the first.
- [ ] **This change is INACTIVE until you run `jmvtools::prepare()`.** The compiled
      `R/swimmerplot.h.R` still carries the four-level enum, so `colorPalette = "jamovi"` is rejected
      by `options$check()` at run time. The regression test for it **skips with that exact reason and
      activates itself** once the header is regenerated - so re-run the suite after `prepare()`.
- [ ] `ggtheme` is still not applied to the plot. That is arguably deliberate: `plotTheme` offers
      ggswim's purpose-built themes and honouring jamovi's global theme instead would change every
      existing figure. Left as a decision for you rather than changed silently.

### swimmerplot — security audit (2026-09-21)

No code-execution vector. Categories A (runtime evaluation), B (string-built calls), C (formula
construction), E (filesystem/process) and F (deserialization) returned **zero matches**. The only
formula in the call graph is the literal `Surv(time_u, cens_u) ~ 1`; there is no `eval`, no
`parse(text=)`, no `system`, no `readRDS`, and no `type: File` option.

**Verified against the jamovi client, not assumed:** the notices panel is `type: Preformatted`, and
the client renders it with `this.$syntax.innerText = e` - `innerText`, not `innerHTML`. So the six
free-text and column-name sources that reach the notices panel are **not** an injection surface, and
the long-standing code comment claiming exactly that is now evidence-backed.

- [x] **CRITICAL (not a security issue, found incidentally): the analysis was completely broken.**
      Five `.r.yaml` `visible:` expressions I wrote earlier this session used a `Variable` option bare
      inside `&&`/`||`. A `.r.yaml` `visible:` is evaluated **in R by jmvcore**, where a Variable is a
      CHARACTER string, so `TRUE && "col"` raises *invalid 'y' type in 'x && y'* and every run halted
      with "Could not resolve". It was inert while `R/swimmerplot.h.R` was stale; your
      `jmvtools::prepare()` at 09:44 compiled it in and broke the analysis. Fixed with
      `length(var) > 0`, the form ~90 working analyses use and not one departs from. **The trap:** I
      validated the pattern against a `.u.yaml` `enable:` precedent, but `.u.yaml` bindings are parsed
      by the CLIENT-side JavaScript evaluator - a different engine with different rules.
- [x] **LOW - group level names reached a table note and the test-statistic cell unescaped.** jamovi
      renders string cells with `renderMode = "rich"` and notes through a markup parser honouring
      `i/em/b/strong/sub/sup`, so a level named `<b>Arm A</b>` rendered bold. Formatting injection,
      not XSS - the allow-list excludes `script`/`img`. Escaped with `jmvcore::htmlEscape`, matching
      the 12 other `setNote` sites in this module.
- [x] **LOW - my third finding was backwards, and the audit corrected it.** I flagged the `deparse()`
      special-case in `.asSource()` as a mixed-style smell. Measured on a column named `weird"name`:
      `.sourcifyOption()` emits `responseVar = weird"name` (unbalanced quote - the exact bug the
      pattern catalog describes), while `deparse()` emits `responseVar = "weird\"name"`. The
      divergence IS the fix; it is now commented so nobody unifies it back into the broken helper.

Three regression tests added. The visible-expression one guards the whole CLASS - it evaluates every
`visible:` in the `.r.yaml` with each Variable set and unset and asserts a length-1 logical - and it
fails on the old form (verified by reverting one expression).

### swimmerplot — after your prepare() + document() (2026-09-21)

Verified post-regeneration: **184 blocks, 554 assertions, 0 failed, 0 errors**, one skip (the
pre-existing `00refs.yaml` DOI defect). `release_gate.py` **0 blocking**; `promotion_screen.py`
swimmerplot **debt 0, rank 1 of 40**; contract test passes; library audit down to the 3 `OncoPathT`
routing failures.

- [x] The five repaired `visible:` expressions are compiled in and the analysis runs again.
- [x] The **jamovi (follow global) palette is now live and verified** - its regression test
      self-activated on regeneration and passes, confirming lane colours track `theme$palette`
      (jmv and spss give different colours; a NULL theme still renders). §23 is closed, not pending.
- [x] One test guard had to be widened: the compiler emits the enum as an `OptionList` block, so
      `"jamovi"` lands several lines BELOW the line naming the option, and a one-line grep never
      matched. It now scans the block.
- [x] **The adversarial payload run found three more cells of the escaping class the first pass
      missed** - the milestone name (a free-text option), the event label and the response label all
      reached table cells raw. Escaped at the TABLE boundary only: the same strings label the plot,
      where an entity would render as visible `&lt;` text. Verified both ways - a milestone named
      `Surgery & Biopsy <2cm>` stays literal in the figure and appears escaped in the table.

This is the argument for the audit's "run the adversarial CSV after any HTML fix" step: the first
escaping pass fixed the site I had reasoned about and missed three the payload found immediately.

### swimmerplot — actions only you can run

- [ ] `jmvtools::prepare()` — the `.a.yaml`, `.r.yaml` and `.u.yaml` changes are uncompiled: the censor
      variable's description, five tightened `visible:` expressions, two retitled columns
      (`Median Time from Start`, `Time Range from Start`), `groupComparisonTest`'s `clearWith`, and
      `enable: (responseVar)` on the palette control — plus, from this round, `version: 1.0.82`, five
      item-level `refs:`, `survival` at analysis level, `censorVar` on `interpretation`'s `clearWith`,
      five rewritten option descriptions, and the **deletion of the `warningNotice` and
      `validationReport` items**. Until it runs, the compiled `R/swimmerplot.h.R` still DECLARES those
      two items — nothing writes to them any more, so they render empty and hidden, but they do not
      disappear from the module until you regenerate.
- [ ] `devtools::document()` after that.
- [ ] `jmvtools::i18nUpdate()` — this pass added roughly 40 new msgids, and the release gate now reports
      62 catalogue entries with no source in this module (25 before). Translate the new Turkish strings.
- [ ] Open a saved `.omv` and resize the plot. The renderer contract is unit-tested, but reopening a
      saved file and re-rendering from the slimmed state is the one path only the app exercises.
- [ ] `menuGroup: OncoPathT` — this pass routed swimmerplot to JamoviTest; move it back to `OncoPath`
      when the work is finished.

## External-audit cross-learning — what the gate now blocks (2026-09-21)

From reading the jamovi library reviewer's audits of four OTHER modules (MetaJam, snowRMM,
CompositeSEM, jYS) and checking every finding class against this codebase. Rules are written up
as `vignettes/jamovi_library_review_guide.md` §20–§24; `tools/release_gate.py` enforces them.

### DONE — 9 shipped renderers that drew from a `private$` field only `.run()` fills

`check_render_private_state` was WARN-only and is now FAIL. All nine are fixed; the gate reports
0 shipped. Regression guard: `tests/testthat/test-zzz-export-path-render-state.R` (18 assertions),
which goes through `Analysis$.createImage()` — the call the engine makes. `image$.render()` takes
a different path and CANNOT show this class of bug.

Verified by reverting both HIGH files to HEAD and re-running: `draw_via_engine()` returned FALSE
(the blank export, reproduced) and the subtitle was NULL; TRUE and present after the fix.

- [x] `jjdotchart:plot`, `:plot2` — validity published into `image$state` (open HIGH, closed)
- [x] `jjdotplotstats:plot`, `:plot2` — validity + subtitle/caption expressions into state.
      Measured first: a statsExpressions subtitle is an ordinary `call`, ~0.9 KB. (open HIGH, closed)
- [x] `multisurvival:plot_adj` — `.adjustedEstimandNote()` is now pure and takes `has_competing`;
      the flag travels in the `plot_adj` state. Was mislabelling a Fine-Gray curve as
      cause-specific survival on export.
- [x] `advancedraincloud:plot` — p-value annotation bundled into state (was silently dropped),
      with back-compat for `.omv` files holding the old bare-data.frame state
- [x] `jjsegmentedtotalbar:plot` — read the private field BEFORE state (backwards); preset now
      travels too, so an exported figure no longer reverts to raw option values
- [x] `oddsratio:plot_nomogram`, `statsplot2:plot` — both were ALREADY correct (they rebuild when
      the cache is empty, which is the export path). The `is.null()` was on a local rather than
      the field, which `check_render_private_state` cannot see. Equivalent one-line rewrites,
      no behaviour change.

NOT in this list and deliberately so: the 14 `.eventRecode` reads in `survival.b.R` / `singlearm.b.R`
are safe — `isTRUE(state$has_competing) || isTRUE(private$.eventRecode$...)` consults state first.
The gate recognises that pattern (§3, "A `private$` field as a *fallback*"); removing the rule
re-flags exactly those 14, so it is load-bearing rather than a convenience.

### Promotion debt — would FAIL the moment a `menuGroup` loses its D/P/T suffix

Not live defects; they ship the day someone promotes the analysis (§24). Counts print at the end
of every gate run. `tools/promotion_screen.py` folds them into its ranking, so a debt-carrying
analysis scores lower as a candidate.

- [ ] 513 malformed `format:` columns — worst: `betabinomialdiagnostic` 43, `hierarchicalbayes` 42,
      `metaanalysis` 31, `flexrstpm2` 31, `timeupdatesurvival` 27, `decisiongraph` 27
- [ ] 190 renderers reading a `private$` cache
- [ ] 47 heavy `setState()` payloads (fitted object or dataset)
- [ ] ~30 methods with a fabricated statistic. `treatmentoptim.b.R` `.compareTreatments` is the
      worst and needs deleting rather than blanking: it writes `statistical_difference =
      "p = 0.032 (significant)"`, `"65%"` etc. as invented narrative. `.getExampleDrugInteractions`,
      `.optimizeDoses`, `.assessSafety` in the same file are the same shape.
- [ ] ~1,479 action-verb / Title-Case control labels (§12) — sweep at promotion, not before

### Not started

- [ ] **Palette (§23).** `jmvcore::colorPalette(n, theme$palette)` is used 0 times; 50 palette
      options across 21 shipped analyses, and 765 renderers already take `theme`. Agreed approach:
      add a "jamovi (follow global)" choice to each picker and wire the renderer, KEEPING each
      analysis's current default so no existing plot changes colour. `R/venn.b.R:1719` (direct
      `RColorBrewer::brewer.pal.info` indexing) is the first site to convert.
- [ ] 124 `setNote()` calls carry >260 chars of tutorial prose — worst `decisioncombine.b.R:1066`
      (1,017 chars), `checkdata.b.R:1493` (771). jYS was told to move these to documentation.
- [ ] `R/timedependentdca.b.R:120,155` and `R/screeningcalculator.b.R:81,107` hand-build jamovi's
      private `jmv-results-notice*` / `jmv-results-item` CSS classes (MetaJam MEDIUM analogue).
      Both unshipped. Use `jmvcore::Notice` or the notices→HTML helper.
- [ ] 79 unused `Imports:` at the umbrella level; several heavy (`sf`, `spatstat`, `shiny`, `MCMCglmm`).
- [ ] 59 dead citations and 16 missing `url:` in `jamovi/00refs.yaml`.

## meddecide release check (2026-09-21: `/check-module meddecide --profile release`)

Full report: `quality-reports/meddecide-check-module-20260921/REPORT.md`.
All 15 production analyses. Fixes applied umbrella-side; regression guards in
`tests/testthat/test-zzz-meddecide-release-20260921.R` (115 assertions, verified to fail
against pre-fix source).

**Fixed this pass**

- [x] `lassologistic` / `agreement`: Output columns written positionally — a row filter saved every
      prediction and every consensus/level-of-agreement label onto a different patient.
      `setRowNums(rownames(...))` at lassologistic:166,354 and agreement:8253,8494.
- [x] `psychopdaROC`: 5 pROC paths were not one-vs-rest — `setdiff(...)[1]` kept one other level and
      pROC silently dropped the rest. Measured 60 of 90 rows used and AUC reported as 1.0000 vs 0.9728.
      One `private$.ovrResponse()` helper now used at all five.
- [x] `psychopdaROC`: `getCell()` returns a Cell object; the Fixed Sens/Spec ROC plot crashed on every draw.
- [x] `agreement`: ICC sample size was a Wald form carrying Walter (1998)'s citation — n=9 where
      Walter gives n=23. Replaced with the log transform + an ICC=1 guard.
- [x] `psychopdaROC`: catch-all `tryCatch` swallowed 6 `jmvcore::reject()` calls, then ran the fallback
      on the same invalid input while claiming pROC. Rejects tagged + re-raised; note names the real path.
- [x] Fabricated statistics: bootstrap AUC 0.5 for single-class resamples; precision/recall/F1 `0` for
      undefined. Both now NA with disclosure.
- [x] `agreement`: mean r / mean rho now Fisher-z averaged (r=(.30,.95): .625 → .790).
- [x] 51 `.()` msgids with braced `\u{XXXX}` escapes → `\uXXXX` (agreement 4, decision 1, decisioncurve 1,
      enhancedROC 20, sequentialtests 25).
- [x] 7 `tr.po` templates reordered conversions without `%n$` — the ROC narrative *errored* in Turkish.
- [x] Notice panels theme-safe in all 6 files (opaque pastel fill + fixed title hue).
- [x] 32 `format: zto` on unbounded columns (a glucose cutpoint rendered `126.0000000`).
- [x] `clearWith` on 10 blinking items (sequentialtests 8, cotest 2); forest-plot + Bayesian-trace
      `addItem` guarded; decisioncurve `ggtheme` ordering; 54 lines of dead YAML.
- [x] `2026-09-16 meddecide.md` audit: 15 findings / 0 responses → 10 done, 2 partial, 3 deferred, 0 open.

**USER — blocked on you**

- [ ] `Rscript _updateModules.R meddecide` was **held**: the tree had unrelated in-flight edits
      (`_build_site.R`, `.Rbuildignore`, `_updateModules_utils.R`, `new_version` 1.0.82.07→1.0.83).
      Until it runs, the shipped module still fails the gate on 4 malformed `format: zto;pvalue`
      tokens in `enhancedROC.r.yaml` and lacks the `psychopdaROC` `is.null(st)` guard.
- [ ] After regeneration: `jmvtools::i18nUpdate()` (133 stale msgids) + a `NEWS.md` heading.
- [ ] Run the 96 testthat files against an `R CMD INSTALL` of the working tree, not `load_all()`.

**Decisions needed**

- [ ] `enhancedROC` ships 20 live checkboxes that compute nothing (b.R:487-506), all confirmed tickable.
      Removing them means removing the `.a.yaml` options too — `prepare()` re-adds any control whose
      option survives — which breaks saved `.omv`.
- [ ] `enhancedROC` `direction: auto` vs `psychopdaROC` `>=`: same data → AUC 0.825 vs 0.175. Fitting
      direction to the data biases every AUC upward (null ≈0.593 at n=20). psychopdaROC's fixed
      direction is defensible; the fix is one line at `enhancedROC.a.yaml:74` and changes saved results.
- [ ] `agreement`: ~19 `error = function(e) NULL` handlers still blank a displayed value with no notice
      (Shapiro-Wilk especially — blank reads as "normality fine"). The file's own TODO line list has drifted.
- [ ] i18n coverage: `cotest` 0/193 and `kappaSizeCI` 0/119 `.()` wraps; `nogoldstandard` leaves its
      non-convergence warning in English; `agreement` splices ~102 English phrases into translated sentences.

### meddecide round 2 — "fix detected issues" (2026-09-21, same day)

Report: `quality-reports/meddecide-check-module-20260921/REPORT.md` (Round 2 section).
24 agents across two orchestrated runs + a hand-repair pass on what adversarial verify caught.

- [x] **enhancedROC 20 dead options triaged.** 5 implemented (`eoRatio`, `calibrationDensity`,
      `decisionImpactCurves`, `bootstrapPartialAUC`, `multiClassAveraging`); 14 commented out in
      BOTH `.a.yaml` and `.u.yaml` with the reason inline. `eoRatio` returns NA when the predictor
      is not already a probability — the fitted glm forces E/O ≡ 1.000, which would have told every
      user their marker was perfectly calibrated on no evidence.
      `harrellCIndex` (= the AUC on a binary outcome) and `optimismCorrection`
      (= internalValidation + bootstrap) are duplicates: commented, not implemented, not deleted.
      The `unimplemented` accumulator and its WARNING are gone — required, because
      `self$options$<name>` RAISES for an option that no longer exists.
- [x] **`direction` default `auto` → `higher`** (`enhancedROC.a.yaml:74`); `auto` still offered,
      description now states the upward bias. enhancedROC and psychopdaROC agree by default.
- [x] agreement: Kendall's W df (19 → the real 16), Fleiss CI provenance, consensus tie-break no
      longer alphabetical, BCa order-independence, PABAK `q` from scale levels, computed
      Bhapkar/Stuart-Maxwell df, nominal factors rejected, pairwise-complete pairwise stats,
      NSA reachable, ~9 silent handlers disclosed.
- [x] decisioncompare: catch-all tryCatch no longer downgrades `reject()`; restart leaves before
      notices serialize; `.checkpoint()` added (there were zero in 2,945 lines); McNemar caveat on
      the table.
- [x] psychopdaROC: 5 renderers apply ggtheme; Wald → Wilson bands; evidence ratio de-Bayesified.
- [x] i18n: cotest 0→130, kappaSizeCI 0→69, decisioncompare 39→312, agreement +183,
      nogoldstandard +33, enhancedROC +23, psychopdaROC +23 `.()` wraps. 0 trap hits after.
- [x] `.gofCells()` de-duplicated into `R/utils-kappasize.R`; updater resolves and ships it.
- [x] **Adversarial verify caught 2 criticals the fixes INTRODUCED** — both "a CI belonging to a
      different statistic than the estimate it decorates": the subgroup table (unweighted kappa2
      estimate + weighted CI) and the inter-rater row (Scott's pi labelled Fleiss' κ with a Cohen's
      kappa CI). Both repaired. Also: a Wilson band still captioned "normal-approximation"; a BCa
      "fix" that was still order-dependent while its note claimed otherwise; a `theme` guard that
      could only ever error; 13 untranslated red-banner strings.
- [x] Round-1 omission of mine: the Fisher-z switch on mean r / mean ρ now carries a table note.

**USER — still blocked on you (unchanged)**

- [ ] `Rscript _updateModules.R meddecide` still HELD — the tree still carries unrelated in-flight
      work (`_build_site.R`, `.Rbuildignore`, `_updateModules_utils.R`, `new_version`).
      Nothing above reaches users until it runs; the shipped module still fails the gate.
- [ ] After regeneration: `jmvtools::i18nUpdate()` (182 stale msgids now) + a `NEWS.md` heading.
- [ ] Run the 96 testthat files against an `R CMD INSTALL` of the working tree.
- [ ] Review the 5 newly implemented enhancedROC analyses on real data before release — they are
      new user-visible statistics, not repairs.

### meddecide — outstanding after the 2026-09-21 validation + fix pass

Deliberately recorded here rather than as `# TODO` comments: the jamovi library reviewer counts
TODO/FIXME markers in the shipped module as an audit finding (`[INFO] Three TODO markers`,
2026-09-16). The 15 shipped meddecide backends still carry exactly those 3 and no more.

**Needs `/update-refs` — method citations with no key in `jamovi/00refs.yaml`.**
`agreement` gained 8 method refs this pass (LandisKoch1977, Krippendorff2004, Shrout1979,
McGraw1996, Koo2016, BlandAltman1986, BlandAltman1999, agresti2013 — all verified to resolve).
These have no key and were left uncited rather than invented, because a `refs:` key absent from
`00refs.yaml` fails the compile:

- [ ] Gwet (2008), Br J Math Stat Psychol 61:29–48 — for `gwetTable` (only the `irrCAC` *software*
      key exists today, which is the very defect VAL-agreement-02 reports)
- [ ] Lin (1989), Biometrics 45:255–268 — `linCCCTable`
- [ ] Lin (2000) / McBride — the Total Deviation Index
- [ ] Byrt, Bishop & Carlin (1993), J Clin Epidemiol 46:423–429 — PABAK
- [ ] Kendall & Babington Smith (1939) — `kendallWTable`. The existing `Kendall` key is the R
      *package*; citing it would repeat the software-instead-of-method defect
- [ ] Robinson (1957), Finn (1970), Light (1971), Janson & Olsson's iota
- [ ] Walter, Eliasziw & Donner (1998) — the ICC arm of `agreementSampleSizeTable`. `Bonett2002`
      exists and is also ICC sample size, but it is a *different formula*; citing it would
      attribute the displayed numbers to a method the code does not run

**Disclosure gap (same family as the notes fixed this pass).**

- [ ] `agreement`: the kappa Wald upper limit is clamped at 1 and the `ci_method` note does not
      say so. At kappa = 0.70 on the validation fixture the unclamped upper is 1.0114 and the
      table shows 1.000. Clamping is correct (kappa is bounded; `psych::cohen.kappa` clamps
      identically) — it is the silence that is the gap.

**Low, from the fix verifiers (each traced, none a wrong number).**

- [ ] `agreement:6152`: the sibling guard for `interIntraRaterInterTable` uses
      `!is.na(x) && !is.finite(x)`, and `is.na(NaN)` is TRUE, so a NaN kappa would skip blanking
      there. Latent — `kappam.fleiss` returns Inf, not NaN, on degenerate data. Widen to
      `is.nan(x) || (!is.na(x) && !is.finite(x))` for symmetry with the path fixed this pass.
- [ ] `enhancedROC:5075`: the interpretation word grades the macro AUC while the number beside it
      is now the Hand-Till pairwise mean — two quantities in one cell.
- [ ] `lassologistic:1971`: the degenerate-score headline is keyed on `cutoff_collapsed`, so the
      collapsed-AND-inverted case renders the collapsed wording.
- [ ] `kappaSizePower:214`: the `outcome == 2L` remedy in the new rare-category block is
      unreachable (swept 5 rater counts × 9 prevalences × 16 kappa pairs).
- [ ] `test-kappasizeci-release-review.R:187`: the narrowed `src[start]` window assumes a msgid
      stays on one source line; `R/kappaSizeCI.b.R:450` is >400 characters, so an ordinary re-wrap
      would break the test.

**Still blocked on regeneration** (unchanged): `../meddecide` carries none of this.

---

## 2026-09-22 — `agreement` independent-review repairs

Seven S1 findings from `development-ideas/agreement-independent-review-2026-09-21.md` were
repaired. `development-scripts/audit_agreement.R` now exits 0 (10/10 PASS, every check
rewritten from a hardcoded verdict into a live assertion), and
`tests/testthat/test-agreement-independent-review.R` adds 51 expectations across 8 blocks.
The 11 direct `test-agreement*.R` suites pass 412/412 with no skips. Remediation detail is
in §8 of the review report.

**Design decisions, not defects — these need a call before anyone implements them.**

- [ ] `agreement`: the proportional-bias test regresses D = X − Y on M = (X + Y)/2, whose
      regressor is built from the same two measurements as the response. Under no proportional
      bias with SD(e1) = 1 and SD(e2) = 4 it rejects in **50 of 50** simulated replicates
      (n = 1000). The existing statistic is now explicitly labelled as an exploratory
      difference-mean association, not a proportional-bias test. A Deming / errors-in-variables
      regression would need a user-supplied variance ratio — a new option and assumption.
- [x] `agreement`: weighted Fleiss kappa is not available. For 3+ raters a weighted request now
      leaves the headline Fleiss estimate blank with an explicit note, while preserving valid
      weighted all-pairs Cohen kappa and naming ordinal Krippendorff alpha / weighted Gwet AC2.
- [ ] `agreement`: TDI's heteroscedasticity claim was removed from the description rather than
      the estimator upgraded. A magnitude-conditional TDI (Lin's regression-based form) is a
      real feature request, not a correction.

**Citations still missing** (narrows the 2026-09-21 list — most are now defined *and* cited).

- [ ] `/update-refs agreement`: **Walter1998** (ICC sample size), **Kendall1939** (Kendall's W),
      **Finn1970**, **McBride2005** (TDI/CCC bands) are neither defined in `jamovi/00refs.yaml`
      nor cited. `Gwet2008`, `Lin1989`, `Byrt1993`, `Krippendorff2004`, `Cohen1960/1968`,
      `Fleiss1971`, `LandisKoch1977`, `Shrout1979`, `McGraw1996`, `Koo2016` and
      `BlandAltman1986/1999` are done.

**Audit findings not individually worked through.**

- [ ] The independent review's **46 S2, 38 S3 and 6 S4** findings. The seven S1s and the S2/S3
      items named in §8.2 (Finn default, proportional-bias confound, LoA coverage label, TDI
      claims, the long-vs-wide data description) are closed; the rest are audit output left as
      proposals.

**i18n — a consequence of this pass.**

- [ ] `jmvtools::i18nUpdate()` has not been run. Rewriting a `.()` msgid orphans its
      translation, and several were rewritten here: both Landis & Koch summary sentences, the
      three rater-bias interpretation strings, and the continuous-data note (which was a bare
      English literal and is now wrapped). Turkish falls back to English for those until the
      catalog is re-keyed.

**Found while fixing, already repaired.**

- Three tests in `test-agreement-arguments.R` (`kendallW`, `robinsonA`, `meanSpearman`) had been
  failing on `master` since some earlier commit. They were not flaky and not caused by this
  pass: all three rank the ratings, a later guard correctly refuses **unordered** factors with
  an explanatory note, and the tests still asserted the pre-guard contract ("a value comes back
  for any factor"). Rewritten to assert both arms — refusal plus note on a nominal factor, a
  finite value on an ordered one. A committed guard contradicting a committed test is worth a
  sweep: other analyses may carry the same shape.

**Two more stale test references, found and fixed in the same pass.**

- `test-meddecide-library-audit.R:145` asserted `config$modes$copy_i18n_files` is TRUE. That
  key no longer exists in `_updateModules_config.yaml`, and `isTRUE(NULL)` is FALSE, so the
  test failed. It was not a regression: the copy became **unconditional** in
  `_updateModules_plan.R:382`, so the flag was redundant and removed. The assertion now checks
  the guarantee (the plan loops over `m$i18n_files` with no gate) rather than the removed key.
- `test-meddecide-library-audit.R:255` read `R/nomogrammer.r`, renamed to
  `R/utils-nomogrammer.R` under the `utils-<topic>.R` helper convention. `readLines()` errored,
  which **aborted the whole `test_that` block** — so the "do not request whole dependency
  namespaces" sweep had stopped covering any file at all, silently. Path fixed; the file now
  reports 101 pass / 0 fail, up from 98 pass / 1 fail / 1 error.

Three stale-test failures in one pass, all the same shape: a test that outlived the code it
described. Worth a sweep of the other `test-*-library-audit.R` and `test-zzz-*` files for
hardcoded paths and config keys — an erroring block reports as one failure while silently
testing nothing.

**Still blocked on regeneration** (unchanged): `../meddecide` carries none of this.

# 2026-09-30 PR review follow-through: merge approved PRs, fix review findings

Acceptance criteria
- The 5 submodule CI PRs (Descriptives#5, jjstatsplot#13, meddecide#18, jsurvival#17, OncoPath#2)
  carry the review polish and are squash-merged.
- #125/#126/#127 branches carry a fix for every confirmed review finding (plus the pre-existing
  defects in the files they touch), executed in R, generated files regenerated (never hand-edited),
  independently verified, follow-up review posted. Not merged (not requested).
- Umbrella master fixes stay UNCOMMITTED in the working tree (maintainer commits); nothing is pushed
  to any master; the maintainer's dirty in-flight files are not touched.

Checklist
- [x] Submodule CI PRs: check reporter, PR-only cancellation, drop no-op inputs, checkout@v5,
      jsurvival file rename, meddecide badge -> push -> CI
- [ ] Squash-merge the five: BLOCKED by the session's permission policy ("merge without review") - merge by hand
- [x] #127: R_PROFILE_USER + Ncpus + cache: always + tests from the source tree -> push -> measure
- [x] #125 fixes (tests, direct LF power formula, .h.R/.Rd, messages, ranges, gsDesign floor, labels,
      dead power option, first test, reject() placement, n rounding, clearWith)
- [x] #126 fixes (regenerated .h.R, asFormula, addRow, tests, pi^2/6, enable binding, LR, docs,
      nits, pre-existing kept-option defects)
- [x] Umbrella: `==`/`!=` enable bindings in 19 .u.yaml (mixedcox handled in #126)
- [x] Umbrella: park-aware meddecide audit test + psychopdaROC case -> mirror to meddecide
- [x] Umbrella: plotmath tokens in the dependency guard -> copy to the 5 siblings
- [x] Umbrella: 4 tests that assume wd = package root (grafify, groupedforest, groupsummary, parallelplot)
- [x] Siblings: OncoPath NEWS 1.0.83.05 + README RECIST/breadcrumb; meddecide irr import;
      Descriptives dataquality mirror
- [x] hullplot: concave hulls via ggforce >= 0.5.0 without concaveman/V8 (only if verified at runtime)
- [x] Verify: harness tests, single-analysis prepare() diffs, guard/audit tests on sibling trees, CI
- [x] Follow-up reviews; Results section below

Working notes
- Disk 17 GiB free, swap ~10/11 GB: sparse `git clone --shared` scratch clones, <= 3 R processes,
  no load_all()/document()/check() on the umbrella.
- Unpushed local commits: umbrella 6, meddecide 2 (+16 dirty), OncoPath 2 (+3 dirty) -> never pushed here.

## Results (2026-10-01)

Reviewed, fixed and independently verified. Every fix was executed in R or in jamovi 28.3's own client
code, and each work item had a separate verifier. Git: PR branches only; nothing was pushed to any master.

Merges were NOT performed: the session's permission policy blocked "merge without review". Merge by hand:
`gh pr ready N -R sbalci/<repo> && gh pr merge N -R sbalci/<repo> --squash`.

| PR | State |
|---|---|
| Descriptives#5, jsurvival#17 | polished; CI green; ready to squash-merge |
| jjstatsplot#13, meddecide#18 | polished; red only until the regenerated test files below are committed in the sibling |
| OncoPath#2 | polished; its last run merged into the old master; master + the OncoPath edits below pass the audit statically |
| umbrella#127 | fixed; green in ~6 min (binary repo + cache + load check + changed-analysis tests); approve |
| umbrella#125 | fixed in 3 rounds (exact LF power, working tests, arms, export-path plots); verified; follow-up review posted (approve) |
| umbrella#126 | fixed in 3 rounds (header, fit, table, pi^2/6, strict date layouts, ordinal contrasts); verified; follow-up review posted (approve) |

Uncommitted working-tree changes left for the maintainer to commit:
- umbrella: 19 .u.yaml with ==/!= bindings rewritten to jamovi's grammar; 19 .u.yaml whose "(...)" suffix
  and label text was read as a binding and never shown; jjhistostats dotted-option event removed and
  events.js fixed; dependency-guard template (plotmath only inside quoting calls) and its regression tests;
  park-aware audit tests (meddecide, OncoPath, jsurvival); hullplot on ggforce >= 0.5.0 without concaveman/V8
  (R, a.yaml, h.R, Rd, DESCRIPTION, _updateModules_config.yaml prune_imports, tests); tests that assumed
  wd = package root, and the defects that exposed (grafify, groupedforest, groupsummary, parallelplot,
  categorize, patientsimilarity, pcacomponenttest, swimmerplot/waterfall validation).
- siblings: guard test (all five); audit tests (meddecide, OncoPath, jsurvival); shipped .u.yaml
  (jjstatsplot 4, meddecide 2, Descriptives 1); hullplot + DESCRIPTION (jjstatsplot); jjhistostats events.js
  (jjstatsplot); dataquality placeholder fix (Descriptives); NEWS 1.0.83.05 + README breadcrumb (OncoPath);
  irr kappa2 import in R/zzz_imports.R + NAMESPACE (meddecide, clears the R CMD check NOTE).

## Follow-ups (logged, not fixed in this pass)

- [ ] ~172 test files assert `inherits(model, "jmvcoreClass")`; jmvcore 2.7.38 has no such class, so every one
      fails when run (generator-template defect; replace with expect_s3_class(x, "<name>Results")).
- [ ] ~30 test files read ../../R or ../../jamovi via test_path() with no source-tree skip (ERROR under R CMD check);
      the source-tree guards also pass in an --install-tests layout (check jamovi/0000.yaml instead of dir.exists).
- [ ] test-clinicopath-descriptives-audit.R hard-codes 14 analyses without guards (same park-awareness fix).
- [ ] simpleSurvivalPower (SurvivalD): interim-analysis table uses the Lan-DeMets spending formula under an
      O'Brien-Fleming label and shows hard-coded statistics; interim_analyses is Number (fractional counts accepted).
- [ ] classicalSurvivalPower: both renderers use theme_minimal() instead of jamovi's ggtheme; two-sided power uses
      gsDesign's one-tail convention (alpha/2 at HR = 1); a vanishingly small non-zero gamma underflows.
- [ ] mixedcox: user-visible strings not yet wrapped in .() (prepare-translation pass before promotion);
      Time Elapsed could get enable: (!tint).
- [ ] hullplot: hull_expand below ggforce's fixed 2.5 mm corner radius (~0.01) trims thin groups and, with labels on,
      can fail the plot; pass radius = min(default, padding) in .plot().
- [ ] Updater: prune_conflicts() cannot see a bare requireNamespace("pkg") probe (a prune entry could silently disable
      a feature); _updateModules_plan.R:455 feeds binary data/*.rda (datadoc rows) to the scanner (459 warnings in the
      jjstatsplot dry run, 4462 in meddecide's).
- [ ] i18n: catalogs (umbrella and siblings) lack the new strings and keep removed msgids until the next
      jmvtools::i18nUpdate(); generated build/js/*.src.js and pkgdown docs/reference refresh on the next prepare()/build.
- [ ] patientsimilarity (umbrella test finding): negative survival times are accepted with no notice.
- [ ] Pre-existing CI noise on umbrella PRs: claude-review fails every run (is_error, no model usage: credentials);
      AppVeyor still attached although no appveyor.yml is tracked.
- [ ] Date parsing across analyses: as.Date(text, format = ...) / strptime read only a PREFIX, so a wrong
      day-month order, dd-mm-yyyy under %Y-%m-%d ('13-04-2016' -> year 13) or a 2-digit year 'parses' and gives
      wrong times with no error. mixedcox (PR #126) now requires the whole value to match the layout; audit the
      other .b.R files that parse user dates: surveysurvival (as.Date/strptime), and via lubridate/anytime/
      as.POSIXct(format=) (check 2-digit years and day-month swaps): datetimeconverter, datevalidator, groupsummary, multisurvival, singlearm, summarydata2, survival, survivalcont, swimmerplot, timeinterval.
- [ ] decisiongraph.b.R:2578 calls calculateMarkovTransitionMatrix, defined nowhere (parked, meddecideExtraD).

## OncoPath pre-release critical review — fixed (2026-10-19)

Source: `../OncoPath/docs/audit/release-review-20261019/README.md` (verdict + disposition). Record:
`quality-reports/fix-oncopath-release-2026-10-19/README.md`. Acceptance: every confirmed analysis finding
fixed with a test that is red on the old code; the four suites green; i18n complete; gate 0 blocking.

- [x] WF-1..5, SW-1..5/7/8/9, IH-1..5 (+ LOW 6-8), DM-1..6/10 fixed; regression files `test-*-release-20261019.R`
- [x] Docs/data: README.Rmd, NEWS, dates, vignettes, stale docs/, `.rda` = `.csv`, re-save checklist
- [x] Verify: prepare/document, 1,033 tests 0 failures, 60 Turkish msgstrs + msgfmt, sweeps 0, Turkish smoke, gate 0 blocking
- [ ] (user) `Rscript _updateModules.R OncoPath`, delete `OncoPath/build/`, `jmvtools::install()`
- [ ] (user) Re-save the five `.omv` per `OMV_RESAVE_CHECKLIST.md`; decide MOD-8 (swimmer status column)
- [ ] (user) OncoPath: `git rm -r --cached docs/audit README.html`; rebuild the site
- [ ] Later release: see "OncoPath — open items for the next release" below

## OncoPath — open items for the next release (after 1.1.0)

Left open by the 2026-10-19 pre-release review. Finding IDs are those in
`../OncoPath/docs/audit/release-review-20261019/review_*.md`, where each has its evidence and a
`repro_*.R`. Unless marked otherwise, each item is a code or documentation change in the umbrella,
then `_updateModules.R OncoPath`. Each needs a regression test that is red first, Turkish msgstrs,
and the gate.

### Statistical (need an oracle check before changing output)

- [ ] **DM-9 (diagnosticmeta): centre numeric meta-regression covariates.** The intercept row for
      `year` reads "logit at year 0" (38.7, SE 109). Centre at the mean and say so, or drop the
      intercept row for numeric covariates. Re-check against metafor KNHA with the centred
      covariate.
- [ ] **DM-7 (diagnosticmeta): PPV/NPV come from the pooled point with no uncertainty.** Add CI
      columns propagated from the logit vcov (delta method). Or, at minimum, add a note pointing
      to the prediction interval when heterogeneity is substantial.
- [ ] **IH-1 refinement (ihcheterogeneity): detect a small scale bias against a noisy
      reference.** With one reading per method, a scale bias b is identifiable only when
      b > 1 + var(ref error) / var(truth), so b = 1.1 is missed (flag rate 0.01-0.02). The margin
      verdict still blocks it. With 2 or more regions, a Grubbs-type error-variance estimate or an
      instrumental-variable slope (another region as the instrument) would identify it. Simulate
      every error regime: ref noisy, core noisy, equal (CHANGELOG 2026-10-19).
- [ ] **IH-6 (ihcheterogeneity): the end-of-range level check holds the comparison mean fixed.**
      The average-difference test uses Fieller. Test the ends on the ratio scale (delta method or
      Fieller on the pair). Today the approximation is only disclosed in the method text.
- [ ] **IH-7 (ihcheterogeneity): compartment tests are unadjusted.** An "exploratory" note is
      shown today. Option: a Holm adjustment across the three compartment tests.
- [ ] **IH-8 (ihcheterogeneity): the verdict ignores the limits of agreement.** The "met" text
      now says it is average agreement only. Option: an "LoA within a clinical limit" criterion,
      as a new option with a default that keeps today's verdicts.
- [ ] **IH-4 follow-up:** add a note when the percentage margin is finer than the scoring
      resolution (low Ki-67, integer percentages).

### Presentation and wording

- [ ] **DM-8 (diagnosticmeta): the DOR bands have no source.** The bands are "excellent > 25,
      good 10-25 ...". Label them an illustrative convention, as the sensitivity/specificity bands
      already are, or remove them.
- [ ] **SW-6 (swimmerplot): event markers from rows excluded by validation are still drawn and
      counted.** Either drop events whose source row failed validation, or say in the exclusion
      notice that event markers are kept (`repro_SW-6.R`).
- [ ] **MOD-14 (0000.yaml text, umbrella `jamovi/0000.yaml` and `jamovi/waterfall.a.yaml`):**
  - The IHC description exposes `bias_margin`.
  - The waterfall menuSubtitle has the typo "SpiderPlot".
  - The waterfall description (`waterfall.a.yaml:26`) and the welcome text (`R/waterfall.b.R:1667`)
    point to a lesion-level RECIST analysis "in upcoming releases". It is unshipped
    (`waterfallrecist` is `OncoPathP`), so drop the promise.
  - The swimmer description is promotional ("complete ggswim integration for professional ...")
    and does not mention ORR/DCR or follow-up.
- [ ] **MOD-18 (references):**
  - Add `ClopperPearson1934` to `waterfall.r.yaml` refs; the entry already exists in `00refs.yaml`.
  - Add `Fieller1954` and `Krouwer2008` to `00refs.yaml` and to `ihcheterogeneity.r.yaml` refs;
    both are cited in the method text.
  - Run `/reference-verifier` on the new entries.
- [ ] **Earlier audit leftovers:**
  - swimmerplot uses `.("no recorded response")` as a category name.
  - diagnosticmeta splices a translated "Sensitivity"/"Specificity" into `%s` at the
    `small_sample_`, `degenerate_` and omnibus notes; these need whole-sentence templates.

### Data and packaging (OncoPath repository)

- [ ] **MOD-8 (user decision): add a status column to `swimmerplot_sample`.** It would show
      arrows, the censoring coding and the reverse-KM follow-up; also fix the three PD patients
      whose progression comes after their first assessment. The full proposal, expected numbers
      and the list of files are in `OMV_RESAVE_CHECKLIST.md` § 4.
- [ ] **MOD-16: `histopathology.rda` ships to OncoPath but no OncoPath analysis uses it.**
  - It holds a first-name column, the Turkish "DOĞRU/YANLIŞ" strings and the typo
    "Golden Standart".
  - Remove it from OncoPath's `data_files` in `_updateModules_config.yaml`.
  - Dataset Rd files should state units and that the data are synthetic.
- [ ] **MOD-13:** delete `OncoPath/inst/extdata/*.omv` (Sep 2025 copies, unreferenced) and
      `OncoPath/build/` before each `jmvtools::install()`.
- [ ] **MOD-11 (advisory):** `mada` is GPL-2-only beside GPL-3-only imports (`ggrepel`,
      `mathjaxr`, `timechange`, `mixmeta`). Mention it in the submission comments, and add `mada`
      to the `check_license` table.
- [ ] **MOD-17:** OncoPath has no DOI of its own; the README now says so. Mint one (Zenodo) at the
      first library release. Every analysis's software reference is still
      `ClinicoPathJamoviModule`.

### Verification not yet done

- [ ] **GUI click-path:** the verdict doc's "Manual GUI click-path" was never driven, because no
      GUI tool was available. Run it after the re-save: examples, the censoring-coding prompt,
      Annotation tracks, Turkish, cold reopen.
- [ ] **diagnosticmeta:** a test for the k >= 10 boundary-correlation sentence. It needs data with
      both tau-squared above 1e-3 and the correlation at ±1.
- [ ] **diagnosticmeta sparse tier:** confirm `>=` at exactly 25% is wanted. With it, the bundled
      `diagnosticmeta_test` (5 of 20 studies) shows the warning; `>` would keep it quiet.
- [ ] **Out of scope here:** the gate's sprintf advisory lists 11 Turkish translations in other
      analyses (pairwise comparisons, Venn, landmark, ...) that fail `sprintf()` in Turkish.

