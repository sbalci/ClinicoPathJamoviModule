# Engineering Lessons Log

Failure modes found during development, how they were caught, and the rule that
prevents them. Newest first. Release notes for users live in `NEWS.md`.

---

## 2027-01-02 — a covariate named "N" emptied the Cox table

### A cleaned name met a column of the package it was passed to

- **Failure mode.** `janitor::clean_names()` turned `N` and `Value` into `n` and `value`, which
  `finalfit::summary_factorlist()` uses for its own columns. `multisurvival` lost its hazard ratio table;
  `survival` and `oddsratio` stopped completely. `terms`, `label`, `all`, `explanatory` and `dependent` did the same.
  A numeric covariate named `value_mean_total` or `value_sd_total` was worse: the table appeared with SD 0.0 and no
  message (the hazard ratios were right).
- **Detection signal.** Running a published model whose nodal stage column was called `N`. The name tests used spaces and
  punctuation, never a short ordinary word.
- **Prevention rule.** Encode names with `jmvcore::toB64()` and show the user's name from the label. Do not keep a list of
  reserved names: each list here had been extended after a bug and was still incomplete. To check an analysis, run it twice
  with one column renamed and compare the whole table, because an error is not the only way to fail.

### The same class in crosstable, from two other packages

- **Failure mode.** `arsenal::tableby()` calls `stats::terms()` on a data frame, which reads `x$terms`: the user's column.
  `$` also matches partial names, so `Terms of use` failed too. gtsummary refuses a grouping variable called `variable`.
- **Detection signal.** The rename sweep, run for every style and every role. A first pass left out the hmisc style.
- **Prevention rule.** Encode once, where the names are cleaned (`.labelData()`), not inside the branch of one engine.
- **Security.** `toB64()` gives only letters, digits, `.` and `_`, so a typed name cannot reach a formula as code. The name
  put back for display is still the user's text: escape it in Html and keep the `<` guard in cells. The two
  `*-column-name*` test files run names that are code and markup.

### A zero-event hazard ratio was hidden for `grade` and shown for `Grade`

- **Failure mode.** In `survival`, `.blankCoxLevels()` looked for the cleaned name in a finalfit table that prints the
  variable's label. The two agreed only when the user's name was already clean, so `Grade` kept a hazard ratio of
  2.4e-09 with p = 0.997.
- **Detection signal.** Encoding every name made the two differ for every variable, and an existing test failed.
- **Prevention rule.** Match table rows on the internal name, and add the label only for display. Test with a name that
  cleaning would change.

## 2027-01-01, evening — leftovers of the jsurvival review

### A deleted helper still had a caller

- **Failure mode.** The OncoPath review work (`7aec33e71`, 2026-12-31) deleted `R/utils-notices.R` once no released analysis used it.
  `wsiaccuracy`, a test analysis, still called both of its functions, so it stopped with "could not find function" from 31 December on.
- **Detection signal.** Its own 16 tests, which nobody ran because the analysis is not in any released module.
- **Prevention rule.** Before deleting a helper, search all of `R/` in the umbrella for its functions, not only the module.

### A text filled with "..." instead of a number

- **Failure mode.** `jmvcore::format(text, list(n = 3))` takes the list as one value. The agreement guide showed "..." for the
  number of raters, and placeholders with an underscore (`{min_n}`) stayed in the text as they were.
- **Detection signal.** The test that forbids calling `jmvcore::format` directly, which had been failing for seven files.
- **Prevention rule.** Use `.fmt(text, n = value)`. A test that is allowed to stay red hides the next fault.

## 2027-01-01, later — jsurvival review (round 15)

### The main results were text inside native tables

- **Failure mode.** Four analyses showed `1.45 (1.10-1.92, p=0.009)` in one cell, and Time Interval Calculator gave its mean and
  limits as lines in a panel. The module had been converted from HTML to native tables in November and every check passed.
- **Detection signal.** The reviewer. Our checks looked for `<table>`, not for text in a native cell.
- **Prevention rule.** Estimate, limits and p-value are number columns (review guide, section 32). Three checks block a release.

### Our guide showed the fault as the example

- **Failure mode.** The tables guide had the combined cell in two examples and the results guide allowed `columns: []`.
- **Detection signal.** Searching the guides for the reported pattern.
- **Prevention rule.** Correct the example on the same day as the code.

### A count was going to appear as "26.0"

- **Failure mode.** The new Time Interval summary had counts and means in one number column.
- **Detection signal.** Reading the helper's own doubt in its report, next to finding 6 of the review.
- **Prevention rule.** Counts have an integer column. Tests on values do not show how jamovi prints them.

### The umbrella almost kept an old helper file

- **Failure mode.** The copy script compared the result with my prepared base, in which one shared helper had already changed. The
  new helper never reached the umbrella, where the tables that use it would have stopped.
- **Detection signal.** The umbrella gate, through an old number format in that file. The tests ran on a copy that had the new helper.
- **Prevention rule.** Compare with the last commit, not with a prepared base, and run the main tests in the real repository after copying.

---

## 2027-01-01 — ClinicoPathDescriptives review (round 14) and seven older bugs

### An open design question went into a submission

- **Failure mode.** Cross Tables and Table One showed the HTML of gtsummary, arsenal and tangram as their main result. The
  review guide said so and called it "a design decision that has not been taken". The library refused the update.
- **Detection signal.** The reviewer. The check looks for HTML in our source, and there the package writes it.
- **Prevention rule.** The native table is the default for every style and the styled one a checkbox, off. Ask about open
  decisions before a submission (review guide, sections 18 and 26).

### The same explanation panels stood in three other modules

- **Failure mode.** ClinicoPathDescriptives was fixed while twelve such panels in jsurvival, meddecide and jjstatsplot were
  only listed. Another one was not on the list, because the check reads titles and did not know "Understanding ...".
- **Detection signal.** Listing every text panel without a checkbox by hand, instead of reading the check's own list.
- **Prevention rule.** Before hiding a panel, move any caution in it to a notice. `check_always_panels` blocks a release now.

### Old options stayed in the panel as controls that do nothing

- **Failure mode.** Options kept for saved files (`excl`, `orient`, `decimal_places`) still had a control.
- **Detection signal.** The reviewer ticked one and got a warning that it has no effect.
- **Prevention rule.** `hidden: true` in the `.a.yaml`, no control in the `.u.yaml`. `check_dead_controls`.

### Clearing after validation lost the reason for a refusal

- **Failure mode.** After Survival Analysis for Continuous Explanatory Variable was changed to keep the previous results on
  an input error, the message about unreadable dates was gone: it stood in a panel that a refused run no longer fills.
- **Detection signal.** An older umbrella test.
- **Prevention rule.** The error text carries every warning held so far. Compare the suites before and after such a change.

### An ordered factor was fitted as trends under the names of its levels

- **Failure mode.** Interrater Reliability compared conditions in a mixed model. With an ordered condition variable, R fitted
  linear and quadratic trends, and the table printed them in the rows of the conditions.
- **Detection signal.** Found while matching model terms to laid-out rows.
- **Prevention rule.** `factor(x, ordered = FALSE)` before a model whose rows are named after levels.

---

## 2026-12-31 — rows laid out before the run, in all five modules

### A review rule applied without asking removed a feature

- **Failure mode.** On 2026-12-18 the finalfit style of Cross Tables and the janitor style of Table One became native tables, and
  their styled HTML was deleted. The styled tables are the reason those analyses exist.
- **Detection signal.** The author noticed. No test or check looked for the styled table.
- **Prevention rule.** Add the native table and keep the styled one (review guide, section 26). `# styled-html:` marks it for the gate.

### Laying out every possible row replaced one fault with another

- **Failure mode.** Chi-Square Post-Hoc laid out all pairwise rows. When the overall test was not significant, 24 + 168 blank rows
  stayed on screen. Interrater Reliability showed ticked tables before any rater was chosen.
- **Detection signal.** Looking at the result for a refused, an empty and a not-significant run, not only for a complete one.
- **Prevention rule.** Lay out a row only if the run always reaches it. Show no table before the variables it needs are chosen
  (review guide, section 6).

## 2026-12-31 — two crashes on ordinary input (Cross Tables, Outlier Detection)

- **Failure mode.** Cross Tables renamed a fixed list of variable names that break finalfit. `n`, `value`, `prop` and `col_total`
  were not on it. Outlier Detection ran all methods in one call, so one method below its minimum number of cases stopped the rest.
- **Detection signal.** Trying 23 likely names in each role, and every sample size from 3 to 9. The reported case was one of many.
- **Prevention rule.** Pass neutral names to a third-party function for every column, not only for known clashes. Check each
  method's limits before the call, leave out what cannot run and name it.

## 2026-12-31 — the ten jjstatsplot fault classes in the other four modules

### A check that reads 0 does not mean the class is gone

- **Failure mode.** `check_level_rows_in_run` read 0, but `survival`, `decisioncompare`, `agreement`, `swimmerplot` and
  `summarydata` still add rows in `.run()`. The check follows only level names that the method itself computes.
- **Detection signal.** Reading the methods while splitting them.
- **Prevention rule.** Write what a check cannot see next to its count (review guide, section 2, row 57).

### Tests that exist only here hold the old behaviour

- **Failure mode.** The four module suites passed. 23 test files that only this repository has still expected amber boxes, hidden
  tables and sentences inside panels.
- **Detection signal.** Running them on the old and the new code and comparing the names of the failing assertions.
- **Prevention rule.** After changing where a message appears, run this repository's tests for the analysis as well.

### Delivering part of a change

- **Failure mode.** The scratch clones held two commits plus uncommitted work. The first patch took only the uncommitted part.
- **Detection signal.** The updater's dry run listed `.a.yaml` and `.u.yaml` files that should have matched. One patch also failed
  to apply.
- **Prevention rule.** Build the patch against the module's own commit, never against the clone's HEAD, and run
  `_updateModules.R --dry-run` before testing. Only the translation catalogues may be listed.

## 2026-12-31 — library audit round 13 (jjstatsplot): refused without a single HIGH finding

### Our own guide taught two of the faults

- **Failure mode.** The tables guide used `zto` on means and confidence limits, and the review guide listed rows for factor
  levels as correct in `.run()`. `jjridges` and five other analyses followed them.
- **Detection signal.** The library reviewer (`2026-12-29 jjstatsplot`, 5 MEDIUM, 4 LOW, 1 INFO). Our gate read 0 blocking.
- **Prevention rule.** When a finding names a pattern, search the guides, commands and skills for it before changing code.
  Ten checks were added; on the refused build they report 69 places, and 0 now.

### Fixing the place that was named, not its neighbours

- **Failure mode.** Earlier rounds converted the notices but left amber panels, and fixed hidden results in other modules only.
- **Detection signal.** Six of the ten classes had been raised before, here or in another module.
- **Prevention rule.** Run each new check on all five modules the same day. What is still open elsewhere is counted in
  the review guide, section 2, rows 54 to 62.

### Making a name consistent undid an earlier correction

- **Failure mode.** "Bayes factor for the null (BF01)" became "Bayes factor message" so that five analyses agreed.
- **Detection signal.** An older test in this repository. The module's own suite passed.
- **Prevention rule.** `git log -S` both names before choosing one, and run this repository's tests as well as the module's.

### A number written before the check was finished

- **Failure mode.** The guide and two draft responses said 21 coloured panels. The final check finds 17.
- **Detection signal.** Running the finished check again on the reviewed build before publishing the responses.
- **Prevention rule.** Take every count from the committed version of the check.

## 2026-12-31 — an input error left the results pane empty in 41 analyses

- **Failure mode.** `.run()` cleared tables and plots, then refused the input. jamovi greys the previous results under an
  error, but there were none left. Older tests required exactly that, from an earlier fix for stale results; 44 test files had to change.
- **Detection signal.** `check_cleared_before_validation` listed 24 shipped analyses. It matched helper names. Reading
  `.run()` in order found 39, and running each analysis twice found two more.
- **Prevention rule.** Validate, then clear, then compute. The check reads order and is now FAIL. Each module has a
  `test-<module>-refused-run-audit.R` that refuses a second run and requires identical results. Guide section 5.
- **Follow-up, the 26 unpublished analyses.** All fixed; on the old code 10 lost results or hid the refusal. Two checks
  had been hidden by the same code: `advancedbarplot` counted a missing group as a group, so a t-test on two groups was
  "refused" in a red box, and `tinytable` stopped with an R error for a single variable. When a swallowed error starts
  to be shown, first check that the condition behind it is right.

## 2026-12-31 — a percentage check that read the sign and not the word

- **Failure mode.** `check_percent_titles` counted five published columns holding 82.5 instead of 0.825. There were nine:
  four were titled "Percent", "Percentage" or "Missing Percentage", without a "%".
- **Detection signal.** Listing every numeric column whose name or title mentions a percentage, before fixing the five.
- **Prevention rule.** Before fixing a list a check gives, search for the same thing under another spelling. The check now
  reads the word too. It, `check_inert_formats` and `check_twin_titles` read 0 in all five modules and are now FAIL.

## 2026-12-31 — a version bump undid a fix that only the module had

- **Failure mode.** ggstatsplot 1.1.4 support was committed in jjstatsplot alone (`db09c40`). The 1.2.3 bump, 78 minutes
  later, copied the older umbrella files over it. Bar and pie charts would again have shown p = 0.046 as "0.05".
- **Detection signal.** Reading the module's git history while writing its `NEWS.md` entry. The updater and the
  release gate said nothing.
- **Prevention rule.** Fix the umbrella first. `module_edits()` now stops the updater when a module file holds something
  this repository never had, and `tools/mirror_to_submodule.R` prints `EDITED` for it.

## 2026-12-31 — library audit round 12 (OncoPath): the first review of a new analysis

### A new analysis passed every check and drew eight findings

- **Failure mode.** `pathagreement` pasted a cross-tabulation row into one cell, asked users to type column names, gave
  twelve plots the same state and titled a column "Ba". The gate read 0 blocking.
- **Detection signal.** The library reviewer (`2026-12-29 OncoPath`, 2 MEDIUM, 10 LOW). Our checks looked for tables drawn
  as HTML and for payloads with telling names; this was a native Table and a list called `state`.
- **Prevention rule.** Check the shape, not the name. Enforced by `check_joined_counts`, `check_typed_columns`,
  `check_shared_plot_state`, `check_text_percentages`, `check_panel_text` (FAIL) and `check_inert_formats`,
  `check_percent_titles`, `check_twin_titles`, tracked `docs/audit/` (WARN). The audited build now fails on five of them.
  Guide sections 12, 13, 14, 17, 18, 21, 26.

### Our own guide taught a format jamovi ignores

- **Failure mode.** `dp:3` in a column's `format:` compiles and does nothing. The tables guide, the review guide, three
  commands and `CLAUDE.md` listed it as valid, and the results guide still showed `zto3` and `currency`.
- **Detection signal.** The reviewer. We had measured it ourselves in September and written it only in a memory note.
- **Prevention rule.** When a measurement contradicts a guide, correct the guide the same day.

### The in-app check ran the installed module, not the new one

- **Failure mode.** A build was served through a throwaway `HOME`. The panel came from it, but jamovi's R engine
  reads the real home folder and ran the old R code. The first check was recorded as passed.
- **Detection signal.** The next check looked for something only the new code prints, and got the old text.
- **Prevention rule.** Set `JAMOVI_MODULES_PATH` and `JAMOVI_SUPPRESS_USER_MODULES=1`, and accept only a result the old
  code cannot produce. Guide section 14.

### The release heading was forgotten again

- **Failure mode.** OncoPath 1.2.1 and 1.2.2 were stamped with no `NEWS.md` heading, as in rounds 4, 5, 7 and 11.
- **Prevention rule.** `_updateModules_plan.R` refuses to plan a three-part version whose heading is missing.

---

## 2026-12-30 — library audit round 11 (meddecide): the unnamed siblings of a fixed list

### A class fixed at the named sites came back at the others

- **Failure mode.** Five of fifteen findings on meddecide 1.2.2 were sites that round 8 had not named: rows added
  per marker in `.run()`, results emptied before validation, a printout beside a table, notes in coloured
  boxes, descriptive text fields. The gate read 0 blocking.
- **Detection signal.** The library reviewer (`2026-12-29 meddecide`, 1 HIGH, 3 MEDIUM). The guide itself said that no
  static check could see the row class and the wording class. A crude check found 25 tables and 167 strings
  in minutes.
- **Prevention rule.** Before writing "no check can see this", try one on the audited build and compare it with the
  reviewer's list. Enforced by `check_option_rows_in_run`, `check_answer_without_table`,
  `check_generic_error_text`, `check_untitled_tables` (FAIL) and `check_cleared_before_validation`,
  `check_term_variants`, `check_boxed_status`, `check_run_length` (WARN); guide sections 5, 6, 12, 13, 18, 26.

### A mistyped setting emptied the whole pane

- **Failure mode.** `.run()` cleared every result at the top and refused the setting hundreds of lines later, in
  another method. jamovi greys the previous results under an error, but there were none left.
- **Detection signal.** Fill the results, set one invalid option, run again, compare. Five analyses failed it.
- **Prevention rule.** `.run()` checks everything first, then clears, then computes. Warnings raised while checking
  are held back until the check has passed.

### Text options turned into menus stop saved files that hold text

- **Failure mode.** A `List` option rejects any saved value that is not one of its names, the old empty default
  included. Every saved analysis with that option would have stopped with an error on re-run.
- **Detection signal.** Construct the options with the old saved value and run, for `""` and for real text.
- **Prevention rule.** When changing an option's type, map the old values before jmvcore checks them
  (`.dvRestoreContextMenus()`), show typed text once more, and say so in `NEWS.md`.

### A translation run is not finished when the catalog compiles

- **Failure mode.** Changing "cutpoint" to "cutoff" orphaned 64 finished Turkish sentences in one analysis.
- **Prevention rule.** Re-key `tr.po` with the same transformation that changed the source, then list what is still
  untranslated and new since the last release. Do not count strings that never had a translation.
- A `{name}` the msgid does not have is never filled. `decision`'s Turkish said `{analysed}` for `{analyzed}`, so the
  reader saw the braces. `check_i18n_po_formats` (**FAIL**) now compares the names; it was reading `%` conversions only.

### A cache in the release gate broke the gate's own test

- **Failure mode.** Caching the list of source files made `tools/release_gate.py` faster, and made it keep reading a file that
  had been removed. The module readings were right; `tools/test_release_gate.py` was not run after the change.
- **Prevention rule.** Run `python3 tools/test_release_gate.py` after every edit to the gate. The cache now follows each file's
  modification time, and the checks of this round have a faulty and a clean example there.

### `roxygenise()` deleted 1,513 help pages through a symlink

- **Failure mode.** A scratch copy of the package had `man/` symlinked to the umbrella's. roxygen removes every page it
  did not write, so it emptied the real folder.
- **Detection signal.** `git status` listed 1,513 deleted `.Rd` files. All were restored from git. The one page
  with uncommitted edits (`psychopdaROC.Rd`) is generated and was regenerated.
- **Prevention rule.** A scratch tree gets its own empty `man/`. Never symlink a folder that a generator writes to.

## 2026-12-23 — meddecide 1.2.0 second pre-release review

### A variable dropped in a refactor crashes only on the error path

- **Failure mode.** `psychopdaROC` stopped with "object 'groupName' not found" when a subgroup had
  too few cases. The 1.2.0 cohort-pooling refactor moved the definition, and only the messages
  for thin subgroups still used the name. 2,254 passing tests never reached that branch.
- **Detection signal.** `codetools`-style scan for undefined variables over the R6 methods, then
  a data set with one single-class subgroup.
- **Prevention rule.** After moving code between methods, run the undefined-variable scan and
  exercise each `reject()` message once. Regression test:
  `tests/testthat/test-meddecide-release-1-2-0-review-2.R`.

### A trusted package returned a wrong interval

- **Failure mode.** `irr::icc(type = "agreement", unit = "average")` counts k twice in the
  confidence interval, so ICC(2,k) limits were wrong for every user. `vcd::Kappa` returns an ASE
  near 1e-8 instead of 0 when one rater uses a single category, which passed an `ase <= 0` guard
  and printed "0.000 to 0.000".
- **Detection signal.** The published Shrout and Fleiss (1979) example and `psych::ICC`; the point
  estimate agreed and the limits did not.
- **Prevention rule.** Compare intervals with a second implementation, not only estimates. Guard a
  standard error with a tolerance, never with `<= 0`.

### A guard that repairs an impossible value can damage a possible one

- **Failure mode.** The ICC guard clamped every value below -1. That is impossible for a single
  rating but normal for an average-rating ICC when one rater's scale is reversed, so the table
  showed -1 and told the user to look for 999 codes.
- **Prevention rule.** Write the parameter space of each variant beside the clamp and test one
  legitimate value close to each bound.

### A label helper applied site by site leaves sites behind

- **Failure mode.** jamovi reads cells and titles as HTML, so a level called `<LOD` shows blank.
  `.rocLabel()` had been added where someone noticed it; 17 `agreement` tables, 4 `decisioncompare`
  tables and the `$key` titles in `psychopdaROC` were still raw.
- **Detection signal.** Run each analysis with `<` in every name and level, then walk the results
  tree. A grep cannot see a title that comes from `title: $key` in the yaml.
- **Prevention rule.** Clean labels once, on the results tree, when `.run()` ends
  (`.safeResultLabels()`, `R/utils.R`). Never earlier: the same strings are used as keys.

---

## 2026-12-21 — ClinicoPathDescriptives 1.2.0 second pass (reading the rendered output)

The first pass ended with every test green. Opening the nine old example `.omv` files in the
current jamovi and reading each table, sentence and plot as a user would still found about forty
defects: none a wrong statistic on a default path, all of them things a pathologist would see.

### Plot text under 8 px is not drawn at 72 ppi (jamovi 28.19, macOS)

- **Failure mode.** The `benford` diagnostic plot showed bars and titles but no tick labels, axis
  titles or legend entries, and two panels were empty boxes: their points are drawn as the letter
  "x". jamovi renders at 72 ppi on a standard-resolution display (144 on Retina) through
  `ragg::agg_png`, and that device, with Helvetica on macOS, draws no plain-face text below 8 px.
  `par(mfrow = c(2, 3))` scales base-graphics text to 0.66, which is 7.92 px. Bold text is drawn,
  so the titles survived and the plot looked half-finished, not broken.
- **Detection signal.** Opening the old example file in the current jamovi through a headless
  browser, which has a device pixel ratio of 1. The image stored by jamovi 2.7.13 was complete,
  `saveAs()` (always 144 ppi) was complete, and every test passed. Reproduced in jamovi's own R:
  `ragg::agg_png(f, 700, 500, res = 72); text(..., cex = 0.66)` draws nothing, `cex = 0.67` draws.
- **Prevention rule.** Keep every plot label at 8 px or more at 72 ppi: 12 pt times `par("cex")`
  in base graphics, theme sizes in pt and `geom_text(size =)` in mm times 2.845 for ggplot
  (`size = 3` is 8.5 pt). With
  `par(mfrow)` of three or more rows or columns, set `par(cex = 0.75)` after it. Review plots at
  72 ppi, not from `saveAs()` and not on a Retina screen.

### Rotated axis labels ran off the image when the legend moved to the bottom

- **Failure mode.** `dataquality` draws three visdat plots with 45-degree column labels. Two have a
  legend on the right, which leaves room for the last labels; the Missing Patterns plot has its
  legend below, and the last columns' labels were cut ("smoking_histo", "patient").
- **Detection signal.** Looking at the stored image. The element screenshot was also clipped by the
  results pane, so only the image inside the `.omv` settled it.
- **Prevention rule.** A rotated label needs margin on the side it runs towards; compute it from
  the label lengths (`.labelOverhang()`), a fixed margin fits one dataset. Judge clipping on the
  stored image, not on a screenshot of the pane.

### `format: dp:N` printed two percentage columns as proportions

- **Failure mode.** `agepyramid` rounded its percentages in R and declared `format: dp:1`. The
  jamovi client ignores `dp:`, so the table showed its own decimals on a rounded number.
- **Detection signal.** The saved example printed "12.500" beside a count of 3 of 24.
- **Prevention rule.** A percentage column is an unrounded proportion with `format: pc`. Never
  round in R to control what jamovi prints; `dp:N` is not a display instruction.

### `toupper()` on a translated string

- **Failure mode.** `checkdata` built 15 section headings as `toupper(.("..."))`. In Turkish that
  turns "değişken özellikleri" into "DEĞIŞKEN ÖZELLIKLERI", a dotless I where a dotted İ belongs, and the
  English shouted.
- **Detection signal.** Reading the Turkish report panel.
- **Prevention rule.** Case is part of the message. Write the string in the case it should have
  and translate it; never transform a translated string.

### A source-string transformation was run over the test files

- **Failure mode.** After sentence-casing 73 literals in 14 backends with a script, the same
  script was run over `tests/testthat/`. It rewrote file paths (`"DESCRIPTION"`), data values
  (`"NSTEMI"`), a `(TODO|FIXME)` regex and test names.
- **Detection signal.** `test_path("..", "..", "Description")` failed to open.
- **Prevention rule.** A transformation written for user-facing strings is applied to source
  literals only. In tests, change by hand the assertions that quote output, and save the change
  list before writing so it can be reversed.

### Assertions that pass because the old text is gone

- **Failure mode.** After the rewording, `expect_false(grepl("PATTERN MODE:", ...))` and
  `expect_lt(regexpr("HEURISTIC GRADE", qt), ...)` still passed: the first can no longer fail, the
  second compared -1 with a position.
- **Detection signal.** Grepping the tests for the old wording after the run was green.
- **Prevention rule.** After rewording output, grep the tests for the OLD text. A green negative
  assertion on text that no longer exists is not coverage.

### `res$removedItem` raises, it does not return NULL

- **Failure mode.** A test for the removed `crosstable` `subtitle` item used `expect_null(res$subtitle)`.
  jmvcore results raise "'subtitle' does not exist in this results element".
- **Detection signal.** The test errored only after the yaml change reached the sibling; the
  scratch overlay build keeps the sibling's `.h.R`, so yaml changes are not testable there.
- **Prevention rule.** Assert absence with `"name" %in% res$itemNames`. Run tests that depend on a
  yaml change against the regenerated module, not an R-only overlay.

### A translation with the right placeholders in the wrong order

- **Failure mode.** Three `venn` sentences, "%d of %d selected variables ...", were translated
  "Seçilen %d değişkenden %d tanesi", so Turkish printed the count as the total and the total as
  the count. Placeholder counts matched, so `check_i18n_po_formats` passed.
- **Detection signal.** A translator agent given the old Turkish as a model flagged it.
- **Prevention rule.** `sprintf()` conversions are positional. A translation may reorder words,
  never values; when the grammar needs the other order, restructure the sentence.

---

### The 8 px defect was fixed in the plot that showed it, and not looked for elsewhere

- **Failure mode.** After the `benford` fix, the `venn` UpSetR plot still had the same defect. With
  annotations on it had no numbers on the set-size axis and no counts above the bars (the one thing
  the option exists to show); with annotations off it had no set names and no axis text at all.
  `UpSetR::upset(text.scale = )` multiplies base sizes the caller never sees: 8.3 pt titles, 7 pt
  tick labels and set names, 2.2 mm counts. A scale of 1 already leaves three of the six under 8 px.
- **Detection signal.** None of the example files holds an UpSet plot. It was found only by
  rendering every plot type of the module at 72 ppi in jamovi's own R
  (`development-scripts/audit_clinicopathdescriptives_2026-12-20/render72.R`) and looking at each.
- **Prevention rule.** A device-level defect is a class: after fixing one plot, render every other
  plot of the module on the same device. For a wrapper with a scale argument, read the package's
  base sizes and assert `base * scale >= 8` in a test (trace the call to capture the argument).
  Then list every literal size in the plot code as well: the render sheet was read twice before
  anyone noticed that the `alluvial` counts (2.5 mm, 7.1 pt) were simply absent, and the dense
  UpSet labels (2.8 mm is 7.97 pt) need more than 32 bars to appear at all. A grep for
  `size = <number>` misses `size = if (...) 2.2 else 2.8`.

### jamovi 28.19 misreads text ID columns, and re-saving an example bakes it in

- **Failure mode.** Opening an `.omv` in jamovi 28.19 shows wrong values in the last rows of a
  column of type Text with measure type ID: row 418 of `agepyramid_test.omv` showed id "454", and
  the `int` column of `histopathologyDescriptives.omv` showed a surname and a date taken from other
  columns. The affected cells differ from one opening to the next. Reproduced with no module
  loaded, so it is jamovi's reader and not this module. Saving writes the wrong values to disk:
  the examples re-saved in the first pass carried 7 and 5 altered cells and would have shipped.
- **Detection signal.** A byte comparison of `data.bin` and `strings.bin` with the committed file.
  The first pass planned that comparison and did not run it; it only checked that the file opened
  and the results were new.
- **Prevention rule.** After re-saving an example through jamovi, compare every cell with the
  committed file (`cmp_ids.py <new> <old>`), and put the original data table back when a text ID
  column differs (`restore_ids.py`, which first proves that every other column is stored byte for
  byte the same). Integer ID columns and files without `strings.bin` are not affected.

### A test file name pushed the package path past 100 bytes

- **Failure mode.** `tests/testthat/test-clinicopath-descriptives-release-1-2-0-followup-quality.R`
  is 101 bytes with the package directory in front, and `R CMD check` answered with a NOTE on
  portable file names. The other three follow-up files were at 99 and 100.
- **Detection signal.** `R CMD check` on the built sibling. The first pass ended `Status: OK`, and
  the check was not repeated after the new files were copied in until the very end.
- **Prevention rule.** `<Package>/tests/testthat/<file>` must stay within 100 bytes. Re-run
  `R CMD check` after adding files, not only after changing code.

### Nine new test files could not start under `R CMD check`

- **Failure mode.** Every release-1.2.0 test file opened with
  `read.dcf(testthat::test_path("..", "..", "DESCRIPTION"), "Package")`. `R CMD check` runs the
  installed tests from `<pkg>.Rcheck/tests/testthat`, where `../../DESCRIPTION` does not exist, so
  all nine files stopped with `cannot open the connection` before their first block
  (`FAIL 9 | PASS 866`, and none of the 9 files' own assertions ran).
- **Detection signal.** `R CMD check` with tests, run by `/check-module --profile release`. Every
  earlier check in the session used `--no-tests` or ran the files from the source tree, where the
  file is there. `tools/check_test_namespaces.R` reads 0 foreign resolutions either way.
- **Prevention rule.** A test preamble reads the local `DESCRIPTION` when it exists and falls back
  to `testthat::testing_package()`, as CLAUDE.md already says and the audit test already does.
  A test-file change is verified by `R CMD check` with tests, not by `--no-tests` plus a source run.
- **Second defect behind the first.** With the preamble repaired, two blocks failed in the same
  layout only: `format(x, digits = 4)` in a test resolved to `jmvcore::format`, because
  `test_check()` evaluates tests in an environment that inherits the package's imports and the
  namespace has `import(jmvcore)`. The analyses were right (`32.69 of 60.62`); the oracle string
  was wrong (`32.6921161822043`). Write `base::format()` in a test oracle.

### Two "jamovi defects" were described before their cause was known

- **Failure mode.** The notes above say that jamovi's image device drops text under 8 px and that
  jamovi misreads text ID columns. Both were written from the symptom. Measured for the report to
  the jamovi team: (1) the missing text is `ragg` 1.5.2 with the regular face of macOS
  `Helvetica.ttc`, and it reproduces in R outside jamovi (Arial, Helvetica Neue, bold and italic
  all draw; the quartz device draws); (2) the ID misread is a module-level 512-byte buffer in
  `server/formatio/omv.py` (`_read_string_from_table`) shared between threads: one read at a time
  is right 50 times out of 50, two at once are wrong 93 times out of 100, and only strings that
  start in the last 512 bytes of `strings.bin` are exposed.
- **Detection signal.** Writing a reproduction that a third party can run. The control (system R;
  a single-threaded read) was the step that had been skipped.
- **Prevention rule.** Before naming a product as the owner of a defect, run the smallest
  reproduction outside it and one control inside it. Report and scripts:
  `development-scripts/audit_clinicopathdescriptives_2026-12-20/jamovi-team-report/`.

### A label fix has to follow the label everywhere it is printed

- **Failure mode (avoided).** "Missing" instead of "NA" was asked for in the `vartree` Pattern
  Table. The table takes its words from the tree: vtree prints `NA` on missing nodes and builds
  strings such as `x NA` on the pattern layer, and the hidden-branch notice repeats them. Changing
  the table alone would have left three places saying NA.
- **Detection signal.** A probe that printed every string containing `NA` or `Missing` from all
  result items, run after the first edit: the pattern layer still said `NA NA`.
- **Prevention rule.** For a wording change, dump every visible string of the analysis before and
  after and search for the old word. vtree relabels a missing node with
  `labelnode = list(<var> = c(Missing = "NA"))`; counts, percentages and fill are unchanged
  (checked on nine option sets). A saved example keeps the old word until it is re-run and saved.

## 2026-12-20 — ClinicoPathDescriptives 1.2.0 pre-release review (execution against oracles)

The module had 0 blocking gate findings and 1,078 passing audit assertions that morning. Running
every analysis, vignette chunk and example file still found two HIGH defects and about forty
smaller ones. Harnesses: `development-scripts/audit_clinicopathdescriptives_2026-12-20/`.

### Underscored placeholders printed raw in four sentences

- **Failure mode.** `jmvcore::format()` does not fill a placeholder whose name contains an
  underscore. `checkdata` (`{min_mean}`, two sites), `alluvial` (`{total_w}`) and
  `outlierdetection` (`{n_out}`, `{n_norm}`, `{n_norm_tot}`) showed the braces to the user.
- **Detection signal.** Reviewers rendered the branch (tiny mean; a missing plotted variable with
  positive weight). No test reached those branches, and a grep is drowned by `glue()` templates.
- **Prevention rule.** `.fmt()` in `R/utils.R` now fills underscored names itself, so the class is
  closed for every caller. When asserting on generated text, also assert it contains no `{`.

### Benford multi-digit analysis read missing digits as zeros

- **Failure mode.** A value recorded as 7 or 0.4 was analysed at two digits as 70 or 40, so
  fixed-precision laboratory data piled into the bins ending in zero and read "Departure detected".
- **Detection signal.** PSA rounded to one decimal departed at 2 digits and conformed at 1 digit.
- **Prevention rule.** A digit-based method must first ask how many digits the data were recorded
  with. Test every method on the same data at its recorded precision, not only on simulated doubles.

### A group level named like an engine's reserved label

- **Failure mode.** With a grouping level "Total", arsenal printed whole-cohort statistics under
  that group and finalfit failed. Ten more labels collide ("label", "levels", "p", ...).
- **Detection signal.** A reviewer renamed a level to "Total" and compared with `tapply()`.
- **Prevention rule.** Before handing user levels to a third-party table engine, mask the ones it
  reserves and restore them in the output. Measure the reserved set; do not guess it.

### An argument that exists only in the newer dependency

- **Failure mode.** `alluvial` passed `flow_border_size` to `easyalluvial::alluvial_wide()`. The
  development library has 0.4.1; jamovi installs 0.4.0, where the plot became an error panel.
- **Detection signal.** An existing test failed only when run against jamovi's module library.
- **Prevention rule.** Run the tests against the module as jamovi installs it
  (`build/fix_test.sh` with `OLD=1`, or `build/sibling_tests.R`), not only the development library.

### Vignette chunks had never been executed

- **Failure mode.** Most chunks are `eval = FALSE`. 50 failed when run: five datasets that do not
  exist, functions from other modules, options that were renamed or never existed. The prose around
  them described features the module does not have (unit auto-detection, a compliance check).
- **Detection signal.** `docs/run_chunks.R` executes every fenced chunk against the installed build.
- **Prevention rule.** Run it before a release. A knit that succeeds proves nothing for `eval = FALSE`.

### The updater's `new_date` was three weeks old

- **Failure mode.** `_updateModules_config.yaml` still said `2026-12-05`, so the last sync moved the
  sibling's DESCRIPTION, CITATION.cff and 0000.yaml back from 2026-12-19 while NEWS said 2026-12-19.
- **Detection signal.** The four dates were compared by hand during the release check.
- **Prevention rule.** Set `new_date` in the same edit as `new_version`, and compare the NEWS heading
  date with DESCRIPTION after every updater run.

### Bundled example files showed output from three versions ago

- **Failure mode.** All nine `.omv` examples (24 analyses) displayed pre-1.2.0 output: jamovi
  restores saved results and never re-runs them after a module update.
- **Detection signal.** Opening each file in the local jamovi server and reading the results text.
- **Prevention rule.** Re-run and save the examples as the last step of a release (`gui/refresh.mjs`).
- **A mistake of the fix itself.** The first refresh script reported success while re-running only
  the first analysis of each file: jamovi keeps one hidden options iframe per analysis and the
  script used the first frame it found. The log gave it away (eight analyses, all titled "Table
  One"). The script now takes the visible iframe and compares its title with the results heading.

### Two harness artifacts that looked like defects

- **Failure mode.** (1) Redrawing a `requiresData: true` image after reload failed with "attempt
  to apply non-function": the harness had not set the dataset read source. (2) A full test run
  "passed" with one file, because `"${=FILES}"` inside `zsh -c "..."` handed over one argument.
- **Detection signal.** (1) The same images drew in jamovi. (2) The totals line listed one file.
- **Prevention rule.** Reproduce a harness-only failure in the real engine before filing it
  (`engine/redraw_req.R`), and read the file count of a test run, not only its exit status.

---

## 2026-12-19 — library audit round 4 (ClinicoPathDescriptives) revisited

### Turkish summaries and a warning plot still contain English

- **Failure mode.** At `78ac10f`, Turkish output included two English `crosstable` summaries,
  six `reportcat` messages and four `venn` warning bullets. All 12 had empty translations.
  Catalog synchronization and conversion checks passed.
- **Detection signal.** Replaying the September 16 LOW catalog finding with the module's
  `tr.json` exposed the fallback. Comparing against `1a27eb2` flagged only the four new
  exclusion messages. The other eight were already empty at that revision.
- **Prevention rule.** Compare against the revision before the wording changed. Check outputs
  with a translated control, including plot labels. The [executable example](vignettes/jamovi_i18n_guide.md#checking-translated-output-in-the-sibling)
  and [round 4 evidence](vignettes/jamovi_library_review_guide.md#descriptives-verification-on-2026-12-19)
  separate missing translations, lookup misses and formatting errors.

### Reordered numeric placeholders can return the wrong values

- **Failure mode.** The old log treated eight format flags as crashes on every Turkish run.
  At `19ee212` seven templates threw on specific branches. A power template swapped two
  numbers when formatted directly. The running helper missed its escaped alpha key.
- **Detection signal.** Seven distinct failing calls and two working controls in nine runs,
  plus a direct comparison of the power template with the translated helper output.
- **Prevention rule.** Check lookup, argument order and displayed values independently.
  `tools/test_release_gate.py` now exercises both a numeric swap and a type error with
  correctly numbered counterparts. The blocking rule is unchanged.

---

## 2026-12-19 — chisqposttest corrected a 2x2 table's residuals for four cells

- **Failure mode:** the Bonferroni divisor was `length(table)`. In a 2x2 table the four adjusted residuals are one number with two signs (the square root of the Pearson statistic), so a table with p = 0.016 showed four cells "As expected" and "0 of 4 cells significant" under a critical value of 2.498.
- **Detection signal:** a reviewer's probe in `/audit-module ClinicoPathDescriptives`; no fixture compared the cell flags with the overall test on a 2x2 table.
- **Prevention rule:** before dividing alpha by a count, ask how many different tests the count holds. When a post-hoc statistic is a function of the overall statistic, test that the two give the same verdict at the same alpha.
- **Slip while fixing it:** the new test's oracle for a 2x3 table was `qnorm(1 - 0.05 / 6)`; the two-sided value is `qnorm(1 - 0.05 / 12)`, as the option description already said (2.64). Derive an oracle from the documented number, then compare.

---

## 2026-12-19 — benford's two-decade precondition read the raw minimum and maximum

- **Failure mode:** one stray value widened the range past two decades, so a platelet-like variable went from "Not assessable" to "Departure detected" (60 of 60 simulated samples) and the range warning vanished. Fixed: `.bulkSpan()` measures the range without values more than 3 interquartile ranges beyond the quartiles on the log10 scale, unless over 5% lie there or the raw range already fails.
- **Detection signal:** a reviewer's probe in `/audit-module ClinicoPathDescriptives`; every existing fixture was clean data, where the raw range and the robust range agree to two decimals.
- **Prevention rule:** a precondition computed from `min()`/`max()` is one observation away from the opposite answer. Test every such gate with the passing fixture plus one extreme value, and with the failing fixture plus one extreme value.
- **Two slips while fixing it:** (1) the first sanitizer fix for `.noticeText()` was verified on the audit files only, and `test-benford-validation.R` (a markup payload in a run error) failed two tasks later. After changing a shared helper, run every test file that feeds it the kind of input it handles: `grep -l 'onerror\|<script\|<img' tests/testthat/*.R`. (2) `keep[] <- TRUE` put an empty argument in the parse tree and broke a test that walks `R/benford.b.R`; the suite for the analysis has to run after every edit, not only the new test.

## 2026-12-19 — reportcat sentences still point to a notice panel the conversion removed

- **Failure mode:** the native-notice conversion of `reportcat` removed the "Data Warnings" Html panel, and six sentences in `R/reportcat.b.R` (lines 1042 to 1070) still end "(see Data Warnings)". The gate, the module suite and the conversion's own checks were all green. Fixed the same day: the parenthesis is gone (the summary and the banner already name the excluded variables) and `test-clinicopath-descriptives-audit.R` runs six configurations.
- **Detection signal:** the per-analysis reviewer in `/audit-module ClinicoPathDescriptives` read every sentence against the results tree.
- **Prevention rule:** the rule already in `CLAUDE.md` (before removing a results item, grep every `.()` sentence for the panel's **title**) was applied to the item name only. After removing a panel run `grep -n '<Panel Title>' R/<fn>.b.R jamovi/i18n/*.po` and expect 0 lines outside comments.

## 2026-12-19 — `.noticeText()` deletes the text between `<name` and a later `>`

- **Failure mode:** `gsub("</?[A-Za-z!][^>]*>", "", s)` in `R/utils-native-notices.R` runs to the next `>` anywhere in the sentence, so "Levels found: <pT2 (n = 4), >pT3 (n = 6)." becomes "Levels found: pT3 (n = 6)." The step that spaces out a leading `<` runs after it. Ships in ClinicoPathDescriptives, meddecide and jjstatsplot. Fixed the same day in all four copies: only a known tag name followed by nothing or `name=value` attributes is stripped, so `<NA>` and `<a vs >b` stay.
- **Detection signal:** a reviewer's probe in the same audit; four strings run through the helper, and agepyramid's waiting notice end to end.
- **Prevention rule:** a sanitizer is tested with ordinary clinical text that contains both `<` and `>` (`<LOD`, `<pT2`, `>20%`), not only with markup. The three existing assertions (`test-jjstatsplot-library-audit.R`) use `<LOD` with no `>` after it.

---

## 2026-12-19 — 52 psychopdaROC test failures left behind by the 1.1.7 release review

- **Failure mode:** eight tests in five umbrella files (`test-psychopdaROC-apply-fixes.R`, `-validation.R`, `-security.R`, `-release-numerics.R`, `-full-check-fixes.R`) failed on correct code for three weeks. Each asserted the design the 1.1.7 review replaced on 2026-11-30: power computed with the alternative standard error on both sides (now null SE for the rejection region, alternative SE for the tails, so 250 became 259); a metric score shown for a user-supplied cutpoint (now blank, with a note); an infinite row in the threshold table; `NaN` for an undefined predictive value (now a blank cell); a LOESS band allowed above 1; patient-level risks in the decision-curve plot state; and a note keyed by `make.names()` of the marker name.
- **Detection signal:** a baseline run of all psychopdaROC test files before an unrelated change. The review commit added `test-meddecide-release-1-1-7-roc.R`, which pins every one of the new behaviours and ships to meddecide, so the sibling suite was green while the older umbrella-only files were red.
- **Prevention rule:** after a release review changes a displayed number or a results contract, run every `tests/testthat/test-<analysis>*.R` file in the umbrella, not only the new release test and the sibling suite (`grep -l` for the old behaviour first). A failing test whose expectation contradicts a newer pinned test is stale: rewrite its oracle from the method, do not copy the code's formula into it.

---

## 2026-12-19 — crosstable notice panels and the vartree `vp` enable rule

### The notice-channel gate reads item names, so two Html notice panels passed it

- **Failure mode:** `crosstable` raised errors and data-quality warnings as native banners **and** in two Html panels (`errorNotice`, `dataQualityNotice`), with the severity code printed as text ("STRONG_WARNING: Low expected counts"). The sibling gate reported "notice channels (shipped): native 13" and 0 analyses on two channels, while the 1.2.0 NEWS said notices were native.
- **Detection signal:** a release-profile run on a 28-row sample, reading the rendered results. `check_notice_channels` only recognises Html items named `notices`, `warnings` or `analysisNotes`.
- **Prevention rule:** a clean channel count proves the three known names are absent, nothing more. When checking a module's notice presentation, list every Html item whose content is set from a message or a `conditionMessage()` (`grep -n 'setContent' R/<fn>.b.R`), whatever it is called. Fixed the same day: the check now finds a panel by its name or title and takes a `# notice-panel: <item> <why>` waiver in the `.r.yaml`. It then reported six shipped analyses it had been passing (`alluvial`, `benford`, `reportcat`, `psychopdaROC`, `jjbarstats`, `jjpiestats`). All six are closed: four converted to native banners, and the option-gated `assumptions` report of `jjbarstats` and `jjpiestats` waived in the `.r.yaml`. A panel with a neutral name and title (`tableone`'s `assumptions`) is still outside it.

### An option reported as inert had a reader the effect matrix never switched on

- **Failure mode:** the release check reported vartree's `vp` as "enabled but without effect while percentages are hidden" and the first fix narrowed its rule to `pct || legend || (pattern && ptable)`. `vp` also decides whether missing-value nodes are exempt from small-node pruning, so that rule would have greyed out a box the backend reads.
- **Detection signal:** `test-vartree-audit-2026-09.R` pinned the old rule and said why in its comment; a probe with `useprunesmaller = TRUE` confirmed the effect.
- **Prevention rule:** before calling an option inert in some state, grep every backend read of it (`grep -n '\bvp\b' R/<fn>.b.R`), put each reader's gate in the effect matrix, and grep the tests for the control's name. A test that pins a rule is a record of a decision: read its comment before changing the value.

---

## 2026-12-19 — 13 meddecide-area tests that had been red since before the notice conversion

### Every one pinned behaviour a later, deliberate change had replaced

- **Failure mode:** 13 tests in 11 umbrella files failed on correct code. Each asserted an earlier design: a missing F1 where `2TP / (2TP + FP + FN)` is exactly 0; `decisioncompare` refusing a prior together with confidence intervals (accepted since, with a notice and a table note); nine enhancedROC notes expected to vanish with table notes off where fifteen are now kept; a calibration slope computed with logits clamped at ±10 where the code clamps probabilities at 1e-6; a kappaSizeCI answer of 5 below the floor of 11 and a coverage range of "0.91 to 0.93" (now "0.86 to 0.93"); "Enrol" and "BELOW" after the wording changed; patient-level vectors in a psychopdaROC plot state that the state-payload fix removed; and a `decisioncombine` table expected to be hidden after a validation failure that is now an analysis error.
- **Detection signal:** they showed as "pre-existing" in a baseline comparison and were carried, unread, through a whole task.
- **Prevention rule:** when a change replaces a behaviour on purpose, grep the tests for the old value, sentence or state field in the same change (`git log -S'<old text>' -- tests/` finds the pin). A newer test that asserts the new behaviour does not retire the older one that asserts the old.

### The triage line named a warning, not the failure

- **Failure mode:** the per-file runner printed the first non-success result of a failing test. For the psychopdaROC test that was a pROC warning ("var() of a ROC curve with AUC == 1"), which read as the cause; the real failures were two expectations further down.
- **Prevention rule:** a triage runner filters on `expectation_failure` / `expectation_error` and prints all of them, never "the first thing that is not a success".

---

## 2026-12-19 — meddecide: all 15 analyses moved to native notice banners

### A results item removed from `.r.yaml` was still reached by name

- **Failure mode:** after `notices` left `lassologistic.r.yaml`, every test errored with `attempt to apply non-function`: a reset loop cleared `self$results[["notices"]]` by name. The conversion script searched for `results$notices` and missed the quoted name.
- **Detection signal:** the per-analysis run against the pre-conversion baseline; all files of one analysis red at once.
- **Prevention rule:** before removing a results item, grep the backend for `$<name>` **and** `"<name>"`. A method call on a missing item reads as `attempt to apply non-function`, which looks like a serialization fault and is not.

### Sentences elsewhere on the page still pointed at the removed panel

- **Failure mode:** eight `decisioncompare` summary and report sentences said "the reason is given in the Important Information panel" after the panel was gone. No test failed: two tests pinned the old sentence.
- **Detection signal:** a grep of user-facing strings for the removed panel's title, done only at the end.
- **Prevention rule:** when a results item is removed or renamed, grep every `.()` string in the analysis for its title, and re-key the translations in the same change.

### The test-file map missed callers that go through `do.call` or a wrapper

- **Failure mode:** test files were assigned to analyses by matching `name(` and `nameClass$new`; 27 files that call through `do.call` or a local helper had no baseline, so their failures could not be classified.
- **Prevention rule:** build the map from the file-name prefix plus content, and take the baseline before the first edit for the whole set.

### A title that is a sentence does not merge as "title: detail"

- **Failure mode:** the kappa calculators' warning titles end in a period ("Sparse categories."); passed as `title`, the banner read "Sparse categories.: At the ...".
- **Prevention rule:** for sentence-style titles pass one `content` string (title sentence, then body) and no `title`.

- **Also:** removing the renderers orphaned 11 severity labels and panel titles in meddecide's catalogs; the gate reported them only after the mirror (`catalog.pot msgids used by no source`). Removed from the sibling's three catalogs; the umbrella catalog keeps them for other modules. The kappa calculators keep their answer sentence and method text in an Html panel (`methodology`), as `kappaSizeFixedN` already did: only warnings became banners.

---

## 2026-12-18 — 42 umbrella test files that still read the removed notices panels

### Three small defects were hidden among 314 stale failures and errors

- **Failure mode:** (1) `jjdotchart` showed a rank-biserial interval and a Wilcoxon p-value that led to opposite decisions, without comment; the two formulas disagreed in 861 of 4,000 simulated small samples. (2) `statsplot2` refusals described a plot and a test that are never drawn, because the text was written as a notice and later became a `jmvcore::reject()` message. (3) `jjdotplotstats` refused an input before it cleared its guidance panel, so the old text stayed on screen.
- **Detection signal:** `test-jjdotchart-validation.R`, `test-statsplot2-*.R` and `test-jjdotplotstats-validation.R`, once their notice reads worked again.
- **Prevention rule:** when a notice becomes a refusal, reread its text: nothing below it exists any more. Clear panels before the first `reject()`. When two approximations can disagree on screen, say so when they do.

### A regression test that passes without the fix proves nothing

- **Failure mode:** a new test for (3) failed for an unrelated reason (its fixture still had missing values), which looked like confirmation. With the fixture corrected it passed on the unfixed code, so it was removed; an existing test covers the real path.
- **Prevention rule:** run a new regression test against the unfixed code with its final fixture, not the first draft.

### jjdotchart: notices described a test that had been refused

- **Failure mode:** when the test was refused (every group summary equal to the Reference Value, identical summaries, two groups) or statistics were switched off, the refusal notice sat beside six other notices and one table note that still said the test "runs", has a p-value to treat with caution, or weights the groups. Each notice was written on its own and none asked whether a test result exists. The 2026-12-07 fix handled only the two-group case of one notice.
- **Detection signal:** reading the notices of one refused run side by side. No test compared them; every existing test read one notice at a time.
- **Prevention rule:** a notice that describes a result is gated on that result existing, through one shared condition (`.hasMainTest()`), not on the option that requested it. Test the refused case by listing the phrases that must be absent, for every test type.
- **Also:** 11 `jjdotchart` strings had no Turkish translation and failed the catalog test. Translated, then checked with a run under the real `tr.po` that logs every lookup returned unchanged (0 left).

### advancedraincloud: a state test pinned the old shape and never computed what it guarded

- **Failure mode:** `test-zzz-export-path-render-state.R` required `st$data` in the plot state. The 2026-11-26 audit fix removed the rows from state on purpose (`list(ready=, comparison=)`, redrawn from `self$data`), so the test failed on correct code. It was also empty on its own subject: it ran with `show_statistics = TRUE`, the comparison is computed only under `show_comparisons`, and `"comparison" %in% names(st)` is TRUE for a `NULL` entry.
- **Detection signal:** the file was not in any set run after the state change; it surfaced when every test mentioning `jjdotchart` was run.
- **Prevention rule:** assert the value, not the name (`is.finite(st$comparison$p_value)`), and confirm the test fails when the field is dropped (it does: 1 failure with `comparison = NULL`). After changing what a state holds, grep all tests for `$state` reads of that analysis, including `test-zzz-*`.

### benford, chisqposttest: titled outputs left blank, and a proposed fix that broke rule 5

- **Failure mode:** when `benford` stopped, three titled outputs stayed on screen with empty content; when `chisqposttest` ran no pairwise tests, its table was a header with no rows and no note. Both were found by `/check-module`. My first proposal was to hide benford's outputs, which is the thing review guide rule 5 forbids (a failure never hides an output) and which the code's own comment at the stop path says.
- **Detection signal:** reading the comment above `.validate()` in `.run()` before editing. No test would have failed: the audit test only checks that `.r.yaml` does not declare `visible: false`.
- **Prevention rule:** an output that an analysis declines to fill stays in place and carries the reason (`.markNotComputed()` in benford, a `norows` table note in chisqposttest). Before proposing a fix for an "empty output" finding, read the comments at the site; they may record why the simple fix was already rejected. Guarded by "outputs left unfilled by a stopped or gated analysis say why" in `test-clinicopath-descriptives-audit.R` (5 failures before, 0 after).

### Two gate advisories: one was the detector, one was the module, and fixing it uncovered a third

- **Failure mode:** (1) `check_init_row_structure` flagged `checkdata::patterns` (and OncoPath's `ihcheterogeneity::compartmentComparison`) as a fixed row set built in `.run()`. Every `addRow()` in both sits inside an `if`/`for` on a computed result, which rule 6 leaves in `.run()`; the detector counted counter-keyed rows without asking whether they were conditional. (2) `tableone`'s janitor style and `crosstable`'s finalfit style drew data grids as HTML (rule 26). (3) Converting (2) removed the last direct `kableExtra::` call, so the gate reported `kableExtra` as an unused Import, while `gtsummary::as_kable_extra()` still needs it at run time and gtsummary only Suggests it. Acting on that advisory (pruning the Import) would have broken the gtsummary styles in jamovi, which installs Imports only. (4) My first detector fix required three unconditional rows and silently dropped a third table, `enhancedtwowayfrequency::associationMeasuresTable` (two fixed rows, one conditional), which nobody had judged.
- **Detection signal:** (1) reading the flagged code, then a runtime test: two variables under the same options give different row sets. (3) the gate run after the mirror; `deparse(gtsummary::as_kable_extra)` shows `check_pkg_installed(c("kableExtra", "knitr"))`. (4) diffing the old and new detector's hit lists by name over all six trees, not comparing counts.
- **Prevention rule:** before changing code to satisfy an advisory, read the flagged site against the rule the advisory cites; a false positive is fixed in the detector, with a fixture that fails under the old detector. After changing a detector, diff its hit list by name over every tree and give each dropped hit a verdict. When a change removes the last direct call to a package, check whether another package still reaches it through Suggests before trusting an "unused Import" line; declare it with a literal `requireNamespace()` at the use site. A table whose rows are added in `.run()` is not restored by `Table$fromProtoBuf()` (it fills existing rows only), so a save/load test of such a table compares after `.run()`.

### crosstable2: the NEJM, Lancet and hmisc styles failed with `object 'NAgroup' not found`

- **Failure mode:** `crosstable2` passed a formula object to `tangram::tangram()`. tangram splits it with `as.character()`; once `formula.tools` is loaded (here through `logistf`), that method returns one string, so tangram built `NA` + the group name and looked it up. The shipped `crosstable` already passes a string; the draft never got the same fix.
- **Detection signal:** `test-crosstable2.R` failed. The call works in a fresh R session and fails after `load_all()`, which points at a method registered by another package, not at the data.
- **Prevention rule:** pass tangram its formula as a string (`paste(deparse(formula), collapse = " ")`). When a third-party call fails only inside the loaded package, compare `as.character(y ~ x)` in both sessions before reading the analysis code.

### Four OncoPath gate advisories: two were real, one hid a silent typo, one was the rule meeting its limit

- **Failure mode:** (1) The `pathagreement` reader-study helpers are file-level functions with no `self`, so about 100 messages, settings labels and interval statuses never passed through `.()`; a Turkish session read them in English. (2) The same advisory also listed things that must stay English: mada warning fragments matched with `grepl()`, nine citations, an English fallback list that `decision` overrides, and status identifiers compared in code. (3) Five label options are `String` where the rule asks for `Level`. A `LevelSelector` binds to one `Variable`; three of the five apply to a `Variables` list, and the two reference labels would become required R arguments. Reading the backend for the rule's reason found that `readerNondiagnosticLevel` was never checked: a typo left the real nondiagnostic level in the ordinal scale, with no message. (4) `swimmerplot` blanked its welcome panel with an empty `<div>` on a normal run and never hid it.
- **Detection signal:** the gate's advisory lines, read one site at a time. The typo: `nd("Nd")` returned no error on the unfixed tree. A run under a pseudo-translator showed which strings were display text and which were identifiers.
- **Prevention rule:** a file-level helper that writes display text starts with `. <- .callerTranslator(parent.frame())`; inside a closure, pass the translator as an argument, because `parent.frame()` there is the closure's caller. Text that is matched, cited or compared stays out of `.()` and takes `# i18n-exempt: <why>` inside the owning function. A label option that cannot be a `Level` takes `# level-as-string: <why>` in the `.a.yaml`, and the marker is a promise that the backend rejects an unmatched label and lists the levels: check that promise before adding the marker. Guidance panels use `setVisible()`, not blank content.

### Two meddecide gate advisories: half-sentences in the catalogue, helpers with no translator, and citations counted as prose

- **Failure mode:** (1) Three `agreement` explanation panels held the first half of 24 sentences in `.()` and the rest as a bare literal, so a Turkish reader would get half a sentence and no translator could reorder one; none of the 25 half-strings had ever been translated. (2) `bootstrapNRI()`, `bootstrapIDI()` and `validate_clinical_data()` are file-level functions with no `self`, so the cautions psychopdaROC writes into its IDI/NRI table notes and enhancedROC's data-check error were English in every language. (3) `.frozenError()` translates the frozen-evaluation helper's messages by lookup, and the lookup lacked three messages the helper raises. (4) About a third of the flagged text was not prose at all: citation lists, and English identifiers that a lookup turns into display text.
- **Detection signal:** the gate's `untranslated_prose` list, read one function at a time (30 functions, 3 different defects and 14 non-defects). The wording fixes surfaced only after the text entered `.()`: the gate then failed on British "Colour" and on a `...{n}` template, both in strings it could not see before.
- **Prevention rule:** a sentence is one msgid; when a `.()` call is followed by a literal that ends the sentence, merge them. A file-level helper that an analysis calls takes `translate = function(text) text` and the analysis passes `self$options$translate`; `.callerTranslator()` lives in `utils-eventindicator.R`, which a module without survival analyses does not ship. Citations go in a small method of their own with `# i18n-exempt: citations are not translated`, so the marker does not hide the prose of the panel around them. A lookup map of English keys is exempt only after checking it against every message its helper can raise.
- **Verification:** old and new sources run over 27 configurations and every Html, Preformatted, notice, table title, note, cell and plot label compared: 2,877 items identical, 4 differ, all intended (Colour to Color, favours to favors, one leading space removed from a table cell). The same run under a marking translator showed which of the new strings reach the screen. `psychopdaROC` needs `run = TRUE` before it computes IDI/NRI; the first comparison passed without ever reaching that code.
- **Also:** the level advisory needed only its marker: `specificPositiveCategory` already rejects an unmatched label and lists the categories, and a test covered it. meddecide's `catalog.pot` carried two obsolete entries that duplicated live ones and failed `msgfmt -c`; removed. The Turkish run with the rebuilt `tr.json` then found one new string still in English: `Approximate Wilson (legacy)` was already an option title in the sibling `tr.po` with an empty translation, so the batch that added entries skipped it. When adding translations to a sibling catalogue, also fill entries that exist there with an empty `msgstr`, and count "new strings returned in English" from a real-catalogue run before calling it done.

---

## 2026-12-17 — library audit round 4 refresh (ClinicoPathDescriptives): the gate's own numbers disagreed

### A failing umbrella test was a release blocker, hidden among 72 stale ones

- **Failure mode:** `pages: 355` (unquoted) under `visdat` in `00refs.yaml` compiled to a number, and jmvcore writes `pages` to a protobuf string without converting it. `dataquality` could not be serialized ("cannot convert to string"), so jamovi would have shown nothing; ClinicoPathDescriptives 1.2.0 (not released) carried it. `test-jjstatsplot-release-1-1-7-D.R` had been reporting it, next to 72 failures from tests that still read the removed `notices` item or expected old option defaults.
- **Detection signal:** the D-REFS test; confirmed by calling `Analysis$asProtoBuf()` with RProtoBuf. Ordinary tests and the module's own suite pass, because they never serialize the references.
- **Prevention rule:** `tools/release_gate.py::check_refs` FAILs on any citation field jmvcore writes uncoerced (type, author, title, publisher, url, pages) that is not a string. When a migration changes how messages reach the user, update the umbrella tests that read them in the same change: a suite that is always red hides the one failure that matters.

### A dangling citation could pass a blocking check

- **Failure mode:** `check_refs` matched `refs:` lists with a regex and never read the scalar form (`refs: tableone`). 30 shipped citations (ClinicoPathDescriptives 10, meddecide 3, jsurvival 17) were unchecked. None dangles today.
- **Detection signal:** the gate printed "79 defined, 75 cited" beside 0 blocking; an independent count of the parsed YAML gave 79. Nobody had asked about the difference.
- **Prevention rule:** parse YAML, do not match it. When a check prints two numbers that should agree, explain the gap before trusting the verdict. Enforced by `tools/release_gate.py::check_refs` and its fixture in `tools/test_release_gate.py`.

### A Turkish translation written only in a submodule disappears at the next regeneration

- **Failure mode:** `_updateModules.R` copies the umbrella `tr.po` over the module's for every module with `i18n_files`. ClinicoPathDescriptives `Total Observations: {n}` was missing from the umbrella and OncoPath `Group Variable` was worded differently there (both settled 2026-12-17). The same rule was broken by 220 meddecide entries on 2026-10-26, when it existed as prose only.
- **Detection signal:** comparing each sibling's `tr.po` with the umbrella's, while checking the claim that all translations had been synced.
- **Prevention rule:** `check_i18n_umbrella_sync` (WARN) names each entry; add it to the umbrella `tr.po` before regenerating. Guide §9.

### A pseudo-translated run lists only the fragments on the branches it enters

- **Failure mode:** the learn pass reported three spliced fragments in ClinicoPathDescriptives. There were five: "no" in `dataquality`'s constant-variable advice and the sampling caveat in `outlierdetection` sit on branches the run never entered. A Turkish user with a constant column read "only variables with *yok* variation".
- **Detection signal:** following translated values through the R parse tree before fixing the named sites.
- **Prevention rule:** pair the run with a static trace before quoting a count. `check_i18n_padding` now also fails when a sentence is attached through a placeholder after a full stop (15 more, in jjstatsplot and jsurvival, fixed the same day with English and Turkish output unchanged). Test: "dataquality and outlierdetection translate whole sentences, not words filled into them".

### A probe that shows nothing passed

- **Failure mode:** the first notice-cycle probe reported `crosstable` and `summarydata` as correct although neither had emitted a notice in any run, and five more as correct although their ProtoBuf restore had failed in the harness.
- **Detection signal:** reading the counts (0 and 0) and the `asProtoBuf` errors instead of the TRUE flags.
- **Prevention rule:** a lifecycle probe must first show the state it claims to clear. `test-zzz-jmvcore-notice-run-cycle.R` asserts the warning text before it asserts its absence, and fails when the renderer's hide step is removed. Guide §18, "Refresh at `1a27eb2`".

---

## 2026-12-17 — library audit round 4 follow-up (ClinicoPathDescriptives)

### A promoted FAIL citation gate regressed on a 1.2.0 candidate, and two i18n checks had directional gaps

- **Failure mode:** After the 2026-12-06 Round 4 close (`63bfdcb`), `ClinicoPathDescriptives` moved to a 1.2.0 candidate (`6fc77a2`, 2026-12-16) that added `bulmer1979` to `jamovi/00refs.yaml` without a `url:`, left `NEWS.md` without a `1.2.0` heading (0 lines extracted by `.github/workflows/release.yaml`), and broke 6 additional assertions in `test-clinicopath-descriptives-audit.R` where valid runtime updates outpaced pinned tests (`outlierdetection` added `row_id`/`row_id_is_orig` to plot state; `vartree::text2` gated Pattern Table on `pattern && ptable`). Separately, `check_i18n_padding` only checked double-quoted `R/*.b.R` literals without unescaping `\n`/`\t`, and `check_i18n_catalog_scope` checked only unused `catalog.pot` entries while missing unextracted shipped `.()` strings (14 missed on `19ee212`) and `.po` vs `inst/i18n/*.json` drift. A pseudo-translator run on `6fc77a2` also exposed indirect variable-mediated `.()` nesting (`checkdata.b.R:2209,:2252`: `«Not assessed - «…»»`) and a dash-split HTML list item (`dataquality.b.R:2123`).
- **Detection signal:** Repeated `/library-audit learn` replay of `release_gate.py --root`, the vanilla sibling suite (with `ClinicoPath` refused: `318 pass, 7 fail`), R-side `fromProtoBuf` → `.createImage()` probes, and a module-scoped `«…»` pseudo-translator run on `6fc77a2`.
- **Prevention rule:** Run `release_gate.py --root <sibling>`, the sibling audit suite, and `release.yaml`'s `NEWS.md` extraction before committing any version bump — a FAIL gate only holds when executed. `check_i18n_padding` (FAIL) now covers single/double quotes, escaped `\n`/`\t`, and `R/*.R` helpers; `check_i18n_braced_escape` is promoted to **FAIL** (0 shipped across all five siblings, 17 umbrella debt); `check_i18n_catalog_scope` (WARN) now checks unused entries, missing shipped `R/*.R` `.()` strings, and `.po` vs `inst/i18n/*.json` sync. Avoid `.("...")` examples inside R `#` comments (`jamovi-compiler` extracts them). See [Round 4 CPD follow-up (2026-12-17)](vignettes/jamovi_library_review_guide.md#round-4-clinicopathdescriptives-follow-up-2026-12-17).

---

## 2026-12-10 — tutorial recorder and player

### The exported tutorial image grew with the window and could not be zoomed out

- **Failure mode:** the player sized the screenshot to the window width (`width:100%`), so on any window it was taller than the screen, and zooming out made it larger. Hotspots are placed in percent of the frame, so the frame also had to keep the image's shape.
- **Detection signal:** the user's report. The click-through check only asserted that the last step was reached, never that the page fits. Measuring `scrollHeight` against the window at six sizes showed an overflow at every one.
- **Prevention rule:** check a generated page at more than one window size, and assert the layout (page fits, hotspot lands on the image), not only that the script reaches the end.

### The recorder kept recording after `finish()`

- **Failure mode:** `attach()` left its listener live after `finish()`. The Cross Tables script then exported and clicked through the player in the same browser context, and those 17 clicks were appended to `project.json` (34 steps). The exported page was written before that and was correct, which hid it.
- **Detection signal:** `project.json` was 6.3 MB against a 2.8 MB export of the "same" content. It was noticed and explained away; a re-export from the file showed "Step 17 of 34".
- **Prevention rule:** a size that does not match its source is a finding, not a curiosity: count the records before moving on. `finish()` now stops the recorder, and the self-test clicks once after it.

---

## 2026-12-08 — library audit round 10 follow-up (jjstatsplot)

- **Failure mode.** An empty `menuIcons` map passed the icon check, and line breaks inside a direct translation splice hid it from the gate. A separate source version bump left the release notes under the previous version heading.
- **Detection signal.** The release gate fixtures reproduced both detector gaps. Running the release workflow's extraction against the 1.2.0 checkout returned an empty section. The audited 1.1.9 source, local tag and 1.2.0 checkout identify different revisions.
- **Prevention rule.** Verify the exact shipped `menuGroup` mapping and scan direct translation calls across line breaks. Exercise indirect string assembly with a pseudo-translator. Run the workflow's `NEWS.md` extraction against the candidate version. For a native notice lifecycle claim, restore the prior results into a fresh analysis and compare a warning-to-clean input change against a fresh run. See [the Round 10 follow-up](vignettes/jamovi_library_review_guide.md#round-10-follow-up-2026-12-08).

---

## 2026-12-07 — jjstatsplot module audit LOW pass: one convention, one helper

### The same statistic was described three ways in three analyses

- **Failure mode:** r = 0.45 was "moderate" in jjcorrmat, "weak" in jjscatterstats and "moderate" in linechart, which had its own cut-points. jjcorrmat cited Schober 2018 and Cohen 1988 for bands neither source uses. The three Fisher callers printed `OR` without saying it is the conditional MLE or which levels it compares.
- **Detection signal:** the module audit's cross-cutting table put each analysis's wording side by side. No per-analysis review can see this, because each analysis is consistent with itself.
- **Prevention rule:** a convention shared by several analyses lives in one top-level helper in `R/utils-ggstatsplot.R` (`.correlationBandKey()`, Mukaka 2012; `fisherExactSubtitle()$levels`). Each analysis maps the key to its own whole sentences and cites the source in its `.r.yaml` `refs`. When a sibling `00refs.yaml` lacks a key that the umbrella has, mirror `jamovi/00refs.yaml` (the "cited keys" route), then `--regen`.

### A sweep runner stopped after 20 of ~120 test files and exited 0

- **Failure mode:** the umbrella group runner called `test_file()` with no per-file `tryCatch`. One file errored outside a `test_that()`, the script stopped, and the wrapper reported success. The output simply ended at `test-statsplot2-arguments.R`.
- **Detection signal:** counting the `^test-` lines in the output (20) against the files the patterns match.
- **Prevention rule:** wrap each file of a sweep in `tryCatch` and print an ABORTED line. Check the number of files reported, not only the exit code. Judge failures by test name against a run on clean HEAD with the current tests overlaid (`git archive HEAD | tar -x`, then rsync `tests/testthat`). The result here: 353 failures were already there on HEAD; the 3 new ones were tests pinning `""` or old wording, and were updated.

---

## 2026-12-07 — jjstatsplot module audit: the previous day's fixes were half-wired

### A fix changed what was computed, but a panel still described the old method

- **Failure mode:** the 2026-12-06 release review switched `statsplot2`'s sparse 2 × 2 table to Fisher's exact test (plot and result sentence), but the Explanation panel still described the chi-squared test. In the same round, `jjridges` started reporting a skipped effect size separately, under a notice title ("not computed") that was also used for effect sizes that had been computed. `hullplot`'s `check_range()` allowed concavity 0–10 while `.a.yaml` offered 1–20, so values from 11 up stopped the analysis.
- **Detection signal:** a fresh-eyes `/audit-module` re-audit of the uncommitted fixes. Five of the 19 analyses came back NEEDS WORK; every test written for the original fixes still passed.
- **Prevention rule:** when a fix changes the method, statistic or scale, grep the analysis for every panel, note and notice that names the old method, and include them in the same change. A range check in `.b.R` must quote the `.a.yaml` `min`/`max`; write the test as "accepts every value its option declares".

### Two rendering sinks that turn ordinary text into stale or truncated output

- **Failure mode:** (1) `setContent("")` on an always-visible Html panel: the jamovi client skips an empty update, so the previous run's welcome or guidance text stayed on screen (5 analyses). (2) Notice content is parsed as HTML in jamovi 28.x, so a value such as `<LOD` opened a tag and swallowed the rest of the notice.
- **Detection signal:** the audit brief listed `setContent("")` as a known class to check; the `<LOD` case came from a probe that ran jjbarstats with that level and saw it reach the Notice content raw; the truncation comes from reading the jamovi client source and was not observed in the app.
- **Prevention rule:** clear an Html item with `"<div></div>"` (or bind `visible:`), never `""`. Every notice sink calls the shared `.noticeText()` (`R/utils-ggstatsplot.R`), which strips tags, decodes entities and breaks any remaining `<` before a letter, `/`, `!` or `?`. Fix the sink, not each caller. Tests: `test-jjstatsplot-library-audit.R`, "Module audit 2026-12-07" section; two older umbrella tests that pinned `""` were rewritten.

---

## 2026-12-07 — jjstatsplot 1.1.9 release review: an upstream bug every same-engine test agreed with

### Robust repeated measures with 3+ conditions printed the wrong effect size

- **Failure mode:** statsExpressions 2.1.1 `oneway_anova(paired = TRUE, type = "robust")` hands `WRS2::wmcpAKP()` a tibble; `listm()` takes `x[, j]`, which on a tibble stays a one-column tibble, so each condition has length 1. `jjwithinstats` and `statsplot2` showed δ(AKP) = -0.10 [-0.45, 0.23] beside F = 22.3, p = 1.7e-07; the matrix value is 0.54 [0.18, 0.87].
- **Detection signal:** the release profile's independent oracle (`WRS2::wmcpAKP` on the wide matrix). All per-analysis tests passed, because they compared the subtitle with statsExpressions, the engine that carried the bug.
- **Prevention rule:** an oracle has to compute the statistic by another route, not re-run the engine the analysis wraps. Fixed with `fixRobustPairedAKP()` (`R/utils-ggstatsplot.R`), which recomputes on a numeric matrix and rebuilds the expression with `statsExpressions::add_expression_col()`; with the AKP values unchanged it reproduces statsExpressions' expression exactly. `statsplot2` corrects `plot$plot_env$subtitle_df` too, because `extract_stats()` and the result sentence read it there. Test: `test-jjstatsplot-library-audit.R`.

### LOW follow-ups: six existing tests asserted the defects being fixed

- **Failure mode:** fixing the review's LOW items turned six existing tests red: an `expect_error()` pinned the whole-analysis rejection of an untyped reference range (`advancedraincloud`), a seed test expected "Random seed" on a parametric `jjdotchart` run where nothing is random, two `jjbetweenstats` tests required the "apply to the main figure only" disclosure for Split By, and two `jjdotplotstats` tests required "no Bayes factor caption" for three groups.
- **Detection signal:** running each analysis's umbrella tests before and after the fix, and comparing failing test names against a HEAD worktree.
- **Prevention rule:** a test that asserts a refusal, a disclosure or an omission pins a limitation, not a requirement. When the limitation is removed, rewrite the test to assert the new behaviour, with a breadcrumb; never restore the limitation to keep the test green. When writing such a test, name the limitation in its title ("discloses…", "is rejected…") so the next fixer can find it with a grep.

### A test stub's `.fmt(text, ...)` swallowed a `{t}` placeholder

- **Failure mode:** the method-lifting audit tests define a stand-in `.fmt <- function(text, ...)`. A new note called `.fmt(.("... {t}% ..."), t = threshold)`; R's partial matching bound `t =` to the `text` formal, so the "note" was the number 10 and `Table$setNote()` errored ("note must be a character vector"). The real `.fmt(.format_string, ...)` was never affected.
- **Detection signal:** the installed sibling suite (test A5, 1 error). The analysis's own tests and the umbrella audit file passed.
- **Prevention rule:** a stub must keep the real function's formals. In particular, a template formal before `...` must be dot-prefixed, like the real one, so no placeholder name can partially match it. Fixed in both module-audit A and B stubs.

### A test that lifts private methods into a stub broke when a method gained a private helper

- **Failure mode:** `test-jjstatsplot-module-audit-A-20261129.R` A5 copies named advancedraincloud private methods into a bare environment; `.fixedNativeRows()` started calling the new `private$.armVar()` and the test errored with "attempt to apply non-function". The analysis itself was fine.
- **Detection signal:** the installed sibling suite (210 tests, 1 error). Umbrella per-analysis groups, checked against a HEAD worktree baseline, showed failures that were all already present, test for test.
- **Prevention rule:** when a private method gains a dependency, grep the tests for `.audit_a_method(` and similar method-lifting harnesses and add it to their lists. Judge a red umbrella group against a baseline on clean HEAD, comparing failing test names as well as counts.

---

## 2026-12-06 — library audit round 4 close (ClinicoPathDescriptives): a WARN sat on top of a crash

### Reordered Turkish templates failed on affected branches

- **Failure mode.** Eight `tr.po` entries changed conversion order. For example, `%d` received
  a string where the English template expected `%s`. The December 19 replay above separates
  the seven reachable errors from the power template's lookup miss.
- **Detection signal.** While closing the September 16 LOW catalog finding, the team found
  all eight entries in the `check_i18n_po_formats` warnings.
- **Prevention rule.** Use positional markers (`%2$d … %1$s`). The gate now blocks
  incompatible formats. The sibling audit test exercises translated templates with typed
  arguments. Verify the actual language and values on the branch as well.

### A padded `.()` literal hard-wrapped over six lines was invisible to the padding check

- **Failure mode:** `crosstable`'s finalfit note was one `.()` literal wrapped across six source lines, so its msgid opened with `<br>` and a newline. `check_i18n_padding` matched line by line and never saw a literal that starts on one line and ends on another.
- **Detection signal:** a `getParseData()` test over every `R/<analysis>.b.R` written for the [LOW] fragments finding.
- **Prevention rule:** `check_i18n_padding` matches whole literals over the whole file and is FAIL (0 in all five; umbrella 6 → 8 debt). Indirect `setState(variable)` payloads, missing citation `url`, and shipped `TODO`/`FIXME` comments (`check_todo_comments`, new) were promoted to FAIL in the same pass, each at 0 shipped in all five siblings. Fixtures in `tools/test_release_gate.py`.

---

## 2026-12-06 — library audit round 10, third learn pass (jjstatsplot): the fix that taught the blank-cell rule broke it

### Raincloud shows `NaN` in 9 cells of its new native tables

- **Failure mode:** The HIGH (raincloud HTML tables → native `Table`s) was implemented first in the 2026-12-05 pass. It writes `NA_real_` for untestable statistics (skewness/kurtosis for n < 3 or constant groups, Shapiro-Wilk, non-estimable pairwise p). jmvcore sends a double `NA` as protobuf `d: nan`, and jamovi prints `NaN`. Measured at `jjstatsplot` `f8c44eb`: two constant groups beside a varying one give 9 visible `NaN` cells (4 + 4 + 1 `d: nan`), and a group of n = 2 gives 4. Later in the same pass, Finding 4 wrote the rule (write `""`, not `NA_real_`) and never re-applied it to Finding 1. The Finding 1 response claimed "`NA_real_` rather than `NaN`".
- **Detection signal:** third learn pass, re-reading closed findings against the pass's own new rule; a run-time `getCell()$value` sweep plus `d: nan` in `as.character(asProtoBuf())`. Missed by the class test, which asserted `!is.nan()` on `$asDF` (R tells NA from NaN; the screen does not) and only a protobuf *length*. No gate check exists, because the NA arrives through variables.
- **Prevention rule:** assert table cells at the level the user sees them: no double NA in a visible cell, and no `d: nan` on the wire, on an edge fixture that makes the statistic untestable (`vignettes/jamovi_tables_guide.md` → "Checking what the user sees"; guide §18 round 10). When a pass learns a rule, re-read the findings it already closed against it. Fixed 2026-12-06: `private$.cellNum()` in `raincloud`, plus 3 literal sites in `advancedraincloud`/`jjsegmentedtotalbar` found by the class sweep; guarded in `test-jjstatsplot-library-audit.R` by a parsed static check (5 hits on old code → 0) and a run-time check with a positive control. The Finding 1 response is corrected; the disposition stays DONE.

### Two round-10 lessons were broader or narrower than the facts

- **Failure mode:** (1) `Group$insert()` was recorded as "duplicates items"; the source shows it pads with `NULL`s *and* repeats the last item, and `Group$remove()` is a no-op (`after <- .items[index:length]`). No `$remove(` call is live today. (2) The pseudo-translator recipe hand-patched `parent.env(Class$parent_env)`; `testthat::with_mocked_bindings(. = fake, .package = "<module>")` already reaches the imports-env copy (testthat 3.3.2), and only `.package = "jmvcore"` fails.
- **Detection signal:** printing `jmvcore::Group$public_methods$remove/insert` (2.7.38) and an imports-env identity probe under `Rscript --vanilla`.
- **Prevention rule:** record the mechanism the source shows, not the symptom one run produced (library-audit Pitfalls 17, 52, 54).

---

## 2026-12-05 — library audit round 10 implement pass (jjstatsplot 1.1.9): minApp float trap, Group$remove() bug, Table blank-cell NaN, indirect list() blind spot, and check_text_number_cells promoted to FAIL

### Five empirical traps uncovered while closing all 7 actionable Round 10 findings + jamovi 2.7 build feedback

- **Failure mode:** Implementing the jamovi 2.7 maintainer compatibility fix (`ggforce >= 0.5.0` vs jamovi 2.7's `0.4.2`) and all 7 actionable Round 10 findings in `jjstatsplot` 1.1.9 (7 DONE, 1 standing DEFERRED; `release_gate.py --root` 12 → 2 advisories, 0 blocking; sibling suite 22/22 files, 2,092 pass, 0 fail, 0 err, 3 skips, `ClinicoPath` refused) exposed five concrete hazards not obvious from static source reading:
  1. **Unquoted `minApp: 28.0` crashes `jamovi-compiler`:** `js-yaml` parses `28.0` as JS number `28`, causing `jamovi-compiler/index.js:323` (`packageInfo.minApp.split('.')`) to throw `TypeError`. Separately, declaring `ggforce (>= 0.5.0)` while leaving `minApp: 2.7.27` failed lazy-loading on jamovi 2.7's CRAN snapshot (`ggforce 0.4.2`).
  2. **`jmvcore::Group$remove()` off-by-one bug & `Group$insert()` upper-bounds duplication:** clearing old `.notice*` slots via `$remove()` retains the target item instead of dropping it, and `$insert(i, item)` duplicates items when `i > length(items)`. Consolidating all 18 notice-emitting analyses onto native `jmvcore::Notice` required reusing slots in place via `Notice$set()` + `$setVisible(FALSE)` and branching `if (i <= length(items)) insert(i, item) else add(item)` (`R/utils-ggstatsplot.R::.renderNativeNotices()`).
  3. **`NA_real_` renders literal `NaN` in jamovi `type: number` / `integer` cells:** ProtoBuf inspection (`asProtoBuf()`) proved `NA_real_` encodes as `d: nan` (rendering literal `NaN` in jamovi UI), whereas `""` encodes as `s: ""` (blank in UI, `NA` in `$asDF`). Also confirmed in `jmvcore 2.7.38`: `Table$new(rows = 1)` still requires `addRow()` in `.init()`, `addFootnote()` attaches only to cells (`setNote()` is table-wide), and `Table$rowCount` is `double`.
  4. **Indirect `list()` packing and unlisted R package names evaded static regexes:** `check_text_number_cells` missed `jjsegmentedtotalbar::detailed_stats` (`stats_values <- list(...)` fed to a `setRow()` loop — caught by manual sweep), and `_R_PKG_LABEL` missed `easyalluvial` (`statsplot2.a.yaml:143` plus `ClinicoPathDescriptives/jamovi/alluvial.a.yaml:216`) and `RColorBrewer` (`jjsegmentedtotalbar.a.yaml:165,167,169`).
  5. **`testthat::with_mocked_bindings(. = ..., .package = "jmvcore")` does not intercept bare `.()` calls inside a loaded package:** because `parent.env(ns)` holds a copied import binding (`environment(Class)` is `NULL` on R6ClassGenerators), pseudo-translator tests must patch `.` in `parent.env(get("<fn>Class")$parent_env)` with `on.exit()` restoration.
- **Detection signal:** jamovi 2.7 maintainer build error (`namespace 'ggforce' 0.4.2 is being loaded, but >= 0.5.0 is required`), `jmvtools::prepare()` runtime crash test, ProtoBuf serialization checks (`helper-protobuf.R`), runtime rerun notice tests, manual full-module class sweeps, and `«...»` pseudo-translator runs in `tests/testthat/test-jjstatsplot-library-audit.R`.
- **Prevention rule:** always declare `minApp` as a 3-part semver string (`28.0.0`) and match CRAN-snapshot dependency floors (`check_min_app` **FAIL**, 0 across all 6 trees); route native notices through `.renderNativeNotices()` (recognised by `check_notice_channels`) reusing `.notice*` slots in place; write `""` for inapplicable cells in split typed tables and verify via ProtoBuf (`check_text_number_cells` promoted WARN → **FAIL**, 0 shipped across all 5 siblings + umbrella, 2 unshipped debt); include `easyalluvial` and `RColorBrewer` in `_R_PKG_LABEL`; verify `.()` whole-sentence rewrites with a `parent.env(Class$parent_env)` pseudo-translator fixture. Enforced by `tools/release_gate.py`, `tools/test_release_gate.py`, review guide §1, §2, §6, §9, §12, §13, §18 Round 10 addendum, §30; topic guides (`jamovi_module_patterns_guide.md`, `jamovi_tables_guide.md`, `jamovi_notices_guide.md`, `jamovi_i18n_guide.md`); `library-audit` Pitfalls 51–54 and `recurring-classes.md`.

---

## 2026-12-05 — library audit round 10 (jjstatsplot 1.1.9): deferred WARNs, inherited titles, paste splices, multi-line text cells, notice drift, and undeclared ribbon icons

### Raincloud HTML tables shipped as a HIGH while already flagged by the gate; notices escalated to MEDIUM

- **Failure mode:** `jjstatsplot` 1.1.9 (`cfe895f`, report dated 2026-12-03) shipped 8 findings (1 HIGH, 1 MEDIUM, 6 LOW) on a gate reading 0 blocking:
  - `raincloud` rendered four statistical tables (`statistics`, `normality`, pairwise and omnibus `comparison`) as hand-built HTML `<table>` markup after `advancedraincloud` was migrated (`check_html_tables` already flagged all 3 methods / 4 tables on `cfe895f`, deferred under WARN).
  - Four incompatible notice mechanisms coexisted in one module (7 Preformatted plain-text, 6 styled HTML `<div>`, 3 native `jmvcore::Notice`, plus `jwaffle` writing dual channels — and the new detector also caught `jjridges` and `jjscatterstats` writing two channels), alongside 21 bare English severity prefixes (`"ERROR: "`, `"IMPORTANT WARNING: "`) bypassing `.()`. Our round-7 jamovi feature-request draft (`drafts/2026-10-24 jamovi feature request - Notice with title and body.md`) remained unfiled.
  - `jamovi/icon.svg` was never wired via `menuIcons:` in `jamovi/0000.yaml` and carried a duplicate `inst/jamovi/icon.svg` — true of all 5 sibling modules and the umbrella.
  - `linechart` and `lollipop` summary tables still pushed R-formatted numbers (`private$.fmtNum()`, `base::format()`) into `type: text` columns — the exact second half deferred without a breadcrumb when round 2 (`2026-08-18`) marked the finding DONE.
  - Three `paste()` / single-word `ifelse()` `.()` splices (`jjpiestats.b.R:297-302`, `lollipop.b.R:1200`, `jjarcdiagram.b.R:1220,1249-1250`) carried no padding inside `.()`, plus 3 unwrapped `statsplot2` notes already listed under `check_untranslated_prose`.
  - ~90 individual controls across 10 analyses stayed Title Case because `.u.yaml` omitted `label:` and inherited `.a.yaml`'s `title:` (round 2 swept `.u.yaml` only; `jamovi_a_yaml_guide.md` and `create-function.md` taught Title Case option titles); 30 labels exposed R package/theme names (`ggpubr`, `theme_minimal`, `ggplot2`, `ggalluvial`); and `Cramér's V` lost its accent in 3 sites (`jjsegmentedtotalbar.r.yaml:215`, `statsplot2.b.R:349,:354`, plus `OncoPath` 1 and `ClinicoPathDescriptives` 1).
- **Detection signal:** the library reviewer (`2026-12-05 jjstatsplot` [HIGH/MEDIUM/LOW]). Existing detectors missed 6 classes because: `check_text_number_cells` used a single-line regex (`[^\n]*`) and ignored custom `.fmt*()` helpers (and on first rewrite a file-level alias map shadowed `summary` with `correlation`); `check_i18n_padding` cannot see `paste()` splices with spaces outside `.()`; no check resolved effective `.u.yaml`→`.a.yaml` control case, notice channels/bare prefixes, or `menuIcons:`; and `check_collapsebox_titlecase` condoned `"(ggpubr)"`/`"(visdat)"` while `check_label_notation` checked only `pkg::fn`, `(camelCase)`, and bare `Fleiss`/`Cohen kappa` inside `.()`.
- **Prevention rule:** treat any shipped `check_html_tables` WARN as release-blocking; never mark a two-part finding DONE when half is deferred without a PARTIAL disposition and breadcrumb; check effective `.u.yaml`/`.a.yaml` labels and keep guide/template examples in sentence case; standardise on one notice channel per module (prefer `jmvcore::Notice`) and wrap severity prefixes in `.()`; declare `menuIcons:` in `0000.yaml` and drop duplicate `inst/jamovi/icon.svg`. Enforced by `tools/release_gate.py` (`check_menu_icons`, `check_notice_channels`, `check_i18n_splices`, `check_control_sentencecase`, upgraded multi-line per-table `check_text_number_cells`, extended `check_label_notation`, all WARN with fixtures in `tools/test_release_gate.py`); review guide §1, §2, §6, §9, §12, §13, §18 Round 10, §26, §30; six topic guides; commands and skills. Learn pass only: no runtime analyses, schemas, sibling repos, or personal memory were modified.

---

## 2026-11-30 — meddecide 1.1.8 re-review: checks that validated the number but not what surrounds it

- **Failure mode:** a module released as "1.1.7 passes all checks" the same morning still had:
  - a wrong p-value. Stuart-Maxwell/Bhapkar df = k, because `eigen()` noise (~1e-13) beat an
    *absolute* `k * max * eps` (~4e-14) rank tolerance. The in-code comment had validated the
    statistic on 1,499 tables, never the df.
  - two options that did nothing in jamovi:
    - the LOESS cutpoints needed `fANCOVA`, which cutpointr only Suggests;
    - "Bootstrap iterations" fed cutpointr's `boot_runs` (validation) instead of `boot_cut`.
  - "NaN" in cells the notes call blank, in 7 of 15 analyses.
- **Detection signal:**
  - independent oracles that check the whole displayed row (df and p, not only the statistic);
  - an engine-order harness that sweeps every visible cell for `is.double(v) && is.na(v)`;
  - running the option in the jamovi app, where only Imports are installed.
  - Two follow-ups were found only by a cold review of the fix diff. Advice text written for a
    removed mutual exclusion survived the removal. A helper that newly returned `NA_real_` fed
    callers that write cells.
- **Prevention rules:**
  - Rank tolerances are relative (`sqrt(.Machine$double.eps) * max(ev)`); test df, never only the
    statistic.
  - A method that reaches a package through another package's Suggests needs that package in the
    module's `extra_imports`, plus an `@importFrom` in `zzz_imports.R` for R CMD check.
  - When an option's `cutpointr`/engine argument has two similar names (`boot_runs`/`boot_cut`),
    test that changing the option changes the output.
  - Run the NA-cell sweep before every release. A display pass at the end of `.run()` is the
    root-cause fix for files that use `NA_real_` as "not available".
  - When removing an option exclusion, grep for every sentence that told users how to get around it.

---

## 2026-11-30 — OncoPath 1.1.7 re-audit: results that depended on how data were spelled

- **Failure mode:** the day after a "READY" 1.1.6 report, five independent oracle reviews found no
  wrong headline estimate but four S2 defects the previous audit, testthat (640) and the release
  gate all passed: a `.fmt()` placeholder with an underscore (`{p_str}`) printed literally in the
  pathagreement trend table; a group mode taken with `sort(table())[1]`, so renaming a category
  changed the discordant-case list (33 vs 18); ordinal Krippendorff's alpha on unordered text
  factors used alphabetical order (0.035 vs a true 0.552); and an unmeasured NE visit set the
  waterfall censoring time (median DoR 12 vs 9). Also `paste0()` over zero matches returns `" ()"`,
  not `character(0)`, which put a phantom value in a swimmerplot notice.
- **Detection signal:** invariance tests, not value tests — relabel a category, add a label that
  carries no data, rename a placeholder — each compared with an independent oracle.
- **Prevention rule:** for any statistic built from category labels, add one test that relabels
  (or reorders) the categories and asserts the same result; never take `[1]` of a sorted table
  without deciding what a tie means; gate every "ordinal" computation on an actual order
  (`is.ordered`, or increasing numeric codes), never on factor level order; guard `paste0()` over
  a logical mask with `if (!any(hit))`. The engine harness (serialize/save/reload/redraw) passed
  on both 1.1.6 and 1.1.7: it catches transport bugs, not these.
- **Then the GUI found what every R-side check missed.** In the real jamovi client, pathagreement
  rater clustering failed with `Table$setRow(): rowKey 'A' not found`, and the trend table failed
  with `rowKey 'Cases 1-16' not found`. jamovi runs `.init()` with the columns but zero data rows,
  so rows keyed on cases or gated on `n >= 5` were never created. `pathagreement(data = d)` in R
  passes the full data to `.init()`, so testthat (665), `R CMD check`, the release gate and the
  engine harness (whose `build()` also passes full data to `$new()`) all passed. The GUI also showed
  an always-visible empty Group (a Group's own `visible:` is inert when a child has none) and an NA
  cell rendered as `NaN`.
- **Prevention rule:** a row set may be built in `.init()` only from options and column structure,
  never from `nrow()` or observed values; otherwise rebuild it at the start of `.run()`. Test with
  `Class$new(options, data = d[0, ])$init()` followed by `private$.data <- d; $run()`. Before a
  release, run every analysis once in the jamovi client. Without computer-use tools, start
  `jamovi.server` headless and drive it with Playwright (memory: jamovi GUI via local server).

## 2026-11-30 — jjstatsplot 1.1.7 re-audit: results that never reached jamovi

- **Failure mode:** three references in `jamovi/00refs.yaml` had unquoted numeric `pages:`
  (`1541`, `4684`, `2445`). jmvtools compiles them to numbers in `R/00jmv.R`, and jmvcore's
  `Analysis$asProtoBuf()` assigns `pages` (like author/title/publisher/url) to a protobuf string
  field without `paste()`. Every `jjdotchart` and `jjcorrmat` run failed to serialize with
  "cannot convert to string", so in jamovi neither analysis could display results. The previous
  day's 19-analysis audit, testthat (1524 expectations) and the release gate all passed: none of
  them serializes the analysis response.
- **Detection signal:** the engine harness (installed module in jamovi's own R, `.save()`
  returning 0 bytes). See `development-scripts/audit_jjstatsplot_engine_2026-11-30/`.
- **Prevention rule:** quote every `pages:` value in `00refs.yaml`; before a release, run the
  engine harness (serialize + save/reload + redraw) for every shipped analysis, not only testthat.
  Guarded for jjstatsplot by `D-REFS` in `test-jjstatsplot-release-1-1-7-D.R`.
- **Also:** an audit that re-verifies yesterday's fixes found 1 S1 and 7 S2 defects it had missed
  (position-paired McNemar on mismatched labels, alphabetical change-score follow-up, ignored
  repeating Subject ID), so a "comprehensive audit" note in NEWS is not evidence of correctness.
  Three umbrella statsplot2 tests still expected notices after the 1.1.6 move to `reject()`.

## 2026-11-29 — jjstatsplot module audit repairs

- **Numerical counterexamples:** tied-perfect Spearman tests need the actual tied-margin
  permutation count; shortest-path tie tolerances must scale with the compared distances;
  unestimable correlations must remain missing at the plotting boundary.
- **Data and names:** isolate dependency aesthetic names and working/summary columns from
  selected user names. Normalize genuine missing factor codes locally while retaining literal
  `NA` categories, ordering and label/value metadata.
- **Lifecycle and controls:** retain output clearing before configured fatal rejection and
  propagate restart conditions. GUI manual edits select Custom before R preset defaults can
  overwrite the displayed controls; explicit R preset behavior remains available.
- **Output contracts:** advanced raincloud uses native numeric tables, report text describes
  completed steps, and optional educational panels have explicit controls. Module-wide theme,
  remaining HTML-table and full translation work stays deferred.
- **Verification:** regressions replay immutable original sources and repaired sources; generated
  headers/docs and sibling distribution use the compiler/builder. See the module repair report
  for exact current checks and the separate native-desktop/clinical/release limitations.

## 2026-11-28 — qualify the dependency minimum and repair release-test assumptions

- **Failure mode:** the ggstatsplot minimum copied an incorrect source comment. Version 0.13.0
  prepends a package name to the already qualified palette and ignores `subject.id`; current
  1.1.1 tests therefore hid an unsupported allowed installation.
- **Repair:** both package descriptions require ggstatsplot >= 1.0.0 and its effective R >= 4.3.0
  prerequisite. The source comment and existing dependency-contract regression agree. The updater's
  actual metadata write paths preserve these constraints. No statistical defaults or methods changed.
- **Metadata and tests:** jjstatsplot CFF now identifies the plotting module and credits the umbrella
  separately; NEWS folds development notes into 1.1.6. Six canonical release tests use correct fixture,
  namespace, initialization and option-update assumptions; a simulated R6 transition is labeled as such.
- **Evidence:** frozen-original dependency declarations fail the repaired contract test; both repaired
  trees pass. An isolated installation of the official ggstatsplot 1.0.0 tag passes 216 numerical/API
  checks and all 19 nominal analyses. See the release-fix report for final package/test counts and limits.

## 2026-11-28 — test namespaces follow the package under test

- **Failure mode:** shared test preambles selected an installed umbrella or inherited global
  helper before the sibling package. A passing sibling test could therefore exercise another build.
- **Detection signal:** frozen-original resolver probes failed for jjstatsplot, jsurvival and
  meddecide when another package or inherited object was available. Direct `DESCRIPTION` lookup
  also needed an installed-check path, where the source file is absent.
- **Prevention rule:** local `DESCRIPTION` is authoritative; otherwise use the explicit testthat
  package context and reject missing identity. Retrieve wrappers/classes with `inherits = FALSE`.
  Umbrella tests may resolve `ClinicoPath`; sibling tests resolve their own module. The namespace
  scanner checks executable umbrella references and common aliases while allowing metadata/comments.
- **Verification:** 26 canonical test/helper files and their sibling copies were repaired. Final
  unmasked sibling suites pass 922 jjstatsplot and 1,692 jsurvival expectations with ClinicoPath
  unloaded; meddecide helper probes and a real installed-layout fixture pass. Six sibling test
  trees have no detected foreign umbrella resolution. See `quality-reports/TEST_NAMESPACE_OWNERSHIP_2026-11-28.md`.

## 2026-11-28 — jjstatsplot check-module repairs: preserve restarts, bound canvases, validate roles

- **Failure mode:** six ridge/arc/pie error handlers replaced checkpoint restart signals with notices
  or fresh rejections. Bar, histogram, pie and correlation-matrix canvas sizes grew with split levels
  or variable count without a ceiling. Raincloud factor conversion could overwrite its numeric outcome
  when roles shared a column.
- **Detection signal:** source-handler probes, actual 10,000-level canvas requests, and the raincloud
  public wrapper. Focused regressions failed on frozen originals (restart 20 failures, dimensions 63,
  role validation 6; zero skips). The sizing-class sweep extended the original two-analysis finding
  to pie and correlation matrices.
- **Prevention rule:** rethrow restart conditions before ordinary error handling; bound every bar/
  histogram image dimension and grouped pie/correlation width at most 4096; reject outcome reuse before
  categorical coercion. Three shipped audit test files enforce these contracts and preserve ordinary
  errors, normal image sizes, and valid categorical-role reuse.
- **Behavior check:** nine normal original/repaired runs have identical table values, text and image
  state/sizes. The existing spelling regression now requires the American invalid-color warning.
  Statistical methods, cutoffs, option defaults and routing were retained. See the repair report in
  `quality-reports/` for the final sibling suite and bounded verification evidence.

## 2026-11-28 — library audit round 4 (jjstatsplot): refresh the measured tree and the test boundary

### Resolved findings stayed open in guidance, while renderer tests were described as native reopening

- **Failure mode:** after two learn passes, round-4 guidance still called correlation rows and the
  dead arcdiagram Remote open; the status scoreboard still showed 14 unanswered findings. The
  report's fresh-render fixtures copy the same state object, inject data and call private renderers.
  They measure drawing without `.run()` and serialized size, not an engine reload or desktop reopen.
- **Detection signal:** read every finding and prior jjstatsplot response, trace sibling history
  (`729c062` summary-only row fix; umbrella `f78966d93` versus sibling `bd15f6e` Remote removal),
  reconcile the current gate on audited `081a5de` and all five siblings, and inspect test bodies.
- **Prevention rule:** review guide §18 now gives all 14 classifications, dated per-root counts and
  explicit coverage limits. Create/review/check-module commands require sibling metadata and
  distinguish direct render, serialization round trip, engine dataset reload and desktop reopening.
  `check_dotted_options` is now FAIL after a zero-hit umbrella/five-sibling sweep; the new regression
  fails with the old WARN and passes with the shipped FAIL, preserving D/P/T promotion debt.
- **Verification:** full Python gate selfcheck passes. The sibling audit file under `Rscript --vanilla`
  passes 89 expectations, zero failures/errors, one umbrella-only skip; installed ClinicoPath remains
  unloaded. The existing jjstatsplot spelling blocker remains (gate 1 blocking / 3 advisory).
  Dispositions stay 13 DONE / 1 DEFERRED; analysis sources, versions and personal memory were not changed.

## 2026-11-28 — jjridges `visible: (x_var && y_var)` errored every run

- **Failure mode:** replacing jjridges' paired `.init`/`.run` `setVisible()` calls with a declarative binding, I wrote `visible: (x_var && y_var)`. jmvcore evaluates `visible:` in R with each option bound to its value, and a `Variable` option holds a string, so `"v" && "g"` is `invalid 'x' type in 'x && y'` and the analysis could not run at all (`Could not evaluate 'x_var && y_var'`). Bare `(grvar)` works, which made the `&&` form look safe.
- **Detection signal:** the jjridges test files went from passing to `err=` on almost every test (e.g. basic 39 errors, validation 35) right after the edit.
- **Prevention rule:** a `Variable`/`Variables`/`Terms` option inside `&&`/`||` is always `length(opt) > 0`: `visible: (length(x_var) > 0 && length(y_var) > 0)`. Check a new expression with `<name>Options$new(...)$eval("(...)")` for empty, partial and complete selections before running the suite.

## 2026-11-28 — lassocox validation test sourced a stale file list

- **Failure mode:** `test-lassocox-validation.R` sources `lassocox.b.R` and its helpers by hand. When `.populateSurvivalTable` moved to `R/utils-survival-tables.R` on 2026-11-08, the hand-written list was not updated, so 13 tests on master errored with `could not find function ".populateSurvivalTable"` and 11 more failed. PR #130 then added a check indexed by coefficient row label; since the 2026-11-07 labelling change, labels read `x2: High (vs Low)`, not the design column `x2High`. It also compared at 1e-12 against an uncentred `cv.glmnet` fit, which the backend no longer matches bitwise because it centres the design first.
- **Detection signal:** running the file on its own while rebasing #130. Under `load_all()` the whole namespace hides the missing source line.
- **Prevention rule:** a test that sources helpers by hand must be re-run on its own whenever a helper it calls moves file (`test-zzz-analysis-file-naming.R` names the owner). Map module coefficients through the encoding table's `column`, never through the display label. A reference fit is compared at optimizer precision; the KKT stationarity check is the exact oracle.

## 2026-11-28 — archived indirect dependency broke every CI run (mltools)

- **Failure mode:** CRAN archived `mltools` on 2026-11-11. `bcm-uga/hdmax2` (in Imports for the draft `causalmediation`) imports it, so pak's `lockfile_create("deps::.")` could not solve and every Ubuntu R check failed in ~90 s, on any PR, whatever it changed. The first fix, `cran/mltools` in `Remotes:` alone, still failed: pak applies the root's `Remotes` only to packages the root itself declares, never to a dependency's dependency.
- **Detection signal:** "Could not solve package dependencies … mltools: Can't find package called mltools" in the `setup-r-dependencies` step. A one-line vignette PR (#131) failing the same way as a code PR (#133) showed it was infrastructure.
- **Prevention rule:** when a dependency of a dependency is archived, declare it in `Imports` and add `cran/<pkg>` to `Remotes`, which also fixes `install_github` for users. Verify with `pak::lockfile_create("deps::.", lib = <empty dir>)`: against the normal library pak reports the installed copy and passes when CI would fail.

## 2026-11-28 — agreementintro route catalogue went stale

- **Failure mode:** `.agreementIntroCatalog()` (`R/agreementintro-rules.R`) hard-codes each target's menu group, version and state, and the "Agreement Analysis Catalogue" table shows them. Nothing updates it: the updater stamps versions into `.a.yaml` only. So 5 entries still said 1.1.1 after the 1.1.6 stamp, and `pathagreement` still read OncoPathT / testing after it was promoted to OncoPath. A user would have been told the analysis was in the test module.
- **Detection signal:** `test-agreementintro.R` "catalogue routes and every recommended enum exist in actual target schemas", which has 6 failures comparing the catalogue with the yaml.
- **Prevention rule:** promoting or version-bumping an analysis that agreementintro routes to means editing the catalogue too. The schema test is the guard, so run `test-agreementintro.R` after any promotion or `_updateModules.R` stamp. It cannot be derived at run time, because the targets live in other modules.

## 2026-11-28 — tableone save-and-reload tests failed outside jamovi

- **Failure mode:** 5 tableone tests (3 in `test-tableone-audit-fixes.R`, one each in `-label-collisions.R` and `-review-fixes.R`) failed. jmvcore 2.7.38 calls `RProtoBuf_new`/`_serialize`/`_read`, aliases that are `NULL` until the jamovi engine fills them. So `asProtoBuf()` errored with `could not find function "RProtoBuf_new"`. `.save()`/`.load()` caught the same error and only printed it, so the save/load test read back an empty analysis and failed on content instead. `skip_if_not_installed("RProtoBuf")` passed, because the package was installed; the shim was what was missing.
- **Detection signal:** the "Error in RProtoBuf_serialize(...)" lines in the run log. The label-collision failure was a content diff with no error, which hid the shared cause.
- **Prevention rule:** a test that crosses the protobuf boundary calls `local_jamovi_protobuf()` (`tests/testthat/helper-protobuf.R`). It binds the aliases to the real RProtoBuf functions for that test only; serialization is not mocked. After the fix: 671 expectations, 0 failed, 2 skips (the Turkish-catalogue tests). The five earlier copies of the shim now call the helper too: agreementintro, jjsegmentedtotalbar-release-review, lassocox-audit-fixes, `pa_lifecycle_transport()` in pathagreement-lifecycle, and zzz-jmvcore-notice-run-cycle. jjstatsplot carries a hand-placed copy of the jjsegmentedtotalbar test, so the helper was copied there by hand as well; `mirror_to_submodule.R` skips helpers when `copy_test_files: false`.

## 2026-11-28 — last three shipped reject-swallow sites (pathagreement, psychopdaROC, tableone)

- **Failure mode:** after multisurvival, `reject_swallowed` still listed 3 shipped sites, none of them a live swallowed rejection. `pathagreement::.calculatePABAK()` rejected fewer than 2 raters, which `.run()` already rejects first: a dead guard, now deleted. `psychopdaROC` wrapped a `.prepareVarData()` re-call in a catch-all returning `character(0)`. Every marker had already passed that call unguarded in the main loop, so the handler could only ever swallow a restart; it is removed. `tableone`'s arsenal path rejected from inside its `tryCatch`, so the handler re-wrapped the message as "Error creating arsenal table: Formatting changed missing values…". The check now runs before the `tryCatch`.
- **Detection signal:** `tools/release_gate.py` `reject_swallowed`, shipped count 3 → 0 (umbrella all-analyses view 47 → 44; the 44 are all in D/P-parked analyses).
- **Prevention rule:** a guard that `.run()` already enforces is dead code inside a sub-analysis, so delete it rather than catch it. Keep a validation step outside the `tryCatch` that wraps the third-party call. Also, I told the user "14 remaining shipped sites" from a misread count; read the shipped number off the gate before quoting it.

## 2026-11-28 — multisurvival reject-swallow sites

### Eleven flagged sites: one real rejection, four swallowed restarts, and a detector that could not see a cache

- **Failure mode:** `reject_swallowed` listed 11 `tryCatch` sites in `multisurvival`. Ten reached `reject()` only through `.cleandata()`/`.cox_model()`. Those are per-run cache wrappers, first called with no handler in `.executeAnalysis()`, so a rejection had already reached jamovi before any flagged handler ran; later calls return the cache. The eleventh, `.calculateRiskScore()`, used `jmvcore::reject("Some groups have zero observations")` as control flow ("try fewer groups") inside its own catch-all. Separately, four handlers wrapped code that reaches `private$.checkpoint()` (PH diagnostics via `.cox_ph()`, the performance-metrics loop, both nomogram handlers), so a restart became "diagnostics unavailable" or "Nomogram calculation error".
- **Detection signal:** tracing each site's chain in the detector showed every path ending at the cached `.cleandata()`. A second pass over checkpoint reachability found the restart sites, which the reject check itself does not model.
- **Fix:** `createRiskGroups()` returns `success = FALSE` and wraps only `cut()`. The four handlers start with `if (identical(e$code, "restart")) stop(e)`. The gate skips a per-run cache wrapper (`if (!private$.flag) { ...; private$.flag <- TRUE }`) when the analysis also calls it outside every `tryCatch`. That removed exactly multisurvival's 11 hits (umbrella all-shipped view 58 -> 47); the call ORDER is not checked (`ponytail:` note).
- **Prevention rule:** a restart test makes the callback fire only from a checkpoint inside the handler under test (owner, then `tryCatch`, then callee in `sys.calls()`). Otherwise an unguarded checkpoint elsewhere raises it and the test passes against the bug. A `flush = TRUE` checkpoint needs `RProtoBuf_serialize()`, which only the jamovi engine defines; an inert stub in the global environment lets it reach the callback. When a loop runs several cases, make each assertion safe for a non-error result, or the first failure hides the rest.

## 2026-11-27 — check-module jjstatsplot: four follow-up fixes

### A validation reject() became a notice on a "completed" jjridges analysis, and three tests pinned it

- **Failure mode:** `jjridges` `.run()` wrapped `.validateInputs()` and `.validateData()` in catch-all `tryCatch` handlers that turned every `jmvcore::reject()` into an ERROR notice, hid the outputs and returned. jamovi never reached its error state. Three tests (`test-jjridges-edge-cases.R` "empty dataset" and "single group level", `test-jjridges-validation.R` VAL-14 and IR-01) asserted the swallowed behaviour, one with a comment claiming an R error "would blank the whole analysis".
- **Detection signal:** the new `reject_swallowed` gate check (7 jjstatsplot hits). Reading each one showed 3 handlers that re-raise (`stop(e)` in `jjbarstats`/`jjpiestats`, a re-`reject()` in `jwaffle`) and 2 `statsplot2` sites reachable only if a package declared in Imports is missing. Only the 2 `jjridges` sites were real.
- **Prevention rule:** call the validator directly; a handler may tidy up only if it ends in `stop(e)`. The gate now skips handlers that re-raise or reject again (self-test in `tools/test_release_gate.py`). A test that expects a validation failure to *complete* is pinning the defect: rewrite it as `expect_error()`, keeping the recovery assertions.

### Renderer warning() calls hid four plot fallbacks in advancedraincloud

- **Failure mode:** `.plot()` reported a ggrain failure (falls back to standard geoms) and trial-arm/time-point label-count mismatches (default labels used) with `warning()`, which jamovi never shows. Twelve other renderer warnings were already mirrored by `.run()` notes, so only these four were silent.
- **Prevention rule:** a renderer cannot write to a results element, but it can write to the plot: use `.appendPlotNote()` (caption) for a condition that only the renderer sees.

### A statsplot2 validation oracle hit the formula.tools bug the module shields against

- **Failure mode:** `test-statsplot2-validation.R` C12 computed its Welch ANOVA reference with a raw `stats::oneway.test()`. Once formula.tools (via logistf) has registered `as.character.formula`, that fails with "a two-sided formula is required", and the error aborted C12 and the C13-C15 checks after it. The module was right; its calls are wrapped in `withBaseFormulaChar()`.
- **Prevention rule:** in this repo, an oracle that calls `oneway.test()` runs under a base-formula shield (`sp2_base_formula()`, `jb_base_formula()`). An oracle line that errors hides every expectation after it in the same `test_that()`.

### statsplot2's plot-fallback handlers swallowed checkpoint restarts, and two package rejects that could never fire

- **Failure mode:** `.generatePlot()` and `.plotGrouped()` (both reached from `.run()`) wrap the specialised plot calls in catch-all handlers that fall back to a basic plot. `.plotAlluvialGG()` calls `.checkpoint()` inside them, so a restart (`simpleError`, `code == "restart"`) became a fallback plot of the old options. The gate flagged these sites for `requireNamespace()` + `reject()` guards on ggalluvial/dplyr/easyalluvial. Those are Imports, and `.run()` already reports a missing package as a notice.
- **Detection signal:** `reject_swallowed`, the last 2 jjstatsplot hits. My first regression test passed with and without the fix for two reasons. The callback asked for a restart on every call, so the fallback's own checkpoint re-raised it. And the "unfixed" copy still held the fix, because ugrep treats a mid-pattern `$` as an anchor and `grep -v 'e$code'` removed nothing.
- **Prevention rule:** a handler around code that checkpoints starts with `if (identical(e$code, "restart")) stop(e)`. A restart test lets the callback fire **once** and asserts that it fires once; a test that always restarts passes against the bug. To build an unfixed copy, use `grep -F` (or Python), and check that the copy differs before trusting a "fails without the fix" result.

### Four advancedraincloud tests read a cache the analysis no longer keeps; one Glass test outlived its convention

- **Failure mode:** moving the plot to `requiresData` removed `private$.analysis_data <- state_df`, and `test-advancedraincloud-release-review.R` now asserts that field stays NULL. Four tests in `test-advancedraincloud.R` still passed it to the HTML builders, so they got NULL: two crashed (`group_by` on NULL, a zero-length `if`), one snapshot became "requires at least 2 groups", and one row count was NULL. Separately, `0b1dc62da` (2026-11-12) made `glass_delta` standardise by group 1's SD and added `glass_delta_g2`. A module-review test still expected group 2's SD from `glass_delta`.
- **Detection signal:** the failures matched on a scratch copy without the check-module edits, so they predated that work.
- **Prevention rule:** tests get an analysis's rows from the method `.run()` and the renderer use (`.prepare_analysis_data(emit_notes = FALSE)`, via `prepared_rows()`), never from a private cache. When a convention changes on purpose, rewrite its oracle test in the same change and test both variants. Here the CI oracle is the heteroscedastic Glass variance (Algina, Keselman & Penfield 2006), checked for each reference group.

### jwaffle showed its validation error twice; three stop() messages were untranslatable

- `jwaffle` wrote the error into the `todo` panel as HTML and then re-rejected it. The handler now only clears the cached plot and the `todo` panel, then calls `stop(e)`. `jjsegmentedtotalbar` (2 sites) and `jjbarstats` `stop()` messages are wrapped in `.()`/`.fmt()`, as are the `jjridges` notice titles. The Turkish is in the umbrella `tr.po`.

## 2026-11-27 — library audit round 4 (jjstatsplot 1.0.81), second learn pass: the round table was out of date, and the state check had one more blind spot

### The guide said three jjstatsplot classes were "still open" a day after their responses said DONE

- **Failure mode:** The 2026-11-26 learn pass wrote the guide's Round 4 table and `recurring-classes.md` rows *before* the implement pass. Implement then closed the state, `lollipop::summary` `clearWith` and `.()` splice findings, but nothing went back to the rows, so the guide still said "`lollipop::summary` still does not", "`raincloud`/`hullplot` still need runtime measurement" and "live splices at `jjarcdiagram.b.R:1429`". The INFO TODO response said "seven remaining"; the sibling holds two, both comments about the `todo` results item.
- **Detection signal:** A second learn pass compared every row with the code in the umbrella and in `../jjstatsplot` (gate `0 blocking, 3 advisory`, the sites read by hand).
- **Prevention rule:** After implement, re-read the round's rows against the code, not against the responses. Guide §18, Round 4, "What to do differently" item 5.

### `check_state_payload` missed `plotState <- list(data = analysis_data, ...)`

- **Failure mode:** The indirect branch resolved a `setState(var)` payload to its `list()`, but checked list values only against `_HEAVY_NAME`. `analysis_data` was known only as a bare payload, so the branch caught 3 of the reviewer's 5 sites on `081a5de` and missed `raincloud`.
- **Detection signal:** Reconciling the gate with the reviewer's list on a clone of the audited commit.
- **Prevention rule:** `_STATE_LIST_VALUE` adds `analysis_data` to the list-value side only, giving 4/5 on `081a5de`. Across all six trees it added exactly one new hit, a true positive: ClinicoPathDescriptives `outlierdetection` stores its full `analysis_data` in plot state. It was fixed the same day: state is now the per-row score vector, and the image has `requiresData: false`. `hullplot` sets a helper's return value, which no name pattern can judge, so the `serialize()` size assertion in `test-jjstatsplot-library-audit.R` stays its guard (`tools/release_gate.py`).

### `outlierdetection` showed a generic error panel on a "complete" analysis when a method's own check failed

- **Failure mode:** `.run()` wrapped `private$.perform_outlier_detection()` in a catch-all `tryCatch`. Every specific `reject()` inside it ("Multivariate methods require multiple variables", "The MCD method needs the MASS package") became an HTML "Outlier Detection Error" panel, with the advice "try Robust Z-Score", and jamovi marked the analysis complete. The catch also swallowed `.checkpoint()` restarts. CLAUDE.md and guide §16 already stated the rule, but nothing checked it.
- **Detection signal:** A scan written during the 2026-11-27 learn pass, for catch-all `tryCatch` blocks around code that reaches `reject()` transitively, found 27 sites in shipped `.run()` paths across the five modules, and 14 more in renderers.
- **Prevention rule:** Wrap only the third-party call; here `performance::check_outliers()` now raises one plain `reject()`, with Turkish added to the umbrella `tr.po`. The `linechart` renderer no longer wraps `.cleanData()`. `release_gate.py` `check_reject_swallowed` (WARN) lists the other 26 sites (OP 1, CPD 1, JJ 7, MD 4, JS 13); guide §16 "Enforce it". A test that read the message from the warnings panel (`test-outlierdetection-release-review.R`) now reads it from the error.

### OncoPath failed the release gate on `pathagreement`: three false requiresData FAILs, one real export bug, one cut-off string

- **Failure mode:** (1) `check_requires_data` flagged four `pathagreement` plots as reading `self$data` without `requiresData: true`. Three were false positives: their helpers return the saved value first (`if (private$.restored_plot) return(...)`). The fourth was real: `.trendOrder()` had no guard. With the data `NULL` on a redraw or export, it fell back to row order whenever `sequenceVariable` was set, so the trend plot grouped cases differently from the agreement-trend table while still drawing. (2) The quadratic-weight formula `.("... w = 1 - [(i - j) / (k - 1)]\u{00B2} ...")` contained `" ["`, where jmvcore cuts an untranslated string. Its catalogue msgid also held a literal `\u{00B2}`, so it could never match.
- **Detection signal:** `release_gate.py --root ../OncoPath` reported `2 blocking` while the 2026-11-27 jjstatsplot work was being verified. The existing save/reload test passed because it never set a sequence variable.
- **Prevention rule:** The trend order is stored in plot state with the reference values and case labels. `check_requires_data` skips a helper whose first statement returns on a flag the renderer's restore call sets TRUE; on the unfixed tree it then reports exactly `trendPlot`. The formula is `((i - j) / (k - 1))<sup>2</sup>`, with Turkish for both weight formulas. Test: `test-oncopath-library-audit.R` "pathagreement plots redraw without data, and the trend plot keeps the sequence order"; guide §15.

## 2026-11-26 — library audit round 4 (jjstatsplot 1.0.81): reconciling the gate against an audited build caught two gate bugs, one umbrella-grep WRONG-DONE, and three missing checks

### The umbrella dependency guard failed on three draft analyses, one calling a function that no longer existed

- **Failure mode:** the drafts `tumorgrowth` (`OncoPathD`) and `frailtysurvival` (`ClinicoPathD`)
  called `brms`, `nlme` and `coxme` functions bare, relying on `library()` inside a method or on
  an attached session. `decisiongraph` (`meddecideExtraD`) called
  `calculateMarkovTransitionMatrix()`, which WIP commit `552882bf` (2026-01-11) deleted from
  `decisiongraph_utils.R` while the call stayed. The Markov path could only fail with "could not
  find function", and `test-debug.R` failed too.
- **Detection signal:** `_updateModules_test_dependency_guard.R` listed 10 unresolved names.
  Drafts never ship, so no sibling check would ever have caught them.
- **Fix:** `brms::`/`nlme::`/`coxme::` qualification. All three are already in Imports, and
  `nlme::fixef` is the same generic brms dispatches on. The helper is restored in
  `R/decisiongraph-utils.R` as `@noRd`, in its pre-deletion form: it builds the matrix from user
  `from`/`to`/`prob` data and refuses without it. `.createValidTransitionMatrix()` was not used,
  because it fabricates 0.7/0.3 transitions (guide section 20).
- **Prevention rule:** when you delete a top-level helper, grep for its callers in the same
  commit. The guard caught this one, but only once someone ran it.

### A new analysis re-imported packages a module had pruned, and the audit tests did not know it had shipped

- **Failure mode:** `pathagreement` moved into OncoPath carrying `@importFrom` tags for `stringr`,
  `glue`, `htmlTable` and `scales`. Only `stringr` was called, twice, to capitalise one word. On 2026-11-23 `prune_conflicts()` correctly refused the `stringr` prune,
  and the entry was deleted to match, so the 2026-09-22 removal silently reversed. Separately, the
  OncoPath audit test file still listed four shipped analyses, so the route, helper-boundary and
  catalogue tests failed or parked `pathagreement`. `test-pathagreement-wiring.R` called `.run()`
  without `.init()`, so the fixed rows that `.init()` adds were missing.
- **Detection signal:** 5 failures in "stringr is pruned from OncoPath ..." and the
  helper-boundary test, plus a `setRow rowKey '1' not found` error. All of them also failed on a
  clean `HEAD`.
- **Fix:** `.krippScaleLabel()` (base R, same output) replaces `str_to_title()`. The option's translated titles were rejected: Turkish ones already contain parentheses. The four dead tags
  are removed, along with `scales` in `.checkPackageDependencies()` and the `stringr`/`scales`
  `refs:`. `stringr` is back in `prune_imports`, with a comment saying why. The sibling
  `DESCRIPTION` is trimmed, and so is the umbrella's `htmlTable`, which nothing calls.
  The route, helper-boundary and catalogue tests now include `pathagreement` in `audit_analyses`. The
  catalogue owner map keeps `jamovi/js/*.events.js` paths. The wiring test calls `init()` first.
- **Prevention rule:** when `prune_conflicts()` refuses a prune, check that the use it found
  deserves the dependency before deleting the entry: one call to a convenience function rarely
  does. Bringing an analysis into a module's audit test file is a promotion, so it has to pass
  that module's convention tests first. `pathagreement` joined `audit_analyses` the same day,
  after four changes. Its messages go through the shared `notice_append()`/`notice_panel_html()`
  (`R/utils-notices.R` now accepts an empty title and shows the severity alone). Its List choices
  use sentence case and "Color-blind safe (...)". It carries the 2026-09-22 notice breadcrumb.
  The test's requiresData walk got the same restore-guard rule as `release_gate.py`; a mutation
  check (the `.trendOrder()` guard deleted) still flags `trendPlot`, and only `trendPlot`.

### Reconciling `release_gate.py` against `jjstatsplot` 1.0.81 (`081a5de`) exposed two parser blind spots in the gate itself

- **Failure mode:** Running `release_gate.py --root` on the audited commit `081a5de` disagreed with the reviewer on two checks: `check_requires_data` reported 7 surplus images instead of 4 (falsely flagging `jjpiestats` `donutPlot`/`plot2`/`plot4`, which all read `self$data`), and `check_init_row_structure` reported 0 instead of 1 (`linechart::correlation`). `_METHOD` did not allow comma-first R6 method headers (`, .plot2 = function(` — also hiding `multisurvival::.executeAnalysis`), and `check_init_row_structure` treated `self$results$correlation$setVisible(FALSE)` in `.init()` as row scaffolding while ignoring sequential counter-variable `addRow(rowKey = row_num)` calls.
- **Detection signal:** Comparing every finding in `jamovi-library-audit/2026-09-16 jjstatsplot.md` against `release_gate.py` on an exported `081a5de` tree.
- **Prevention rule:** Reconcile detectors against the audited commit, not only HEAD. `_METHOD` now allows optional leading commas; `check_init_row_structure` counts `.init()` only when it calls `$addRow`/`$setRows` and catches ≥ 3 sequential counter-variable `addRow()` calls with literal row labels (`4/4` surplus `requiresData` and `1/1` `linechart::correlation` on `081a5de`). Tested in `tools/test_release_gate.py`.

### A round-2 "DONE" for a dead `Remotes:` entry was verified against the umbrella `DESCRIPTION`

- **Failure mode:** `2026-08-18 jjstatsplot` [LOW] flagged `Remotes: gastonstat/arcdiagram@...` after `arcdiagram` was vendored. The 2026-08-20 response marked it DONE ("grep for gastonstat/arcdiagram in DESCRIPTION -> no match") after grepping the umbrella `DESCRIPTION` (removed 2026-07-05, `f78966d93`), never checking `../jjstatsplot/DESCRIPTION` — so it recurred on `2026-09-16` and is still in `jjstatsplot/DESCRIPTION:79`.
- **Detection signal:** `2026-09-16 jjstatsplot` [INFO] plus `git log -S arcdiagram` on both repos.
- **Prevention rule:** Verify every sibling-owned metadata finding against `--root ../<Module>`. Enforced by `check_dead_remotes` (WARN: `1/1` in `jjstatsplot`, `0` in the other four siblings, `3` in umbrella); review guide §10, §18 round 4 jjstatsplot, and `library-audit` pitfall 47.

### Missing detectors for dotted `.a.yaml` option names, empty citation metadata, and bare `setState(plot)` / `setState(as.data.frame(data))`

- **Failure mode:** `jjhistostats` carried three dotted option names (`test.value`, `conf.level`, `bf.message`) that broke JS `ui.<name>` and `.u.yaml` `enable:` bindings (`jamovi_a_yaml_guide.md` said only "valid R variable name"); `00refs.yaml` shipped `ggdist` with `author: ""` / `year: ""` while `check_refs` checked `url` only; `check_state_payload` read 0 against `jjridges` `setState(plot)` (finished `ggplot` object), `advancedraincloud` `setState(analysis_data)` / `setState(state_df)`, and `linechart` `setState(data)` / `setState(as.data.frame(data))`. Separately, a post-audit pass dropped `check_i18n_padding` from 3 to 0 by moving `" "` and `"; "` outside `.()` (`paste0(method_name, "; ", .("split panels ..."))`) instead of rewriting whole sentences.
- **Detection signal:** `2026-09-16 jjstatsplot` [LOW] ×4 findings and inspecting current `jjstatsplot` HEAD.
- **Prevention rule:** `check_refs` now FAILs on missing/empty `author`/`year`/`title` (`1/1` on `081a5de`, `0` in all six current trees); `check_dotted_options` WARN (`3/3` in `jjstatsplot`, `0` elsewhere); `check_state_payload` WARN branch catches `setState(plot)`, `analysis_data`, `state_df`, `data` and `as.data.frame(...)` (`3` of `5` in `jjstatsplot`, `0` in OP/MD/JS); minimum-version `Imports:` pinning and the no-separator-outside-`.()` rule added to review guide §9, §10, §12, §17, §18 and topic guides.

## 2026-11-23 — jsurvival third pass and re-audit: a second read found what three fix passes had not

### A fix without a failing test changed the branch that is not used

- **Failure mode:** multisurvival's "significant" count was to be judged at the table's three decimals.
  The fix rounded `p` in `sig_indices`, but with a term map (always supplied by the analysis) the count
  comes from another expression, which still read the raw `p`. The item was recorded as done "(no test:
  needs p in [0.0495, 0.05))".
- **Detection signal:** a fresh reader of the fixed code quoted both lines side by side.
- **Prevention rule:** "no test possible" usually means the wrong level was chosen. The helper is a
  file-level function and takes a data frame; a direct call with `p = 0.0496` is a three-line test, and it
  failed. A fix that has not been seen failing is recorded as unverified, never as done.

### A source change was checked with the new test only

- **Failure mode:** reading spline knots from the model's `predvars` used `eval()` on the stored element.
  An existing audit test forbids `eval` in the backends. Only the new test file was run after the change, so
  the failure appeared two tasks later, at the full-suite run.
- **Detection signal:** `test-jsurvival-library-audit.R` "audited backends contain no direct
  code-execution calls".
- **Prevention rule:** after each source change run the module's standing audit test file as well as the
  new test. (`makepredictcall()` stores knots as numbers, so no `eval()` was needed.)

### A new cache quietly turned a reproducibility test into a test of the cache

- **Failure mode:** LASSO Cox now keeps its last cross-validated fit. `test-lassocox-integration.R` runs the
  same analysis twice and compares the tables to show that the seed reproduces the fit. With the cache, the
  second run reused the first fit, so the test could no longer fail for the reason it exists.
- **Detection signal:** an agent repairing unrelated blocks in that file counted cache hits and reported it.
  The test stayed green throughout.
- **Prevention rule:** when adding a cache, grep the tests for runs repeated with the same inputs and decide
  for each whether it must bypass the cache. A green test is not evidence that it still tests anything.

### "All values look like X" was switched off by one value that was not X

- **Failure mode:** the date converter treats six-digit text as a packed date when *all* non-blank values
  are six or eight digits. One `N/A` in the column made that false; the next branch had already converted
  the text to numbers (dropping the leading zero), saw 10315, and read it as an Excel serial: `010315`
  became 1928-03-28, status "OK".
- **Detection signal:** a reader traced the two guards against each other; confirmed by running ten values.
- **Prevention rule:** compute an "all values" guard over the values the guarded branch will act on (here,
  those that read as numbers), not over the whole column. A stray word must not change how the other
  values are read.

### `as.Date()` on user text matches by prefix

- **Failure mode:** the outcome organizer's interval check called `as.Date(x)` on text columns.
  `as.Date("25/03/2020")` is `0025-03-20`: the `%Y/%m/%d` format matches the first characters. Day-first
  dates were compared as if the day were the year, so correct intervals were reported as running backwards.
- **Detection signal:** reader inference, then one line of R.
- **Prevention rule:** never pass user text to `as.Date()` or a lubridate parser without a shape check
  first. Same family as the lubridate lesson below; the grep for the next audit is `as.Date(` on anything
  that can be character.

### A count taken on a subset was reported as the count

- **Failure mode:** "56 older failing blocks" came from the 33 test files that had failed in an earlier run.
  Over all 149 survival-related files there were 58, and one of the extra ones was a test bug (bare
  `format()`, masked by jmvcore under a source load).
- **Detection signal:** rerunning the full file set before starting the repair.
- **Prevention rule:** state the denominator with the count ("58 blocks in 149 files"), and recount on the
  full set before planning work from it.

### What a second, unanchored read is worth

- **Failure mode:** after an audit, a plan and three fix passes with a green suite and a clean gate, nine
  fresh readers who had seen neither the report nor the fixes raised 1 HIGH and 17 MEDIUM findings. Eleven
  were run and all eleven reproduced; several were in code the fix passes had touched.
- **Detection signal:** the re-audit itself.
- **Prevention rule:** the fixer's tests cover what the fixer thought of. Before calling a module release
  ready, have it read once by someone who has not seen the fix list, and run every claim rather than
  argue with it.

## 2026-11-23 — jsurvival module audit and fixes: a clean gate, a green suite, and three wrong outputs

### The same parser guard existed in two analyses and was missing from four

- **Failure mode:** `survival`, `survivalcont`, `singlearm` and `multisurvival` read text dates with bare
  lubridate parsers. lubridate reads text of the wrong shape at 100%: `ymd_hms("15/01/2020 14:30")` is
  2015-01-20, `mdy("12/2018")` is 2018-12-20. Follow-up times were wrong with no notice. `.parseDateText()`
  in `R/utils-dateshape.R` already refused those readings, and its header documented them, but only
  `datetimeconverter` and `timeinterval` called it.
- **Detection signal:** a per-analysis read by four separate readers, each noticing the absent call; confirmed
  by running the three inputs. The release gate read 0 blocking and the suite was green throughout.
- **Prevention rule:** when a guard is added for a class of input, grep every other caller of the function it
  wraps (`lubridate::ymd`, `survdiff`, `summary(survfit)`) and convert them in the same change. A guard that
  lives in a helper file is a rule only for the analyses that call it.

### A count taken from the data frame instead of its column

- **Failure mode:** `table(factor(mydata, levels = 0:3))` in `outcomeorganizer`: `mydata` is the data frame, so
  every count was 0 and the multi-state panel printed n = 0 four times. No test asserted the panel's numbers;
  the tests checked the exported column.
- **Detection signal:** a reader traced the argument; running the expression returned four zeros.
- **Prevention rule:** a displayed count gets a test that asserts the count, on data where the right answer is
  not 0. A test of the exported column says nothing about the text beside it.

### A reader's "likely" finding needs the yaml before it is believed

- **Failure mode (avoided):** one reader reported, as the most serious finding in `multisurvival`, that a stale
  Cox narrative stays beside Fine-Gray results. It inferred that jamovi keeps an Html item's old text. Every
  option change it named is in that item's `clearWith`, so the item is cleared.
- **Detection signal:** parsing the `.r.yaml` and listing the item's `clearWith` before writing the finding up.
- **Prevention rule:** a stale-result claim is checked against the parsed `clearWith` of the item, and a claim
  about package behaviour is run. Four reader claims were dropped or narrowed this way; five were confirmed by
  running them.

### An older test pinned the behaviour a fix changes

- **Failure mode:** `.populateSurvivalTable()` now breaks a `<` that would open a tag in a cell. A test from
  2026-11-08 asserted the cell kept `<img src=x>` verbatim, and failed. The plan said to grep the tests for the
  old behaviour before each change; for this change the grep was skipped.
- **Detection signal:** the full-suite run after the slice (1 failing of 1,468).
- **Prevention rule:** before changing a shared helper, `grep -rn '<helper name>' tests/` and read every hit.

### A test run against "the new code" was partly a run against an installed package

- **Failure mode:** to find umbrella tests that pin changed behaviour, 194 umbrella test files were run with
  the jsurvival tree loaded. Several of them call `ClinicoPath::...` or the exported wrappers, so they ran the
  installed ClinicoPath 1.0.81.1 and reported the old messages for both the old and the new tree. Equal
  failure counts then looked like "nothing changed".
- **Detection signal:** a failure message quoting text the new code no longer contains
  ("Outcome variable must have exactly 2 observed values").
- **Prevention rule:** umbrella tests are judged with the umbrella source loaded (`pkgload::load_all()` of the
  umbrella, `TESTTHAT_PKG=ClinicoPath`), on the committed tree and on the new one, and compared by failing
  block name, not by count. A count hides one block fixed and another broken.

### A new test used bare `format()` and failed only under the umbrella

- **Failure mode:** `format(parsed[1], "%Y")` in a test passed with the jsurvival tree loaded and failed with
  the umbrella loaded, where jmvcore's `format()` masks base's.
- **Detection signal:** the recheck of the new test file under the umbrella source.
- **Prevention rule:** `base::format` in tests as in the package, and every new shared test file is run under
  both trees before it is called done.

### A test that reads the source cannot be baselined against an older tree

- **Failure mode:** to classify umbrella test failures, the failing files were rerun with the committed tree
  loaded. A test that reads `R/oddsratio.b.R` from disk reads the NEW file in both runs, so a failure this
  work caused (two "Possible separation detected" lines where the test expected one) showed as "fails in both".
- **Detection signal:** the old-tree message quoted a count only the new source could produce.
- **Prevention rule:** a block that fails in both runs is read before it is called an older failure when the
  test opens a source file (`readLines(`, `deparse(`, a path helper). Only behaviour tests are baselined by
  loading another tree.

### A `visible:` expression written like an `enable:` binding

- **Failure mode:** `visible: (include_quality_metrics && dx_date && fu_date)` in an `.r.yaml`. jmvcore
  evaluates `visible:` in R, where a Variable option is a string, so the analysis died with
  "invalid 'y' type in 'x && y'". `(a && b)` on Variables is valid only in `.u.yaml` `enable:`.
- **Detection signal:** the first run of any test of that analysis.
- **Prevention rule:** in `.r.yaml`, a Variable inside `visible:` is always `length(x) > 0`.

### New wrapped strings broke the module's own no-splice rule

- **Failure mode:** `paste(.("Error:"), e$message)` was written while wrapping literals; the module's audit
  test forbids `paste(.(` and `paste0(.(` in `survival` and `singlearm`.
- **Detection signal:** the full-suite run (1 failing).
- **Prevention rule:** a value beside a translated label is one template, `.pasteT(.("Error: {message}"), ...)`.
  After any wrapping pass run `grep -nE 'paste0?\(\.\(' R/<file>` before the suite.

### The before/after output run caught a flaw in a new sentence

- **Failure mode:** the new calibration note listed the model's variables and printed "sex + age + age" when one
  variable served both splines and age adjustment. The model itself uses it once.
- **Detection signal:** the 36-configuration text comparison against the committed tree, read item by item.
- **Prevention rule:** a sentence that lists what a model contains is built from the model's own term vector,
  or deduplicated the same way the model is. Read every changed item in the comparison, not only the count.

## 2026-11-23 — jsurvival: every value-built sentence made translatable, and what the before/after run caught

### Sentences pasted around values never reached the catalogue

- **Failure mode:** 434 English literals in 79 functions sat outside `.()`: `paste0("The median was ", med, " months.")`, `glue()` summaries, label vectors. Wrapping each literal would have produced fragments, and `.fmt()` prints an ellipsis for a `NULL` value, so a mechanical rewrite to `.fmt()` would have changed output.
- **Detection signal:** `check_untranslated_prose` (52 functions) and a pseudo-translation run (198 English runs outside the marks).
- **Prevention rule:** one template per sentence with `.pasteT(.("... {x} ..."), x = x)` (`R/utils.R`), which pastes with `paste0()` itself; written by `tools/i18n_wrap_templates.py`. Intentional English carries `# i18n-exempt: <why>`. jsurvival reads 0 now and its Turkish catalogue has no empty entry. i18n guide section 5.

### Four things only the before/after comparison found

- **Failure mode:** (1) jmvcore's translator cuts an untranslated string at " [" when "]" follows, so three new templates lost their confidence intervals in English; (2) the first tool version merged two sentences that were already translated into one worse template, because it read a `style=` attribute as words; (3) a `sub("^String-to-datetime conversions use", ...)` rewrote the English prefix of a note that is now translated, which would have matched nothing in Turkish; (4) my harness used `bootstrap_validation` for an option named `bootstrapValidation`, jamovi ignored it silently, and a whole branch "passed" unexercised.
- **Detection signal:** comparing every Html, Preformatted, table title and note over 36 configurations between the old and new sources; reading the tool's diff for one helper; a follow-up differential run in which two options showed no effect.
- **Prevention rule:** prove a text rewrite on old-vs-new output before translating; brackets travel as a `{lb}` value; never `sub()` or `==` on translated text; check harness option names against the options class. Library-audit pitfalls 44-46.

### Eight translations with invented endings

- **Failure mode:** a listing of msgids cut at 400 characters; the Turkish for eight long strings was completed from a guess.
- **Detection signal:** noticed while writing the last line of the batch, before anything was applied.
- **Prevention rule:** translate only from the whole msgid; check every batch mechanically (tags, numbers, placeholders, sprintf conversions evaluated in R, coverage).

---

## 2026-11-22 — check-module jsurvival: part of the module's test suite was testing an installed copy of the umbrella package

### Three "pre-existing" failures that were never jsurvival's

- **Failure mode:** twelve test files shared by the umbrella and jsurvival resolve their namespace with `for (.p in c("ClinicoPath", "jsurvival")) if (.p %in% loadedNamespaces() || requireNamespace(.p, quietly = TRUE))`. On a machine where ClinicoPath is installed (here 1.0.81.1, built 2026-11-18), the first such file loads that installed package inside a jsurvival run, and every later file that prefers a loaded namespace picks it too: 8 of 27 files tested the installed umbrella build, not the jsurvival tree. The three failures carried as "pre-existing" through the whole round-9 pass (`bootstrapIDI`, `computeNRI` in `test-remaining-defects.R`) belonged to that stale build; jsurvival does not ship those helpers. It also explains why a wrong singlearm change passed the sibling's `test-singlearm-cif-plot-item.R` and failed only in the umbrella.
- **Detection signal:** `/check-module jsurvival` asked where the functions behind the three failures live: not in jsurvival's `R/`. A probe of each test preamble showed which namespace it resolved to. Rerun with `requireNamespace("ClinicoPath")` refused: 27 files, 1304 passing, 0 failing, 2 skips.
- **Prevention rule:** a failure labelled pre-existing gets its owner traced once before it is carried. A sibling suite run is evidence about the sibling only if `"ClinicoPath" %in% loadedNamespaces()` is FALSE at the end; run it with the installed umbrella refused (recipe in the library-audit skill, `references/submodule-verify.md`). The preamble itself should take the loaded namespace first and never load the other package; that edit to the twelve test files is not made yet.

---

## 2026-11-22 — library audit round 9, implement pass (jsurvival): a reconciled detector was still blind to the analysis next door

### Five more plots saved the patient rows, under a name the check did not know

- **Failure mode:** `check_state_payload` matches heavy objects by name. After it was reconciled with the reviewer's list (12 sites in `singlearm` and `survival`), `survivalcont` still passed the same patient frame to five images as `cutoffdata`. The frame in state was also described as "three columns" and had five. A `# state-payload:` waiver was honoured only above a line that starts with `image` or `self$`.
- **Detection signal:** reading the sibling analysis for the same loop of `setState()` calls while fixing the named ones; the gate read 12 before and 17 after the name was added. The column count came from measuring the state for the size line.
- **Prevention rule:** after reconciling a detector with a reviewer's list, search the module for the mechanism under other names, and put a measured assertion in the class test (column count, redraw with the dataset removed). Guide §17 round 9; `tools/release_gate.py` (`cutoffdata`, `if (...) x else NULL` payloads, the waiver on any line), `check_reject_positional` promoted to FAIL at 0 shipped in all five modules.

### 673 strings translated in one batch

- **Failure mode (avoided):** a hand-keyed catalogue edit can drop an inline tag, change a number or lose a trailing colon, and none of it shows in English.
- **Detection signal:** none needed; the batch was checked mechanically (tags, numbers, punctuation, whitespace, placeholders, coverage) and by a Turkish run that logs every lookup returned unchanged.
- **Prevention rule:** the five steps in `vignettes/jamovi_i18n_guide.md` section 5; library-audit pitfall 41.

---

## 2026-11-22 — library audit round 9, finding 4 (jsurvival): which plot is shown was read from the yaml, and the code decides it

### The cumulative-incidence curve lost its data for a pre-recoded competing-risk outcome

- **Failure mode:** while moving `singlearm`'s patient rows to "the one curve that is drawn", the choice between `plot` and `plot_cif` was written from the `visible:` expressions in `singlearm.r.yaml` (`multievent && analysistype:compete`). `.run()` overrides both with `setVisible()` from `private$.isCompetingRisk()`, because an outcomeorganizer hand-off carries competing events with `multievent` off. For those users the visible curve would have had no state. Separately, four assertions in `test-survival-validation.R` used the plot state as a window onto the cleaned data, so trimming the state to the drawn columns broke them.
- **Detection signal:** two existing umbrella tests (`test-singlearm-cif-plot-item.R`, `test-survival-cure-gap-extensions.R`) failed after the change; the new class test and the whole jsurvival suite had passed. The targeted umbrella run was what caught it.
- **Prevention rule:** before gating a state on visibility, grep the backend for `setVisible(` on that item; a `visible:` expression sees options only and the code may override it. After changing what an image state holds, run the umbrella tests that read `$state` for that analysis, not only the module's audit test. Tests read cleaned data from `.cleandata()`, never from a plot state. The class test now covers the pre-recoded case.

---

## 2026-11-22 — library audit round 9 (jsurvival 1.1.5): a gate line that read 0 because of what the methods were called

### The most-copied block in the module was an HTML table, and two test results were printed console text

- **Failure mode:** jsurvival shipped five methods that drew computed values as HTML or printed text:
  the outcome recode summary (`.describeEventIndicator()`, shown on every run of five analyses), a
  data-quality grid, the nomogram scoring guide, and `capture.output(print(cox.zph))` in `survival`
  and in multisurvival's adjusted model. `check_html_tables` read 0 for the module. Measured on the
  nine backends, the check counted 11 methods at `7e95b90f2^` and 0 at `7e95b90f2` (2026-11-07), the
  commit in which nine methods named `...Guide` first appear; the check exempts help-like names. Two
  of the nine still held grids of computed values. The recode helper lives in `R/utils-eventindicator.R`,
  outside the `R/*.b.R` glob the check read, and a printed object had no rule.
- **Detection signal:** the library reviewer (`2026-11-20 jsurvival` [HIGH]). The local gate missed it
  through the name exemption, the glob and the missing rule; nobody asked why a count of 12 had become 0.
- **Prevention rule:** a method is help or data by what its cells carry, not by its name; a detector
  reads every file that ships; a class count that falls to 0 between rounds is traced to its commit
  before it is believed. Enforced by `check_html_tables` (help-named methods judged by value-carrying
  cells, file-level helpers scanned, printed objects flagged; fixtures in `tools/test_release_gate.py`)
  and the class test in `tests/testthat/test-jsurvival-library-audit.R`; guide §26 round 9.

### Three more classes the gate could not see

- **Failure mode:** (1) English sentences in plain literals beside a full Turkish catalogue (recode
  summary, explanation panels): earlier rules covered only the shape of `.()` strings. (2) Patient rows
  in image state through `plotData <- list(cleanData = ...)` then `setState(plotData)`, in up to seven
  `singlearm` images and five `survival` images whose renderers also ran `.getData()` for one label:
  `check_state_payload`, a FAIL check at 0 shipped, read only the text inside `setState(...)`. (3) A
  comment giving "Notice protobuf issues" as the reason for HTML banners: `check_notice_myths` matched
  the word *serialisation* only. (4) `jmvcore::reject("Unknown survival type: ", survival_type)`: the
  second positional argument is `code`.
- **Detection signal:** the library reviewer (`2026-11-20 jsurvival`, three [LOW] and one [INFO]).
- **Prevention rule:** `check_untranslated_prose`, `check_state_payload` (variable payloads) with
  `check_render_state_and_data`, `check_notice_myths` (both wordings), `check_reject_positional`; all
  WARN, each reconciled with the reviewer's list on the audited build (67 functions, 12 payloads and 8
  renderers, 1 comment, 1 call). Guide §9, §13, §16, §17 round 9. Fixes for (1), (2) and (4) are still
  open; the banners in (3) are deferred by the maintainer.

---

## 2026-11-07 — OncoPath 1.1.3 pre-submission review: rows are not values, and an artefact fix applied to one design only

### Three HIGH defects survived five audit rounds; each needed an ordinary coding the bundled examples lack

- **Failure mode:** (1) swimmerplot counted patients with more than one response ROW as having a derived,
  unconfirmed best response, so a patient-level BOR repeated on every row produced a false "not a RECIST
  BOR" warning and manuscript sentence; excluded rows also needed row-index filtering so milestones,
  events, and sort variables could not read excluded episodes. (2) waterfall's "no negative changes" scale
  guard was gated on `is.null(timeVar)`, so percent-of-baseline values (100 = no change) in long data with
  no time-0 row made every patient PD in silence; per-visit `responseCategoryVar` overrides also needed to
  cap `first_pd` in `.processData()` and feed `TTR`/`DoR`, and reading `responseCategoryVar` or `groupVar`
  from `processed_df` after writing `processed_df$response` silently overwrote columns named `"response"`.
  (3) ihcheterogeneity applied the Krouwer three-slope rule to region-vs-reference rows but bypassed it
  for region pairs (`isTRUE(r$pair) ||`), so unequal precision between two regions read as proportional
  bias in 35-70% of unbiased studies; Allred scores (`0, 2-8`) also needed the ordinal guard across all
  tables (`reproducibilitytable`, `samplingbiastable`, `spatialanalysistable`, `compartmentComparison`).
  (4) diagnosticmeta rounded near-100% pooled accuracy (`99.979%`) to `"100.0%"` with `"missing only 0"`
  and `"LR- = 0.00"`, and IEEE-754 boundary values (`89.999999999999986` for `90.0%`) fell into `"good"`
  instead of `"excellent"`.
- **Detection signal:** one reviewer per analysis told to probe option x coding combinations against
  independent oracles (repeated BOR per row; percent-of-baseline coding; no reference with unequal SDs;
  near-100% and 90.0% boundary accuracy), every MEDIUM+ with an executed repro; fixes verified red on the
  old sibling, green on the fixed copy.
- **Prevention rule:** a per-patient count of "several values" must count distinct normalised values,
  not rows. A guard that protects against a data-scale mix-up must not be switched off by an unrelated
  option. When an artefact correction is added for one design, grep for every other branch that computes
  the same statistic (`pair`, `no reference`, `by group`) and apply it there in the same change. Never
  read user-selected columns from a data frame after overwriting an internal column name like `response`.

## 2026-11-07 — jsurvival 1.1.3 maintainer decisions: an unusable example documented instead of fixed

### Three shipped LASSO Cox datasets could not be fitted, and the docs said so instead of fixing them

- **Failure mode:** `create_lassocox_test_data.R` drew survival times with `rate = exp(risk * k)` and no
  baseline hazard, a rate near 1 per month. Almost everyone died before censoring (2 or 3 censored rows),
  some times rounded to 0, and the effects were damped by 0.35-0.4 until nothing was selectable. The
  dataset help pages were later rewritten to call them "edge-case (stress) fixtures" that cannot be
  fitted, which made a generator bug look intentional. `lassocox_small_cohort`, titled "High
  Censoring", had 72 events in 75 rows.
- **Detection signal:** running the analysis on its own example data during the release review, and
  printing events, censored count and median follow-up for every example dataset.
- **Prevention rule:** an example dataset is part of the release: run its analysis on it and check the
  result is a sensible demonstration (some censoring, some selection) before shipping. Simulate times as
  `rexp(n, rate = baseline * exp(lp))`, and when an example turns out unusable, fix the generator rather
  than documenting the defect.

## 2026-10-30 — jsurvival 1.1.3 independent review: defects live where code is copied, and a test harness can pass by not running

### Copied blocks diverged; shared helpers did not

- **Failure mode:** four hand-copied `.definemytime()`, landmark and saved-column blocks drifted apart.
  The same cohort gave different patients at a landmark, a numeric day count read as seconds in two
  analyses with no message, and a sentinel date refused by one analysis and analyzed by three. Fixes
  from earlier passes had landed in `singlearm` or `survivalcont` only.
- **Detection signal:** one seeded cohort pushed through all nine analyses and compared cell by cell
  (`development-scripts/audit_jsurvival_crossanalysis_2026-10-30.R`). Each analysis passed on its own.
  Nothing failed where a helper was already shared.
- **Prevention rule:** a fix found in one analysis of a family is a question about all of them. Move
  the logic into `R/utils-*.R` (`.applyLandmark`, `.classifyNumericDates`, `.checkDatePlausibility`,
  `.dropEmptyLevels`) and audit with a cross-analysis fixture, not per analysis.

### Every estimator matched its oracle and the output was still wrong

- **Failure mode:** an emptied reference level gave a reversed hazard ratio printed against a group with
  no patients, and "adjusted" curves used `method = "average"`, which keeps each group's covariate mix.
  Oracle tests passed, because the estimator was right for the comparison it actually made.
- **Detection signal:** comparing the printed label and sentence with an independent `coxph` on the
  comparison the label claims, and reading the plotted frame instead of the plot's title.
- **Prevention rule:** an oracle checks the label as well as the number: fit what the row says it is.

### A scratch test harness produced quiet false passes

- **Failure mode:** the first scratch test runner copied `helper-*.R` without renaming `ClinicoPath` and
  could not load umbrella-only datasets, so whole blocks errored or skipped. Fixers saw few failures on
  files that had hardly run. Symlink races also left stray `R/R` and `jamovi/jamovi` links in the umbrella.
- **Detection signal:** 186 errored blocks in the `survival` files once the totals were read per file
  rather than summed, and two unexpected entries in `git status`.
- **Prevention rule:** a run counts only with a per-file total of blocks, expectations, failures,
  errors and skips, and a file with no total line was killed, not passed. Never symlink into a
  directory that may already hold the link target.

## 2026-10-30 — library audit 2026-09-15 jsurvival, closing a PARTIAL: a detector blind to the value side, and a deferral nobody could see

### The nomogram saved every patient's model data into the `.omv`

- **Failure mode:** `oddsratio` `plot_nomogram` stored `list(data = mydata, dependent, explanatory,
  labels)` so its renderer could refit `rms::lrm` after a reload: 246 rows, about 11.7 KB at n = 250,
  growing with n. The September response marked the finding PARTIAL and deferred this site on the
  belief that the fix needed about 160 lines of `.run()` moved into a helper. It did not: the plot
  draws the `rms::nomogram` object, which is axis scales only (about 4 KB, no rows, no function or
  environment), so storing that object is the drawing data.
- **Detection signal:** the library reviewer (`2026-09-15 jsurvival` [LOW]). `check_state_payload`
  read the site as clean because it matched heavy names (`mydata`, `fit`, `model` …) only as keys;
  `data = mydata` hid the dataset behind an innocent key. The deferral had no breadcrumb in the
  code, so the reviewer could not have known it was a known, deliberate gap.
- **Prevention rule:** a heavy object is flagged on either side of `=`; a library object may be
  state only after measuring it at two sample sizes, searching it for functions and environments,
  and plotting it after a serialise round trip. A PARTIAL's deferred half gets a DEFERRED breadcrumb
  at the site. Enforced by `tools/release_gate.py` `check_state_payload` (`_HEAVY_VALUE`, self-test in
  `tools/test_release_gate.py`) and `test-jsurvival-library-audit.R` "jsurvival image states hold
  drawing data, not patient rows"; guide §17, plots guide "Recommended State Structure".

## 2026-10-26 — library audit round 8, implement pass (meddecide): three traps in our own remediation

### Every Turkish fix of the round lived only in the sibling, which the next regeneration overwrites

- **Failure mode:** `_updateModules_config.yaml` lists `i18n_files` for meddecide,
  ClinicoPathDescriptives and OncoPath. Regeneration copies the **umbrella's** `jamovi/i18n/tr.po`
  into the module and trims it. Throughout the round the translations were written into the
  sibling's `tr.po`: about 250 relabels, the kappa symbols, and the new strings of three follow-up
  fixes. The umbrella catalog therefore lacked 220 of them, and the next `_updateModules.R` run
  would have shipped those strings in English.
- **Detection signal:** `test-decisioncombine-independent-review.R` "IR-R2-8b", which checks every
  `.()` string of decisioncombine against the **umbrella** catalog. It failed on one reworded
  sentence, and that led to the other 219.
- **Prevention rule:** for a module with `i18n_files`, translate in the umbrella catalog first,
  then in the sibling, or copy back. `tools/i18n_carry_translations.py` on both, then compare the two.
  Skill pitfall 12; i18n guide §11.4.

### Test selection by grepping for old strings missed tests that build them at runtime

- **Failure mode:** after finding 17's relabels, the tests run were picked by grepping for the old
  wording. Three files build it instead (`paste0("(", id, ")")`, a regex holding `kappa1`), so they
  were never run and failed later. A kappaSize test, "every option named in a validation message is
  named on screen", rightly flagged that the labels said kappa-sub-0 while about 30 notes still
  said kappa0. A second test, "F4", had decided that kappaSizeFixedN says "kappa" with no symbol.
- **Detection signal:** running the whole kappaSize set during a later follow-up.
- **Prevention rule:** after a label or message change, run every test file of each analysis
  touched, not a grep-picked subset. A relabel must keep the labels and the messages that name the
  same input in step.

### A test helper reached for `$root` and 18 rewired assertions errored at once

- **Failure mode:** finding 12 moved agreement's failure messages from footnotes into notices. The
  test helper that read them looked them up through `table$root$items`. In jmvcore 2.7.38
  `ResultsElement$root` walks past the top results Group and returns the Analysis, so every call
  errored with `'items' does not exist in this results element`.
- **Detection signal:** the full agreement suite, after a 20-minute run. A one-line probe of `$root`
  was started and then killed under load, so the helper went unverified.
- **Prevention rule:** reach the results tree with `$analysis$results`. Look items up through one
  resolver once headings are Groups. `jamovi_b_R_guide.md` → "Looking Results Up by Name"; this
  skill's pitfall 31. No detector: the mistake errors loudly on its first call.

### A 250-label pass silently lost Turkish translations and broke `msgfmt -c`

- **Failure mode:** `i18nUpdate()` gives a reworded msgid an empty `msgstr` (it never writes
  `#, fuzzy`). A one-off carry script read the old strings out of the R source. There a literal holds
  `\u2014` where the `.po` holds "—", so the script missed 4 translated sentences (cut-point →
  cutoff) and classed them as never translated. Two relabels ("Class Variable (Gold Standard)",
  "Test Variables") matched obsolete `#~` entries, which `msgfmt -c` rejects as duplicate
  definitions, in catalog.pot, en.po and tr.po. The i18n guide's §11.4 also said the opposite of the
  measured behaviour (that jmvtools marks fuzzy).
- **Detection signal:** writing the reusable tool and running it against the pre-change commit
  (848f5c4^): 7 CARRY, 2 OBSOLETE, both missed by the one-off pass and by every test.
- **Prevention rule:** after any relabel, `python3 tools/i18n_carry_translations.py <module> --base
  <rev>` reads 0 to carry and 0 obsolete. Write REVIEW lines by hand for the new meaning, then run
  `msgfmt -c`. i18n guide §11.4 rewritten; review guide §12; review-function checklist row; skill
  pitfall 12. The tool has `--selftest`.

### Two gate checks were too wide or too narrow for the fix the author chose

- **Failure mode:** `check_plot_theme_option` flagged every theme `List`. It still flagged
  enhancedROC after its default became `jamovi` (follow global), the section 23 pattern. The Title
  Case check read only `CollapseBox` labels, so 17 variable boxes in sentence case passed. The
  spelling list missed "equalise". Its first widening, `optimis`, also matched "optimism" and would
  have failed jsurvival.
- **Detection signal:** the gate re-run after each finding (16 and 17), and a gate run over all five
  siblings before keeping the new spelling word.
- **Prevention rule:** a theme list defaulting to `jamovi` is not a hit; `default` still is, because
  it means ggplot's theme in several modules. `TargetLayoutBox` labels are in the Title Case check.
  Spelling adds `equalis` and `standardis`, not `optimis`. Each case is in `tools/test_release_gate.py`
  with its clean twin. Review guide §12 and §23.

## 2026-10-24 — library audit round 8 (meddecide 1.1.2): a clean gate on a module the reviewer read in a new way

### 20 findings on a build the gate called "0 blocking"

- **Failure mode:** the round read meddecide's options panels and results as a user meets them for
  the first time. HTML tables of results (HIGH), variable boxes inside collapsed boxes, levels and
  fixed number sets typed as `String`, presets that leave stale values in their controls, results
  hidden or blanked before `reject()`, empty `Preformatted` headings, failed sub-analyses as
  footnotes, a theme option over `ggtheme`. `release_gate.py --root` on the audited build 073714f
  printed "0 blocking, 1 advisory".
- **Detection signal:** the library reviewer (`2026-10-23 meddecide` [HIGH]..[INFO]). No local check
  asked these questions; the HTML-table class had a measured detector *spec* in guide §26 since
  round 5 and no detector, and `jamovi_tables_guide.md` §7 still taught "`Html` is the right home for
  gt/gtsummary/kableExtra tables".
- **Prevention rule:** a detector per class the same day, reconciled with the reviewer's list on the
  audited build: 13 new `release_gate.py` WARN checks (`check_html_tables` … `check_notice_myths`),
  self-tested in `tools/test_release_gate.py`; teaching text corrected; guide §5, §6, §11, §12,
  §13, §17, §23, §25, §26 and §18 Round 8.

### The reviewer's mechanism, checked against jmvcore

- **Failure mode (reviewer side):** "no `clearWith`" was wrong at all eight named tables — the key
  sits after `columns:`. "Nothing an earlier run set with `setContent()` carries into the next one"
  contradicts `Preformatted`/`Html$fromProtoBuf`, which restore content; only visibility is never
  restored. Acting on either as written would add redundant keys, and would delete clears that stop
  a previous run's text standing beside new numbers.
- **Detection signal:** parsing the YAML and printing jmvcore 2.7.38's `fromProtoBuf` methods during
  the learn pass.
- **Prevention rule:** check a "missing key" finding against the parsed tree and a platform mechanism
  against the jmvcore source before accepting it; answer with the measured fact in a breadcrumb
  (library-audit Pitfall 29; landmines in `recurring-classes.md`).

### A retracted reason lives on in copied comments

- **Failure mode:** the 2026-09-22 correction ("`jmvcore::Notice` serializes fine") reached
  `CLAUDE.md` and the comments it named; a templated "avoids the jmvcore::Notice serialization error"
  comment survived in 53 shipped sites (MD 3, CPD 29, JJ 10, JS 9, OP 2), and the reviewer quoted
  one as our position.
- **Detection signal:** the reviewer (`nogoldstandard.b.R:16-19`).
- **Prevention rule:** `check_notice_myths` (WARN); a correction is swept as a class, comments
  included.

## 2026-10-24 — library audit round 7 (OncoPath 1.1.2): warnings that cannot stop a release, and a retraction nobody ran

### Three of five October releases published "Release <v>." as their notes

- **Failure mode:** `release.yaml` runs on push, does not wait for "R validation", and falls back to
  a placeholder when no `NEWS.md` heading matches. OncoPath 1.1.2, meddecide 1.1.2 and jsurvival
  1.1.1 went out as *Latest* with `Release <v>.`; OncoPath's validation run was red on the release
  commit.
- **Detection signal:** the library reviewer (`2026-10-23 OncoPath` [LOW]), for the second round
  running. `check_news` WARNed and the module's own audit test failed; neither can stop a push.
- **Prevention rule:** run `release_gate.py --root <sibling>` before the version bump and treat its
  `NEWS.md` WARN as blocking (review guide §1, §30). `check_news` now also WARNs on a four-component
  newest heading.

### A shipped red suite, and the tests that made it red

- **Failure mode:** testthat's `_problems/` and `testthat-problems.rds` were committed (three failing
  tests). Two of the failing tests were ours from round 5: one required a `library-audit` tag in
  README/DESCRIPTION, one pinned a README heading the rewrite improved. `.claude/settings.local.json`
  was tracked in all five siblings.
- **Detection signal:** the reviewer; no local check looked at tracked scratch or at what tests assert.
- **Prevention rule:** tests assert claims, never bookkeeping or wording (guide §14); `check_artifacts`
  and `check_review_breadcrumbs` WARN.

### "Run-time notices accumulate across runs" was never run

- **Failure mode:** our round-5 response retracted one unmeasured Notice mechanism and asserted another
  in the same paragraph; the breadcrumbs above three `.addNotice()` helpers carried it. A three-cycle
  experiment (fresh analysis, `fromProtoBuf` restore) shows one Notice per cycle, while appended Html
  content grows 1 → 2 → 3: the pattern we kept is the one that accumulates.
- **Detection signal:** the reviewer disputed it; their own counter-example was mislocated too (both
  `jmv` sites insert from `.init()`).
- **Prevention rule:** every "X because Y" in a response, breadcrumb or test has an executed check or
  says *inferred*; `tests/testthat/test-zzz-jmvcore-notice-run-cycle.R`; guide §13.6.

### Polish the reviewer had to point out

- **Failure mode:** 37 all-caps notice titles in `waterfall`; mixed spellings in every module; a nested
  `CollapseBox` in `diagnosticmeta`; a description promising an analysis that has not shipped.
- **Prevention rule:** guide §12 and §27; `check_label_case`, `check_collapsebox_nested`,
  `check_forward_refs` (WARN). Spelling waits for a project-wide choice.

### Cross-module text sweep: five ways a mechanical edit went wrong

- **Mirroring whole files ships umbrella drift.** `mirror_to_submodule.R` copied 23 ClinicoPathDescriptives
  files to carry a spelling fix and brought 600+ lines of unreviewed umbrella work with them
  (`agepyramid.b.R` 246, `venn.b.R` 124). Detection: the `CHANGED since <snapshot>` stat. Rule: for a
  text-only change, restore and apply the same deterministic transform to the sibling's own files.
- **`--regen` flips `\donttest` to `\dontrun`** in every header it touches (the updater's rewrite), so
  10 unrelated headers changed. Rule: revert a flip wherever the snapshot had no `\dontrun`.
- **A word map applied to tests hits data and code.** `"Tumour status"` was a fixture column name and
  `get_scales("colour")` names ggplot's internal aesthetic; both broke. Rule: change only assertion
  strings on display text; review every changed test line that is not an `expect_*`.
- **Re-keying skipped msgids that already existed untranslated** ("Gray", "Statistical tests:"), so
  those strings lost their Turkish. Rule: when the new msgid exists with an empty msgstr, fill it.
- **Unreliable test runs.** `pgrep -f test_dir` matched the waiter's own shell and never returned;
  relaunching into the same output files interleaved two runs; `load_helpers = FALSE` turned 337
  helper-dependent tests into errors. Rule: harness-tracked background jobs, fresh output files, helpers
  on (the `helper-multisurvival.R` locked-environment bug that forced them off is fixed).

## 2026-10-21 — meddecide release review: a regression filed as a fix, and audits that judged by text

- **Failure mode 1 (zero cells, 4 analyses).** The same LR/DOR zero-cell rule lived in four
  backends. A 2026-10-20 commit aligned decisioncompare with the other three on "correct when any
  cell is zero", so all four printed LR+ 3.06 for a test with no true positive (exact 0): the +0.5
  weighs more in the smaller reference group and reversed the direction of the evidence.
  decisioncompare's own comment, deleted by that commit, had explained exactly this.
- **Failure mode 2 (constant substitution).** psychopdaROC NRI/IDI and enhancedROC replaced a marker
  whose fitted slope opposed the declared direction with a constant base rate, silently. NRI showed
  +0.61 where the correct value was -0.56. The module's own clinical-utility code already did it right
  (fit freely, disclose), so one idiom had three treatments.
- **Failure mode 3 (my static audit).** I flagged "phantom datasets" (they were objects inside
  multi-object .rda files) and a stale-notices MEDIUM for decisioncalculator and sequentialtests
  (Preformatted items clear on ""; only Html skips it). Both were judgements from source text.
- **Detection.** Independent reviews with executed oracles (hand Pencina NRI, closed-form LRs), a
  cross-analysis reviewer feeding one 2x2 to every analysis, and an engine harness running the
  installed module in jamovi's own R (`development-scripts/audit_meddecide_engine_2026-10-21/`).
- **Rules:**
  - A statistic computed in several analyses gets one shared helper (`R/utils-diagnostic-ratios.R`);
    a "consistency" change that edits copies is a red flag.
  - A correction may only stand in for an undefined or infinite value, and must point the same way
    the raw value does.
  - Never replace a fitted model with a null one without saying so in the output.
  - Check the result item type before calling a `setContent("")` stale-panel bug: Html skips "",
    Preformatted does not. Check `data(package = )` objects, not file names, for dataset docs.

---

## 2026-10-19 — OncoPath release review: a morning fix that only moved the artefact, and a state with no exit

- **Failure mode 1 (ihcheterogeneity, IH-1).** The module-audit fix moved the proportional-bias
  slope from the reference to the pair mean, and it was validated in one regime only: equal error
  in both measurements. With a precise reference and a noisy core, the pair-mean slope flagged an
  unbiased core in 32% of studies at n = 100 and 64% at n = 300. The release review's proposed
  repair (reference + mean) was in turn rejected by its implementer: it flagged 37-72% when the
  core was the precise one. Only agreement on all three regressors holds (0-2%).
- **Failure mode 2 (swimmerplot, SW-7).** I added a "pending: choose a coding" state for a
  single-valued status column without checking that some option could resolve it. No option read
  0 as censored with 1 as event, so an all-censored 0 column could never be read. In the same edit
  I widened "choosable" to 0/1/2, a set that no single coding reads.
- **Detection.** For failure mode 1, the release reviewer's Monte Carlo varied which measurement
  carries the error. For failure mode 2, the existing suites (`R48/R57`, "values no coding reads",
  `R53`) went red on the first full run. A test fixture that used "NE" as the
  "unrecognised" category went red once NE became valid (WF-2).
- **Rules:**
  - Validate an error-artefact fix in every error regime: reference noisy, region noisy, both
    equal. One regime proves nothing about the others.
  - Every "waiting for the user" state needs an option that resolves it, for every value set that
    reaches it. Enumerate the value sets that reach it and the options that read them.
  - A fixture standing for "invalid input" should be obviously invalid ("x"), not a domain value
    that a later fix may legitimately accept.

---

## 2026-10-19 — OncoPath audit: the fix rounds left findings a different lens could see

- **Failure mode:** four `/fix-function` passes, each with its own adversarial review, still left 4
  MEDIUM findings for the module audit to find.
  - **Regressor choice (ihcheterogeneity):** the slope was taken on the reference, so its error
    produced a slope. The fix rounds had tuned the decision rule built on that slope, never the
    regressor under it.
  - **Word list (swimmerplot):** "completed" and "progressed" were read automatically. My own R45 fix
    closed Yes/No and kept these.
  - **Banner-versus-reject (waterfall, guide §25).**
  - **Note truncation (diagnosticmeta).**
- **Detection:** `/audit-module`, one auditor per analysis, each with a different checklist (security
  sinks, notice severity, statistical design) from the per-finding reviews.
- **My mistake in this pass:** following the audit, I split swimmerplot's error template into a
  separate `.("Error:")` fragment. A recorded decision, with a test, keeps that template whole.
  The test caught it and I reverted. The rule: check a finding against recorded house decisions
  before applying it. An audit reads the code, not the history.
- **Verification:**
  - 62 test files, 996 tests green.
  - 65 Turkish strings added; sweeps 0; gate 0 blocking.
  - Updater dry run clean.
- **Rules:**
  - When a statistic is regressed on a measured variable, ask what that variable's error does to
    the slope.
  - A word list that maps free text to an outcome must contain only words with one reading.

---

## 2026-10-19 — waterfall: rows the computation skipped, and texts that described another computation

- **Failure mode:** two classes of the same defect.
  - **Rows that the computation filtered out without counting them.** A measured scan with a blank time
    failed `!is.na(tv)` in four places and vanished (R80, release-blocking). Two rows at one visit were
    compared with each other in file order (R74). Numeric IDs were grouped through `as.character()`
    (R76).
  - **Descriptions written for an earlier version of the computation.** The Methods text, the notice and the
    glossary described the smallest change over all scans after a first-progression cut-off had been
    added. They ignored supplied categories (R69). They also said that the missing 5 mm rule makes
    progression under-detected, when it over-calls it (R68).
- **Detection:** the release-profile repros. The judge for R80 noticed that no notice title anywhere in
  the analysis mentions a missing time.
- **Repair:**
  - Every filter that drops measured rows now reports its count.
  - Ties at one visit are ordered largest value first.
  - Patients are grouped with exact-value `match()`.
  - The best-response rule is generated from the options by one helper (`.bestResponseRule()`), so the
    text and the computation share one source.
  - The 5 mm rule is an opt-in option (unit stated), so default results do not move.
- **Verification:**
  - 20 new tests, 18 red on the backup backend; the yaml/JS test fails on every backup element.
  - 322 suite tests green after revising 10 old-behaviour assertions.
  - Battery 15/15, including an independent RECIST oracle on 40 simulated patients that agrees with and
    without the 5 mm rule (the rule moves 3 of the 40).
  - NaN sweep 0, which needed one more fix: a Fisher OR printed as "Inf".
  - Turkish smoke clean; gate 0 blocking.
  - A 10-agent review confirmed 14 items. The medium one was my own: round 1 counted overrides to "Unknown" as supplied
    categories, so Main Results dropped "unconfirmed" for rates that were all threshold-derived. A count must count what the
    sentence that uses it talks about. Here that is evaluable patients after every reset.
- **Rules:**
  - Every `filter`/`!is.na()` that drops a measured observation needs a count that reaches the user.
  - Descriptions of an estimator must be generated from the same options that select the
    estimator, not written as static prose next to it.
  - A test that compares sets of colours cannot catch a wrong group-to-colour mapping. Compare
    the mapping.

---

## 2026-10-19 — swimmerplot: guards that were all-or-nothing, and a reading inferred twice

- **Failure mode:** three of the blockers came from checks that judge the whole input by one part of it.
  - The RECIST guard withheld ORR only when *no* label was recognised, so Response/Stable/Progression
    passed and published ORR 0.0% beside "Response Rate 41.7%" (R46).
  - The censoring coder inferred its convention from whatever vector it was given. It was called on
    the per-patient values for the follow-up and on all rows for the arrows, so one 1 could be read
    as censored and as an event in the same run (R48). Yes/No was read with a fixed polarity that was
    never shown (R45).
  - Best response over several rows was a derived quantity presented under RECIST citations (R44).
- **My mistake on the way:** the project rule for an event value is a Level option with
  `allowNone`. I added `censorLevel` and all 168 existing `swimmerplot()` calls in the suites failed
  with `argument "censorLevel" is missing`. A Level is always a required wrapper argument; the
  memory note said so, and I applied the rule without checking it. Replaced with a `List` option
  (`censorCoding`, default `auto`) that refuses the ambiguous codings until chosen.
- **Detection:** the release-profile repros (R44-R67), then the full suites the moment the yaml changed.
- **Repair:**
  - Any non-RECIST value, at row level, withholds the rates.
  - One censoring coding per run, from every analysed row; every coding is disclosed.
  - A stated best-response rule, with a tie order of (start, end, PD first).
  - A full-cohort fallback median; pure checks where a notice-posting helper was used as a guard.
- **Verification:**
  - 26 new tests, 25 red on the backup backend.
  - 16 suites, 279 tests, green after revising the old-behaviour assertions.
  - Battery 21/21: 9 checks from 1.1.0 unchanged, 12 new oracle checks against survfit.
  - NaN sweep 0; Turkish smoke 0; gate 0 blocking.
  - A 10-agent review confirmed 13 items. The medium one: a mismatched coding was labelled "not chosen" although the user
    had chosen one. It also found that a "pending" notice sent 0/1/2 or Alive/Dead/Lost codings to an option that cannot read
    them. Both were fixed, along with blank group/milestone cells, a summary note describing withheld rates, and
    edge-case fixtures whose 0/1 polarity was backwards.
- **Rules:**
  - A guard must fail on the first invalid part, not pass on the first valid one.
  - Infer a data convention once, from the superset, and hand the result to every consumer.
  - Before adding a `type: Level` to an analysis that already has callers, run its suites; prefer a
    defaulted `List` when the wrapper signature must not change.

---

## 2026-10-19 — ihcheterogeneity: a contrast that answered a different question from the verdict

- **Failure mode:** without a reference, each region was compared with the mean of the others,
  while the verdict and the advice spoke about pairs: "regions agree with one another", "calibrate
  region A". The contrast row x_j minus mean(others) equals k/(k-1)(x_j - xbar). It spreads one
  region's offset onto every row (R24, release-blocking) and hides pairwise gaps up to 2(k-1)/k
  times the margin (R31). Two quieter versions of the same class: dividing by the first region's
  mean made the verdict depend on slot order (R34), and dividing a CI by an estimated mean treated
  that mean as known (R33).
- **Detection:** executed repros and Monte Carlo runs from the release-profile run. No default
  battery value changed, because the battery has a reference.
- **Repair:**
  - Pairwise rows relative to the pair mean, with a Fieller interval (the paired ratio TOST).
  - The Bonferroni family counts the planned comparisons, including any too sparse to make.
  - A single region is named only when the whole pattern implicates it.
  - Rows with identical differences get no interval.
- **Verification:**
  - 21 red-first tests fail on the old backend.
  - The ratio oracle is independent (root-finding on the transformed t statistic).
  - Battery 20/20.
  - Error rates are now nominal: the ratio TOST 4.4%/5.1% (was 10%), the CV tests 5.0%/5.0% (was 39%/61%).
  - A 10-agent review found a regression I had introduced: a skipped pair was blamed on "a
    comparison mean near zero". It also found that a region named "reference" collided with the
    comparator sentinel. Both were fixed with a `pair` flag.
- **Rule:** the unit of the test must be the unit of the claim. If the text says regions agree with
  one another, the statistic must compare regions with one another. If the advice names a region,
  the rule must be able to single it out. Never use a data value (a comparator name) as a type tag.

---

## 2026-10-19 — diagnosticmeta: each model was handed a different copy of the data

- **Failure mode:** one analysis fed four different data frames to its models, and nobody wrote down which
  went where. The bivariate and PHM fits got mada's single-study +0.5. The univariate heterogeneity and
  meta-regression models got the uncorrected counts and dropped the zero-cell studies, which are the most
  accurate ones (R02). Deeks' test got the user-corrected counts, so its own sparse-data rule never fired:
  false asymmetry in 55-73% of null meta-analyses (R01, release-blocking). The same pattern hid two
  unconverged fits: a library warning was the only sign, and R warnings never reach the jamovi user (R13,
  R19).
- **Detection:** the release-profile run's executed repros (a 200-replicate null simulation for R01, and
  `maxiter = 1` forced through `assignInNamespace` for R13), not the default-option battery. All 64
  battery cells matched. Every defect needed a non-default option or an ordinary zero cell.
- **Repair:** each call site names its frame in a comment, with the reason. Raw `meta_data` goes to Deeks and
  the funnel plot. `model_data`, with +0.5 on the zero-cell studies, goes to heterogeneity and
  meta-regression. Both iterative fits go through a helper that captures the convergence signal, retries
  once and withholds every number it cannot stand behind. Sixteen red-first tests: 15 fail on the old
  backend, and R23 fails on the old yaml. The R13 repro's own wrapper broke when the module began passing
  `control=` itself; a mock should override an argument, never add one.
- **Rule:** when two sections of one output show the same studies, they must fit the same study set.
  Assert it: the Deeks statistic must not change with the Zero-Cell Correction setting, and every model
  must report k studies. Any fit that can stop early must turn that into a notice and blank cells, never
  into a bare `warning()`.

---

## 2026-10-18 — "Empty" table cells that rendered as NaN: waterfall, swimmerplot, diagnosticmeta

- **Failure mode:** code meant to leave a cell empty wrote `NA_real_` or `NaN` into it; several sites
  carried comments saying "leaves empty cells". jmvcore serializes a double NA as NaN, and jamovi prints
  "NaN". The baseline sweep found 27 such cells in 8 of 19 scenarios; one was the bundled longitudinal
  waterfall example, with only Response duration ticked. A second defect: waterfall's zero-row
  message sat behind an earlier `nrow(self$data) == 0` return and could never run; diagnosticmeta had
  no message at all.
- **Detection:** a runtime sweep of every visible numeric cell during `/check-module OncoPath`
  (`is.double(v) && is.na(v)` on `getCell()$value`). No schema check or release-gate check can see
  this: a NaN cell is a value. A read-only Codex review widened the list of sites.
- **Repair:** the ihcheterogeneity 1.1.0 `.tableValues()` boundary helper in all three classes. A
  script routed every one of the 74 `setRow`/`addRow` value lists through it, and the result was checked
  byte for byte against the original with the wrappers removed. The zero-row checks moved after the
  variable check and now add a WARNING built from two existing, translated msgids. The analysis stays
  idle, which is the policy `test-waterfall-basic.R` encodes. The nine red-first test blocks fail 37
  expectations on the old code. The sweep went from 27 cells to 0. A NULL cell shows as jamovi's
  missing-value mark ".", not as a blank (jamovi 28.13 client: `d.o===0 ? "." : "NaN"`).
- **Rule:** never write a literal NA into a numeric cell to mean "empty". Route table writes through
  `.tableValues()` (NULL is jamovi's missing cell), and sweep the cells at run time after any change to
  a table writer.

---

## 2026-10-18 — "wait for selection": venn, agepyramid, oddsratio predictor level

- **Failure mode:** three analyses guessed a defining level. venn had no `allowNone` on its true levels, so
  Absent/Present became the set "Absent", and an empty level gave a validation error. agepyramid read the
  sides from the level names, else from their order, and filled in a missing side. oddsratio matched keywords,
  else took the second level, for the positive predictor. The first implementations also missed two edge
  cases, which the Codex review found. A chosen level that is not a level of the variable waited or emptied
  a side, instead of erroring. A vector level was recycled in comparisons.
- **Detection:** the shipped-Level `allowNone` survey, the user's decision, and a read-only Codex review of
  the three diffs; 2 of its 7 points were real.
- **Repair:** `allowNone`, INFO waiting states with level counts, and outputs cleared while waiting. The
  guessing helpers were removed. A non-level selection is an error; declared-but-unused levels still count, so
  a male-only cohort can name both sides. Three red-first tests: venn 84 fails, agepyramid 62, oddsratio 23
  and one crash.
- **Rule:** a waiting gate checks three things before it waits. Is the value one scalar? Is it a level of the
  variable (declared, not only observed)? Does the next ready run on the same object still work? The last
  matters most when a table's rows are built in `.init()`: blank them, do not delete them.

---

## 2026-10-18 — jsurvival event levels: a schema-only fix, and a test oracle that rounded to zero

- **Failure mode:** seven shipped Level options (lassocox, oddsratio, outcomeorganizer, survivalcont) naming the
  event, censored or positive level had no `allowNone`, so jamovi made the first level the event. Every backend
  already handled NULL correctly; the GUI could not send it. Separately, two pre-existing survivalcont test
  failures were oracle defects. One minimum-p oracle used `1 - pchisq()`: it rounded 27 candidate splits to
  exactly 0, and `which.min()` returned the first tie, (2, 4). The analysis's upper tail found the true minimum,
  (6, 9; chi-square 198 vs 92.9). The other test read the wrong panel. Two outcomeorganizer tests still expected
  no error after unassigned levels became a deliberate stop.
- **Detection:** the `allowNone` survey of shipped schemas; re-running each failure on the committed code before
  touching it, then recomputing the oracle both ways.
- **Repair:** `allowNone` plus descriptions; `test-jsurvival-level-allownone.R` (7 schema failures red first);
  oracle and panel corrected, pins updated to the deliberate behaviour.
- **Rule:** before adding `allowNone`, read the NULL path. It is often already there, so the fix is the schema.
  In any p-value oracle, use `lower.tail = FALSE` (or `log.p`); `1 - pchisq()` ties every strong effect at 0, and
  a minimiser then reports the first candidate, not the best.

---

## 2026-10-18 — chisqposttest: an option replaced the shown p-value, and every consumer kept the old one

- **Failure mode:** "Always Fisher's exact" substituted Fisher's p-value into the omnibus row only. The function
  returned the untouched Pearson `htest`, and a dozen downstream reads of `chiSqTest$p.value` made the
  decisions: the post-hoc gate, clinical summary, conclusion, export and analysis summary. Four sparse-table
  warnings also kept calling the shown p-value unreliable, and told the user to select the option already
  selected. On a 3 x 2 table (Pearson 0.038, Fisher 0.076),
  the table read "not significant" while two pairwise tests ran under it.
- **Detection:** found while writing release notes (the NEWS agent read the gate against the row). Codex mapped
  every consumer; two fixed-margin fixtures put the two p-values on opposite sides of 0.05.
- **Repair:** the resolved value travels with the object (`chiSqTest$omnibus_p`, `$omnibus_method`), and every
  gate and sentence reads it. Residuals, expected counts and Cramer's V stay on the Pearson fields. Sentences name
  the test that produced the p-value. The new test was run red first: 10+ failures on the old code.
- **Rule:** when an option swaps the value a table displays, attach the resolved value to the object the rest of
  the analysis receives, then grep every read of the original field. A substitution confined to `setRow()` is a
  display fix, not a statistical one.

---

## 2026-10-18 — release-day sweep: four checks that existed and were not run

- **Failure mode:** each defect had a guard or a written rule, and the guard never ran on the commit that
  broke it:
  - a fix commit added a direct `$deleteRows()` the guard test forbids (`waterfall`), and two more sat in
    `agreementintro` and `mixedcox`;
  - `survival` and `singlearm` stayed in `SurvivalT` for two weeks after development parking, so the next
    jsurvival regeneration would have deleted both;
  - the version bump left `agreementintro`'s pinned catalogue and a pre-reject waterfall test stale;
  - one `.u.yaml` rule mixed `||` and `&&` unbracketed (`agreement` nBoot), which jamovi folds left to right.
- **Detection:** running the guard tests and the release gate while writing NEWS; comparing umbrella menuGroups
  with each sibling's.
- **Repair:** helper calls; menuGroup restored after `release_gate.py` showed no new shipped hit (one Title-Case
  WARN fixed); catalogue and test updated to the deliberate behaviour; inner group bracketed. A
  `_updateModules.R --dry-run jsurvival` now plans 0 deletes.
- **Rule:** before a version bump or regeneration, run `test-utils-delete-table-rows.R`, the analysis's own
  tests, and `grep '^menuGroup' jamovi/<a>.a.yaml` against the sibling for every analysis the sibling ships. A
  `T`/`P`/`D` suffix found there is a deletion order, not a label.

---

## 2026-10-17 — meddecide 1.0.9 R CMD check: a two-week-old copy of the audit test

- **Failure mode:** five failures in the sibling's `test-meddecide-library-audit.R`, all from its 2026-10-01 copy.
  The umbrella's copy had followed each behaviour change since (psychopdaROC's required `negativeClass`, its Run gate
  and its refusal of a single-cohort meta-analysis; decisioncompare's explicit negative levels; lassologistic's
  `schneeweiss` -> `smallest`), and audit tests never sync. The shipped `R/` and yaml were byte-identical, so only a
  diff of the test explained it. Behind the two NOTEs: a bare `combn` and four aes() columns in top-level helpers (R6
  bodies are invisible to the check, top-level functions are not), and `MASS` with no call - a true detection: its
  one use, `MASS::ginv` in the DeLong code, left on 2026-10-10. MASS is still needed, though: psychopdaROC's
  `fitdistr` smoother reaches it through pROC, which only Suggests it, and fails silently without it. Behind those, a
  failure only the source tree shows: the unused-Imports guard listed `MASS` and `tibble`, hidden on CI because the
  last pushed commit had two analyses removed, which turns that guard into a skip.
- **Detection:** `diff` of the audit test across the two repos; the suite run in both contexts (the check's copy of
  `tests/` and the sibling's source tree) against the package the check installed; a `git archive` of HEAD to show
  the guard's failure predated the edits; a review panel (four refuting agents, Codex) that moved two first fixes.
- **Repair:** mirrored the umbrella test; `utils::combn`; `.data$` in the three aes() calls with a file-local
  `@importFrom rlang .data` - the first fix, `globalVariables()` entries, would have hidden `result` and `test`
  package-wide in seven codebases. `MASS` is declared where it is used: `@importFrom MASS fitdistr` on
  psychopdaROC.b.R and a `requireNamespace("MASS")` on the `fitdistr` path, so R CMD check, the audit guard, the
  release gate and `prune_conflicts()` all see it, and it leaves with the analysis if that is parked (the first fix,
  a `zzz_imports.R` tag plus a name exemption in the guard, could do neither). The parked clinicalscore's
  `MASS::polr` is a second reason to keep it. A test now runs the `fitdistr` smoother. `tibble`, called by no
  meddecide analysis (parked ones included), left Imports with its stale tag.
- **Rule:** mirror `test-<module>-library-audit.R` in the same pass that edits it. A package a module needs only
  through another package's Suggests is a real Import that no code scan can see: declare it at the point of use
  (`requireNamespace()` plus the analysis's own `@importFrom`), never by exempting it in a guard, and never prune on
  the scan. Give a top-level helper's aes() columns `.data$`, not `globalVariables()`. Before trusting a green
  sibling CI, check whether that run had an audited analysis absent - the park-aware guards skip then.

---

## 2026-10-17 — kappaSizeFixedN: two regression tests that could not fail

- **Failure mode:** the security audit's raters test built its analysis without `data =`, so jmvcore's `run()`
  called `self$readDataset()` (set only by jamovi's engine) and stopped with "attempt to apply non-function" before
  `.run()`. It was red from the commit, and it could not have gone green with or without the guard. Validation C23
  read the Study Explanation after that pane became default-off: both sides were `""`, so `identical("", "")` passed
  without comparing a bound. The same pass found four smaller defects: the audit's new msgid in no catalog; a
  Methodology sentence ("can report a value up to about 0.001 lower") still shown when kappaSize's walk ended 23.8
  below the bound, or never ran; a planning caveat conditioned on kappa0 alone; and a numerical bracketing failure
  (prevalence <= 1e-10) worded as the chi-square never reaching its critical value.
- **Detection:** a baseline run before any edit (1 error), then Codex's static review, every claim re-run in R.
- **Repair:** `data = data.frame()`; C23 turns the pane on and asserts a finite bound first; `i18nUpdate()` run on a
  scratch copy first (0 churn), Turkish added, and a test of every backend `.()` literal against tr.po; the `n`
  backstop checks whole numbers; an `engine_ok` gate; the caveat and the refusal reworded.
- **Rule:** run a new regression test red first against the code without its fix, and read why it is red. An error
  raised inside the framework is not the guard firing. When a default turns a pane off, grep the tests that read
  that pane: an extractor over `""` returns `""`, and two empty strings compare equal. Test i18n completeness from
  the source's literals, not from the catalog's entries, which cannot show a msgid that was never extracted.

---

## 2026-10-17 — kappaSizeFixedN: a verdict gate the model's parameter space made unreachable

- **Failure mode:** the red "cannot demonstrate agreement" verdict fired only on `bound <= 0`. The bound cannot fall
  below the common-correlation model's floor, -p^(R-1)/(1-p^(R-1)) for a binary outcome, which for a rare finding
  with 3+ raters is next to zero (p .02, 6 raters: -3.2e-9). So however few the subjects, the bound stayed positive
  and the amber block said "these subjects can therefore show that agreement exceeds chance": 117 of 180 binary
  designs with fewer than 2 expected positive subjects (n p 0.22-1.5) printed it; red fired in 3, all two-rater.
  Every one also showed "Sparse categories", so the panel contradicted itself rather than staying silent.
- **Detection:** `/review-function` extreme-design sweep (n 11, p .01, 6 raters gave +0.0000011 under the amber
  claim), then a sweep of realistic rare-finding designs counting the claim against n * p.
- **Repair:** no exclusion claim under the sparse rule; a red block when n * min(p) < 1 for any outcome; kappaSizeCI's
  "Rare category." block ported. The sweep's count went 117 -> 0.
- **Rule:** before trusting a threshold verdict on an estimate, check that the estimate can reach the threshold
  for every input the analysis admits - a bound clipped by a parameter-space floor can make a gate unreachable.
  Also from the same pass: R's stdout to a file is block-buffered, so a progress line that appears late is not a
  slow loop (an apparent 6 s per design was 0.4 s); and a PO entry whose first line is `msgstr ""` may be the
  start of a multi-line translation, not an empty one - parse the entry before calling it untranslated.

---

## 2026-10-17 — kappaSizeFixedN: an optimiser inside a root finder, and a test that pinned a failure as an invariant

- **Failure mode:** the restricted-ML bound fitted the proportions with BFGS over the plain simplex, a flat 1e10
  outside the model, and a warm start from the previous fit. Near a rare category's floor BFGS stopped short
  (finite-difference probes crossed the wall) or ran onto its iteration cap, and the warm start made the statistic
  depend on the order of evaluation (one rho: -2.54 fitted first, +3.83 after a fit 0.01 lower), so `uniroot` saw no
  change of sign. 18 of 160 extreme designs reported "could not be re-estimated" although a root existed. Separately,
  validation test C16 asserted "the bound never falls below the anticipated proportions' model floor"; that held only
  BECAUSE the re-estimation failed there - a re-estimated bound may legitimately fall below it.
- **Detection:** `/check-function-full` reproduced IR-03; an extreme-design sweep against an independent multi-start
  oracle, then `uniroot` instrumented to print every evaluation. C16 failed the moment the fit started working.
- **Repair:** `.rmlFitter()` - p = t + (1 - K t) softmax(theta) keeps every theta inside the model, `nlminb` with
  restarts, two cold starts. C16 now checks the equal-proportion floor once proportions are re-estimated, and pins
  the oracle roots. Also found: the jamovi client renders an Html element only when its content is non-empty, so a
  warnings-only panel set to `""` keeps the previous run's text; the panel now gets `<div></div>`.
- **Rule:** an optimiser called inside a root finder must be a function of its argument alone (fixed starts, no state
  carried between calls). Constrain a fit by parametrisation, not by a flat penalty. Before calling a test invariant
  broken by a fix, ask whether it only ever held because the code path it guards was failing.

---

## 2026-10-16 — kappaSizeCI: a performance finding measured at typical inputs, not at the ceiling

- **Failure mode:** the trio pass logged "engine runs with the Summary pane off" as not worth fixing on a measured
  0.16-0.48 s, taken at n up to 17,115. The engine's cost is linear in n and the code admits n up to 100,000 on its
  slowest engine: 10 s per run there, for a number the analysis then discarded.
- **Detection:** `/fix-function kappaSizeCI --apply` timed designs near the 100,000 ceiling with the Summary pane off.
- **Repair:** run kappaSize only for the Summary pane or when the closed form is NA; test mocks the engine to fail.
- **Rule:** a "too cheap to fix" verdict is measured at the worst input the code permits (here the ceiling it
  enforces), not at a typical one. Also: a Bash heredoc decodes `\uXXXX` exactly as the Edit tool does; after
  writing any escape through either, `LC_ALL=C grep -n '[^ -~<TAB>]' <file>` and re-escape in Python.

---

## 2026-10-16 — kappaSize trio: one heuristic, three copies, one bug; fixed in one file first

- **Failure mode:** the decimal-comma diagnosis was copied into all three kappaSize parsers. Each re-split only on
  `;`/`|`/space and dropped the tokens it could not read, so the typo `1.2, 0.8` was told to "use a decimal point".
  The security audit fixed kappaSizeCI alone (one function per pass), which broke the 2026-10-15 rule "grep the
  siblings the same day" until the user asked for the siblings.
- **Detection:** adversarial `props` inputs in `/security-audit-function kappaSizeCI`; reproduced in both siblings.
- **Repair:** `kappaSizePropsLookDecimalComma()` and `kappaSizeSourcifyOption()` in `R/utils-kappasize.R`, called by
  all three backends; regression tests in each release-review file.
- **Rule:** a fix to a block that exists in a sibling goes into a shared helper in the same pass, even when the
  pass is scoped to one function; the scope rule limits what is reviewed, not where a confirmed copy is fixed.

---

## 2026-10-16 — kappaSize trio: a free-text option exported executable syntax, and an audit called it clean

- **Failure mode:** jmvcore's default syntax generation wraps a String option in quotes without escaping it. A
  `props` value such as `0.2", alpha = {<code>; 0.05}, citype = "two_sided` made the syntax pane show a call that
  parses, and pasting it into R runs `<code>`. The 2026-10-15 security audit of kappaSizePower recorded "no
  findings": the codegen category is rated "shown, not evaluated", so nobody evaluated the pasted snippet.
- **Detection:** `/security-audit-function kappaSizeCI` parsed `asSource()` for a crafted value, then evaluated it
  with a canary (`file.create`); the file was created.
- **Repair:** `props`-scoped `.sourcifyOption` with `encodeString()` in kappaSizeCI; siblings logged.
- **Rule:** for every free-text option, round-trip a quote-breaking value through `asSource()` and `parse()`: the
  value must come back identical and no other argument may appear. "Shown, not evaluated" is not a severity
  argument when a user is expected to copy the code into R.

---

## 2026-10-16 — kappaSizeCI: a review commit typed raw non-ASCII into three msgids

- **Failure mode:** 77e3905bd added three `.()` sentences with a literal kappa, curly quotes and an em dash.
  The same file escapes every other glyph (`\u03ba`), and `release_gate.py` has no non-ASCII check, so the
  commit passed every gate while `R CMD check` would WARN on the file. Likely cause: the Edit tool decodes
  `\uXXXX` typed into old/new strings (it did so again in this pass, making the edit a no-op).
- **Detection:** `/release-review-function kappaSizeCI`, a byte scan of the code (not comments) of the scope
  files, confirmed with `tools:::.check_package_ASCII_code(".")`.
- **Repair:** Python replace to `\uXXXX` (runtime string and catalog msgid unchanged); a token-level test in
  `test-kappasizeci-release-review.R` fails on any non-ASCII outside comments.
- **Rule:** after any edit that adds a user-visible string with a symbol in it, run
  `Rscript -e 'tools:::.check_package_ASCII_code(".")'`; never trust the Edit tool with an escape.

---

## 2026-10-15 — kappaSizeCI: the n was planned for one analysis while the Notes recommended another

- **Failure mode:** the sample size held the category proportions at their anticipated values
  (RD2012 p.780; kappaSize). For 3+ raters the Notes then told users to re-estimate them by ML at each
  kappa, because the plug-in interval under-covers.
  - At the reported n, that recommended interval missed the requested limits. RD2012's own example
    needed 190, not 171; with 6 raters, 147, not 110.
  - Both statements were individually sourced. The contradiction lived between two panels, and the
    same-day validation (VALIDATED) tested each claim on its own.
- **Detection:** `/independent-reviewer kappaSizeCI`. It computed the expected limits, the planning
  quantity RD2012 itself defines, under the analysis the module recommends, not only under the one
  the n was built for. A simulation at the reported n then confirmed the gap.
- **Repair:**
  - n = max(fixed-proportion n, restricted-ML n) for every design except a binary outcome with two
    raters (`.governingSlopes`, `.rmlSlopes`).
  - Model disclosure for binary 3+-rater designs.
  - The small-sample citation now keeps its qualifiers.
  - The one-sided "ensuring" is gone.
- **Rule:** when an output recommends how the study should be analysed, the planning quantity must be
  computed for THAT analysis. Test the recommendation and the planned number together.
- **Auditor's own misses, same pass:**
  - The first fix applied re-estimation at 3+ raters only. The audit's simulation then showed the
    plug-in also under-covers with 3 categories and two raters (0.928-0.932). The source paper (ADE
    2001) re-estimates for any number of raters there. **Rule:** read the condition off the source
    paper, not off where the first example happened to fail.
  - An oracle mismatch (30,574 vs 30,578) was the ORACLE's error: George-Bowman's alternating sum
    loses precision near p = 1 and returned a negative cell. **Rule:** adjudicate with a third method
    before editing either side, and evaluate symmetric binary models at the smaller proportion.
  - The displayed `⌈crit / slope⌉` at a fixed 6 significant digits ceiled to the wrong n when the
    quotient sat within 0.004 of a whole number. The digits are now adaptive. **Rule:** a displayed
    reproduction of a rounded-up quantity needs enough digits to round the same way.

---

## 2026-10-15 — kappaSizeCI: "the minimum n" was a vendor search result, and the sparse box judged the wrong cells

- **Failure mode:** the analysis printed kappaSize's own `n` under "It returns the minimum number of subjects".
  kappaSize's loop starts at 11 and stops at X² ≥ crit + 0.001, so the n was above the defined minimum in 23
  of Rotondi & Donner's 265 published cells, and 11 when 5 suffice.
  - Earlier reviews compared the module only with kappaSize (2,560 "exact" matches). That proves plumbing,
    not the number.
  - Separately, for a binary outcome with 3+ raters, the sparse notice judged the unpooled
    "exactly k of n" cells, which the published 1-df test pools. 19 of 40 designs were flagged spuriously,
    including a 976-subject study told to "use fewer raters".
- **Detection:** `/validate-function kappaSizeCI depth=exhaustive` compared the module with the paper's printed
  tables. Its oracle cells were typed from ADK 2001 eq. (4) and RD2012 p.779, not from the module. The same
  oracle with the paper's rounded 3.84 reproduced all 265 printed values, which pinned it.
- **Repair:** n is now `ceiling(crit / min slope)` (`.minimumN`). The Study Explanation shows that arithmetic,
  and the Summary pane explains kappaSize's different figure beside it. Sparse cells are pooled as in
  kappaSizePower.
- **Rule:**
  - Validate a wrapped engine against the method's PUBLISHED numbers, and against an oracle typed from the
    paper, never only against the engine.
  - When a sibling analysis fixes a shared statistical decision (here: which cells the 1-df test uses), grep
    the other siblings for the same decision the same day. kappaSizeFixedN still judges unpooled cells.
- **Auditor's own miss, same day:** the validation report called the vendor excess "1-2 subjects".
  - The excess is ⌈0.001/slope⌉ ≈ n × 0.001/crit, i.e. 0.026% of n, so it is 25 subjects at n = 93,611.
  - A test asserting it exposed the error.
  - State an error that scales with n as a proportion, not as the count seen on the designs in hand.

---

## 2026-10-15 — kappaSizePower: a power "correction" was validated on the designs that produced it

- **Failure mode:** the 2026-10-14 fix for VAL-09 displayed a local (Mitra) projection as a point figure ("power
  of about 0.76 ... about 688 subjects give the stated power"). It fired whenever the projected loss exceeded 0.02.
  - It was checked against simulation on 5 designs and accepted as "pessimistic, so it never understates".
  - On other designs it was wrong in both directions: false alarms in 5 of 12 two-rater designs (true power
    0.81-0.83), and an understatement at kappa 0.2 -> 0.4 and whenever kappa1 < kappa0.
  - A fixed cut on projected power also depends on alpha and power, so "never fires at two raters" held only at
    alpha 0.05.
- **Detection:** `/independent-reviewer` simulated the test the Notes describe on designs the fix had not seen
  (`development-ideas/kappaSizePower-independent-review-2026-10-15.md`). Codex's plan review caught the
  alpha-dependence of the proposed 0.05 cut.
- **Repair, second attempt (the first failed its own held-out check):**
  - First attempt: keep the projection, trigger on its noncentrality ratio (< 0.85), and call its N "a rough guide".
    Pre-registered held-out designs rejected it: published-N power 0.28 with a guide reaching only 0.66
    (kappa1 < kappa0), and 0.917 at a 0.90 target where it claimed a shortfall. The guide was worse than the
    published N in 6 of 16 designs (`-projection-*.csv`).
  - Final: for a binary outcome the module simulates the recommended test (pooled cells, prevalence by ML at
    kappa0; vectorised, R = 4000, seed shown, global RNG restored; 0.02-0.13 s per run, 1.2 s on the first call) and reports a simulated N when
    power is more than 0.03 short. 3-5 categories get a qualitative note.
  - Pre-registered check against an independent `optimize()` simulation (block W): agreement 40/40, firing
    40/40; the reported N reached the target within -0.009 to +0.031 in 20/20.
- **Rule:**
  - A number produced by an approximation and shown to users needs simulation on HELD-OUT designs. They must span
    alpha, power, effect direction and the structural factor (raters, categories) before release.
  - The designs that suggested a fix cannot validate it.
  - Never state a direction ("conservative") from a handful of designs.
  - Trigger warnings on quantities that do not move with incidental options.
  - When a local approximation's own error is as large as the effect it corrects, stop correcting it. Simulate the
    actual test instead, if that is cheap; here it was a 1-parameter, vectorisable fit.
- **Auditor's own miss, same day:** my asymptotic derivation for the two-rater plug-in test (`AUD-H15`)
  overstated simulated power by 0.025-0.067 at rare prevalence. Derive, then simulate, before a derivation
  carries a finding.

---

## 2026-10-14 — decisioncurve: the `allowNone` repair shipped without its header

- **Failure mode:** the entry below added `allowNone: true` to both Level options in
  `decisioncurve.a.yaml`. It was committed (9c112088e) with a `decisioncurve.h.R` from before
  that edit, so the compiled `OptionLevel$new()` calls had no `allowNone`, and the help text was
  also out of date.
  - The test suite stayed green: jmvcore's R-side `OptionLevel` keeps no `allowNone` field, and
    every test passes the level explicitly.
- **Detection:** `/fix-function` noticed the header's mtime was older than its `.a.yaml`, then
  grepped the header for `allowNone=TRUE` (0 hits; `competingsurvival.h.R` has 4).
- **Repair:**
  - `jmvtools::prepare()`; `git diff --name-only` showed `decisioncurve.h.R` as the only change.
  - Guard RR-07 deparses `decisioncurveOptions$initialize`; it is red on the committed header and
    green after.
  - `man/decisioncurve.Rd` still needs `devtools::document()`.
- **Rule:**
  - After any `.a.yaml`/`.r.yaml` edit, run `prepare()` and see `R/<fn>.h.R` in `git diff` before
    calling the change done.
  - A header older than its yaml is a finding even when every test passes.

---

## 2026-10-14 — decisioncurve: five review passes missed a GUI-only reversed event level

- **Failure mode:** `outcomePositive` and `decisionRulePositive` were `type: Level` with no
  `allowNone`.
  - The jamovi client then pre-selects `levels[0]`, which is usually the non-event ("No", "0").
  - Every new GUI analysis computed its decision curves for the wrong event, and its clinical rule
    with the recommendation reversed.
  - Independent review, release review, check-function, check-function-full and fix-function all
    passed it on 2026-10-12/13.
  - The class had already been fixed in enhancedROC, psychopdaROC and lassologistic on 2026-10-09,
    but decisioncurve was not swept.
- **Why nothing caught it:**
  - Every test, oracle and differential run passes the level explicitly from R, so none of them
    exercised the client's auto-fill.
  - The "Possible Inversion" guard fires only for a discriminating model with a DeLong upper bound
    below 0.5, so it covers part of the failure, not all of it.
- **Detection:** reading the memory note on LevelSelector auto-fill while deciding whether a
  missing level should be an ERROR or a pending INFO (review guide §25).
- **Repair:**
  - `allowNone: true` on both Level options.
  - An INFO pending state that lists the outcome levels with their counts.
  - The rule is left out with an INFO while its level is unset.
  - Tests RR-01 (two blocks), red on the pre-review backend.
- **Rule:**
  - A Level that names an event, a positive class or a recommendation carries `allowNone: true`,
    and the backend treats NULL as "not chosen".
  - Search for this class by the option's ROLE (`grep -B1 -A4 "type: Level" jamovi/*.a.yaml`), not
    by symptom. R-API tests cannot see it.
  - 116 of 168 Level options in this module still lack `allowNone` (TODO.md).

---

## 2026-10-14 — decisioncurve: an inflated speed-up, and a phantom row key from `paste0()`

- **Failure mode 1:** `/review-function` first reported the vectorized bootstrap as 6x faster
  (3.63 s -> 0.60 s), and a TODO comment carried that number.
  - The 3.63 s came from a loop I wrote to imitate the method, not from the method itself.
  - That loop re-subset the data inside the threshold loop, which the module never did.
  - Timed on the module's own `.calculateBootstrapCI()`, the method took 2.23 s, so the true
    speed-up was 2.4x. The comment was corrected before the report went out.
- **Failure mode 2:** with rows moved to `.init()`, a lone model with "Statistical comparison"
  ticked aborted the run with `subscript out of bounds`.
  - `paste0("pair_", seq_len(0))` is `"pair_"`, not `character(0)`: `paste0()` drops zero-length
    arguments.
  - That produced one row key with no label behind it.
- **Detection:**
  - Failure 1: re-timing the real method before writing the report.
  - Failure 2: the existing CF-decisioncurve-01 test, whose last call is exactly that lone-model case.
- **Repair:** row keys are built with `sprintf()`, which returns `character(0)` for empty input.
  RF-decisioncurve-08c asserts zero comparison rows for a lone model.
- **Rule:**
  - Benchmark the code that ships, called the way it ships, and time the replacement against that
    baseline. Never time a re-implementation of the baseline.
  - Build keys or labels from a possibly empty sequence with `sprintf()` or
    `paste0(..., recycle0 = TRUE)`, and test the zero-count case.

---

## 2026-10-13 — decisioncurve: a skip justified by a false claim, and a "no message" test that could not fail

- **Failure mode 1:** both comparison tables skipped every pair involving the clinical decision
  rule, with a notice saying the rule "has no values to resample".
  - The rule's 0/1 vector was stored in `.dcaResults[[rule]]$predictions` a few hundred lines
    above.
  - Three validation and review passes read the notice and accepted it.
  - Rule versus model, the comparison clinicians most often want, was never offered.
- **Failure mode 2:** the first regression test for the ggplot2 message "Scale for fill is already
  present" rendered through `image$saveAs()`.
  - That path uses a theme with no fill scale, so the conflict never arises, and the test passed
    on the unfixed code.
  - Separately, the first fix wrapped `scale_fill_manual()` in `suppressMessages()`. The message is
    emitted by the `+` that adds the scale, so that wrapper silenced nothing.
- **Detection:**
  - `/check-function-full decisioncurve` asked what the rule's predictions actually were.
  - Codex's plan critique predicted the vacuous test, and running the new tests against a snapshot
    of the pre-fix code confirmed it.
- **Repair:**
  - Both tables resample `.dcaResults[[m]]$predictions`. The skip and its notice are gone, and
    the comparison runs whenever there are two strategies, a lone model plus a rule included.
  - The oracle test enters the same rule as a numeric 0/1 model column and requires identical
    bootstrap statistics.
  - The message test now calls the renderer with `jmvcore:::getGlobalTheme("default", "jmv")`.
    It is red before the fix and green after.
- **Rule:**
  - A skip or "cannot compute" message must name the missing input, checked against what the code
    holds at that point.
  - A test of theme-dependent behaviour (scales, palettes, messages from `+ ggtheme`) must render
    with the jamovi global ggtheme, not `saveAs()` or `theme_bw()`.
  - Every new regression test is run once against the pre-fix code.

---

## 2026-10-13 — decisioncurve: undefined table cells reached jamovi as "NaN" and "."

- **Failure mode:** cells with no defined value were written as raw `NA`:
  - the range of benefit of a model that never beats both references (`NA_real_`);
  - PPV with nobody classified positive, NPV with nobody classified negative, and patients
    screened per true positive with no true positive (logical `NA`).

  jmvcore's `Cell$asProtoBuf()` sends a numeric NA as a double, which jamovi prints as "NaN", and a
  logical NA as missing, printed ".". On the shipped `decisioncurve_test_data`, 8 of 21 NPV cells,
  2 PPV cells and 2 screened-per-TP cells showed "." with no reason. Two validation passes and an
  independent review missed it, because `$asDF` and `as.data.frame()` read both forms back as `NA`.
  That made every existing assertion pass.
- **Detection:** `/check-function --profile release` read cells through `getCell()$value` instead of
  `asDF`, then printed what the client would draw.
- **Repair:** a private `.footnoteNA()` (the decisioncalculator pattern) writes `""` and footnotes the
  reason. The benefit-range cells take no footnote, because the table's "none" note already names the
  model. Regression block in `test-decisioncurve-independent-review.R`; it was red (15 failures)
  before the fix.
- **Rule:** a test of what the user sees reads `getCell(col, rowNo)$value`, never `asDF`, whenever
  a cell can be undefined. `asDF` reports a blank cell, a "." cell and a "NaN" cell all as `NA`.

---

## 2026-10-13 — decisioncurve: two inversion-guard gates were anti-conservative in sparse or tied data

- **Failure mode:** the new "Possible Inversion" warning was first gated on the 95% DeLong (Wald)
  interval lying below 0.5. Codex's exact enumeration showed 11% false alarms at 2 events / 8
  non-events. The replacement gate added `wilcox.test(alternative = "less")` at p < 0.025. With ties,
  or a group above 49, that switches to the normal approximation. With 2 events among 20 tied zeros
  and 80 tied ones it gave p = 0.0024; the exact probability is choose(20, 2) / choose(100, 2) = 0.038.
  Both gates looked calibrated in my own simulation, whose continuous data had no ties and
  moderate classes.
- **Detection:** two read-only Codex passes (`codex exec -m gpt-6-astra -s read-only`): a plan
  critique, then an adversarial review of the diff. Each produced a concrete counterexample.
- **Repair:** the guard fires only when the DeLong upper bound is below 0.5 AND a seeded Monte Carlo
  permutation test of the event rank sum gives (b + 1) / (B + 1) < 0.025 (B = 2000, own seed
  substream). Re-simulated through the public wrapper:
  - false alarms 2.2-2.7% on continuous nulls, 0% on the tied configuration, 1.3% for a binary rule;
  - detection 80% at 15/35 and 99.8% at 60/140.

  Regression tests are in `test-decisioncurve-independent-review.R`.
- **Rule:** a significance gate on a rank statistic must be valid under ties and in sparse classes.
  Use an exact or permutation p, not a Wald interval or a normal approximation, whenever the data
  can be discrete (a 0/1 rule, rounded scores) or one class can be small. Null simulations for a
  guard must include tied and sparse-class configurations, not only continuous moderate-n data.

---

## 2026-10-13 — decisioncurve: the curve point labelled 15% was computed at 0.15000000000000002

- **Failure mode:** the threshold grid came from `seq(0.05, 0.50, by = 0.01)`, and 5 of its 46
  points sit just above their decimal label (6%, 12%, 15%, 21%, 22%). Predictions are compared with
  `>=`, so a patient whose risk is stored as exactly 0.15 was "not treated" on the curve at 15%. The
  table row at 15% did treat them. On a lookup-table score the table had the model above treat-all at
  12% and the curve had it below. Everything read off the curve inherited the error: range of
  benefit, average net benefit (one model's gain flipped sign), both comparison tables and three
  plots. All 69 existing tests passed because their predictions were continuous, so no prediction
  ever equalled a threshold.
- **Detection:** `/validate-function decisioncurve depth=exhaustive`. A 12-row fixture had ties on
  every threshold and its expected values came from a blinded exact-fraction oracle. Comparing the
  bundled 3-decimal data with dcurves at the labelled decimals located the points. The adjudicating
  check, dcurves at the module's own float grid, agreed, which pinned the fault on the grid, not
  the formula.
- **Repair:** after `seq()`, a point within 8 machine epsilons of its 10-decimal rounding is snapped
  to it (`.generateThresholds()`). A user-entered bound with more digits is never moved. Tests in
  `test-decisioncurve-validation.R` (VAL-decisioncurve-01).
- **Rule:** a threshold the user reads as a decimal must be that decimal before `>=`/`<=` compares
  data to it. Fixtures for any threshold rule need data exactly ON the threshold, and the grid
  should be checked with `sum(g != round(g, 10)) == 0`.

---

## 2026-10-12 — lassologistic: droplevels() on the complete cases turned a dropped column into a crash

- **Failure mode:** the `/review-function` fix ran `droplevels()` on the complete cases so an unused
  first level could not leave the dummies collinear. A factor that varies overall but takes one value
  in every complete case (its other level only where Ki-67 is missing) then reached `model.matrix()`
  with one level, and the whole analysis stopped with "Design matrix error: contrasts can be applied
  only to factors with 2 or more levels". Before, its all-zero dummy was dropped as degenerate.
- **Detection:** `/release-review-function` read the diff of the newest commit and asked what each
  new preprocessing step does at its boundary, rather than re-running the tests that commit added.
- **Repair:** `.cleanData()` drops any predictor with one value among the complete cases, reports it
  in its own notice, and recounts the complete cases without it. Oracle: the result equals a run
  that never selected it. Test in `test-lassologistic-release-review.R`, red on the previous code.
- **Rule:** a preprocessing step that shrinks a set (`droplevels`, `na.omit`, a filter) needs a
  test at the size where it leaves too little: one level, zero rows, one column.

---

## 2026-10-12 — lassologistic: a demo that only showed the guards, and a fingerprint that was not a hash

- **Failure mode:** the bundled `lassologistic_pannen` separated the classes completely, so the default
  demo showed apparent AUC 1.000, "not estimable" calibration and scoring odds ratios of 5.3e4. Two
  tests used that demo AS their separation fixture, so fixing the data broke them. The bootstrap cache
  key (column sums + index-weighted sums) kept its value when (1, -2, 1) was added to three
  consecutive rows. The calibration note read a corrected slope > 1 as "too moderate" even when no
  predictor carried signal.
- **Detection:** `/review-function` ran the defaults on the bundled data and simulated bootstrap-corrected
  against external performance (12 null datasets: corrected AUC up to 0.64, slope up to 2.3, external
  AUC 0.50). A Codex plan critique found the fingerprint collision and the first-level-unused reference.
- **Repair:** regenerated example data with clinical overlap (apparent AUC 0.961, about 0.94 in new
  data); synthetic fixtures for the separated and serious-warning tests; `rlang::hash()` cache key;
  a caution note when the corrected AUC is poor. Tests in `test-lassologistic-review-2026-10-12.R`.
- **Rule:** an example dataset must exercise the normal path. Run the defaults on it and check that no
  degenerate branch fires. A test of a degenerate branch builds its own fixture, never the demo data.
  A cache key over data is a hash, not a set of moments.

---

## 2026-10-12 — lassologistic: a guard that contradicted itself, and a cache that must rebuild its notes

- **Failure mode:** the wide-score guard fired above 100 points for one factor while its own text said a
  usable score stays under 20 in total, so the default Smallest-unit score on the bundled PanNEN data
  (-23 to 120) passed with no warning. Separately, every option toggle re-ran 200 bootstrap `cv.glmnet`
  refits (26 s at n = 1500, p = 30), and notices rendered in the order raised, so an INFO sat above
  every warning.
- **Detection:** `/check-function-full` comparing the three scoring methods on the bundled example,
  timing the bootstrap, and reading the rendered notice order.
- **Repair:** Max-scaled is the default and the compare-mode primary; the guard uses 20 points, the
  `scoringMaxPoints` maximum. The bootstrap summary is kept in `validationTable$setState()` with a key
  over the options and a data fingerprint, and rows AND notes are rebuilt from it every run.
  `.renderNotices()` sorts by severity. Tests in `test-lassologistic-fix-2026-10-12.R`, all red on HEAD.
- **Rule:** a guard's threshold and its message must state the same number. When a `.run()` result is
  cached across runs, rebuild its notes from the cache: jmvcore restores cells and `state` from the saved
  result but never the notes set in `.run()`, so caching values alone shows a table stripped of caveats.

---

## 2026-10-12 — lassologistic: ordinal predictors, scoring eponyms, an unseen plot line

- **Failure mode:** an Ordinal (ordered-factor) predictor went through `model.matrix`
  with R's default `contr.poly`, so the tables showed `grade.L`/`grade.Q`, and the score
  printed "grade.Q: present" while awarding that point to grades 1 and 3. Separately,
  "Schneeweiss" divided by the smallest coefficient (Schneeweiss 2003 adds a point per
  0.3 ln OR), Beta10 was cited to a paper that rounds beta with no x10, and the ROC plot
  drew `abline(0, 1)` on pROC's specificity axis: the anti-diagonal, beside pROC's own
  chance line.
- **Detection:** `/validate-function` with an ordered-factor fixture and module internals
  for which rows earn a point; citations read in the primary text or open-access papers
  that cite them. The plot line was missed by that validation (the renderer ran, the PNG
  was never looked at) and found only when the fixed plot was opened.
- **Repair:** pin `contr.treatment` for every factor locally (`withr::with_options`),
  rename the method key to `smallest` and re-cite, remove the extra diagonal; regression
  tests `VAL-lassologistic-01..11` in `tests/testthat/test-lassologistic-validation.R`.
- **Rule:** never let a design matrix inherit `options("contrasts")`; jamovi delivers
  Ordinal as `ordered`. An eponymous method is verified against the eponym's own paper,
  not against a secondary source that names it. A plot audit means opening the image,
  not only proving it renders. `clinicalscore` carries the same Schneeweiss label.

---

## 2026-10-11 — dual ROC comparison: PR estimators diverged after a sibling repair

- **Failure mode:** `enhancedROC` used count-interpolated PR area while
  `psychopdaROC` still exposed the shared legacy trapezoid as unqualified AUPRC.
  Constant-score controls revealed the inflation: prevalence 0.10 became 0.55.
- **Detection:** compare both public wrappers against independent tie-aggregated
  integration and PRROC, then inspect plotted coordinates and metric labels.
- **Repair:** call the existing interpolated-area helper in `psychopdaROC`; keep
  average precision distinct and draw its step curve. Test constant and tied scores,
  both score directions, and saved-image restoration in both analyses.
- **Rule:** equal ROC AUC does not establish equal PR area, cutoff rules or analysis
  populations. Align the estimand, preprocessing and interval method before comparison.
- **Desktop-only failure:** base factor row-subsetting dropped jamovi's numeric
  `values` attribute before `toNumeric()` was called. Ordinary numeric fixtures
  passed, but an imported integer-nominal score reached cutpointr as a factor and
  produced missing confusion counts. Convert complete marker columns before any
  filtering or patient aggregation, while preserving original patient IDs.
- **Export failures:** fixed-rate and effect-size images read sibling tables, and
  unseeded dot-plot jitter moved between exports. Save primitive plot inputs in each
  image state and give jitter a local fixed seed; verify native saved-state redraws.

## 2026-10-11 — enhancedROC: demoting an ERROR to a WARNING left a test exercising nothing

- **Failure mode:** an invalid Partial AUC range became a WARNING (F-51). A test titled "a fatal validation
  error leaves the instructions panel intact" used that range as its fatal case. It still passed, because
  it only checked the notice title, but it no longer reached any fatal path.
- **Detection signal:** grepping the tests for the old behaviour (`partialRange = "not,numbers"`) before
  running them, and reading what each hit was meant to prove.
- **Prevention rule:**
  - When a refusal changes severity, read every test that triggers it for its purpose, not its assertion.
    Move a test that needs the old severity to another input that still has it (here, a positive class
    absent from the data).
  - A display string built from parsed numbers loses the user's notation (`as.numeric("1.0")` prints
    `1`). Validate with the parsed value and display the user's trimmed text.

---

## 2026-10-11 — enhancedROC syntax-pane fix: `inherits(option, "OptionString")` also matched Variables

- **Failure mode:** the codegen fix escaped String and Level options in `.sourcifyOption()` with an
  `inherits(option, "OptionString")` branch. jmvcore's `OptionVariable` inherits `OptionString`
  (`OptionVariable > OptionString > Option`), so a syntactic outcome name came out as
  `outcome = "y"` instead of jmvcore's bare `outcome = y`. Only `OptionVariables` sits outside
  that chain.
- **Detection signal:** the existing F-34 round-trip test failed. Re-running it with the old method
  patched back in passed, which isolated the new branch.
- **Prevention rule:**
  - Before branching on an R6 class, print `class(<Option>$new(...))` for every option type the
    method sees. Inheritance in jmvcore does not follow the names.
  - Run the analysis's existing `asSource()` tests after any `.sourcifyOption()` change, not only
    the new ones.

---

## 2026-10-11 — enhancedROC: a lowercase test file never ran in any filtered test run

- **Failure mode:** every enhancedROC test run this session used
  `devtools::test(filter = "enhancedROC")`. The filter is case-sensitive, so
  `test-enhancedroc-pr-clinical.R` never ran. Each run reported "0 failures" for a set that was
  missing a file.
- **Detection signal:** the release review's case and naming gate (`ls tests/testthat | grep -i`)
  listed a file that the filtered runs had never counted.
- **Prevention rule:**
  - Name test files with the exact `.a.yaml` `name:` case.
  - Before quoting a filtered test total, compare `ls tests/testthat | grep -ic <fn>` with the
    number of files the run reported.

---

## 2026-10-11 — meddecide audit tests: "known failures" hid two real defects among stale pins

- **Failure mode:** after the psychopdaROC refactor (2026-10-10) and two decisioncalculator passes,
  `test-meddecide-library-audit.R` had 9 red blocks and the meddecide release test had 2. They were
  carried for a day as "pre-existing, not ROC". 9 of the 11 pinned behaviour that had changed on
  purpose: a Run gate, an explicit negative class, a refused meta-analysis, rows moved to another
  table. The other two were real: a checkbox title starting with "Show", and a stale
  `@importFrom MASS ginv` that nothing called.
- **Detection signal:** reading every failure message instead of counting them.
- **Prevention rule:**
  - A refactor that changes behaviour on purpose updates the tests that pin the old behaviour in
    the same pass.
  - A failure stays in a "known" list only with a one-line diagnosis of each block, so a real
    defect cannot hide behind a count.
  - When an audit regex fires on correct code ("95% interval" read as `% i`), narrow the regex;
    do not reword the code.

---

## 2026-10-11 — enhancedROC: fixing a wrong sentence by moving it deleted a useful one

- **Failure mode:** "N of M rows were analysed" appeared beside "Nothing is computed until you
  choose a positive class". The first fix moved the "Rows Excluded" notice after every early
  return. That also removed it from runs refused for too few rows, which is where knowing how many
  rows were dropped matters most.
- **Detection signal:** two existing validation tests ("2 rows had a missing outcome", 18 of 20
  rows) failed after the move. Both runs end with an ERROR, not with the unset-class INFO.
- **Prevention rule:** when a message is false on one path, fix the words before moving the
  message. List every early return the move would skip, and ask whether the message helps there.
  Here the fix was "can be analysed", with the notice kept where it was.

---

## 2026-10-11 — enhancedROC: hiding table notes by default also hid why a cell was blank

- **Failure mode:** the opt-in table-notes pass (`.applyTableNotesOption`, notes off by default) strips every cell
  footnote. That includes the one `.blankCells()` attaches to say why a statistic is not shown, so a McClish pAUC
  cell came out empty with no word anywhere on the page. The "computed, never defaulted" rule allows a blank cell
  only together with the reason.
- **Detection signal:** `/review-function` reproduction: partial range 0.9-1.0 with extreme controls gave a blank
  normalized pAUC; the explanation appeared only with Table notes ticked.
- **Prevention rule:** a display-wide switch that hides notes must exempt the notes another rule requires.
  Before adding one, list every rule-mandated note (blank-cell reason, seed) and test each with the switch off.

---

## 2026-10-11 — enhancedROC: one seed per run made every resampled number depend on what ran before it

- **Failure mode:** `.run()` called `withr::local_seed(seed)` once, and every bootstrap CI, band, comparison
  test and validation loop drew from that one stream in turn. A predictor's bootstrap CI changed with the order
  of the predictors (imaging_score 0.7810-0.8718 listed second, 0.7794-0.8714 alone), and a Venkatraman p with
  Bootstrap CIs on or off. The note "Random seed: 123" printed beside each of them reproduced neither. The same
  pass found pROC's permutation p passed through raw: p = 0 with 200 permutations, shown as "p < 0.001".
- **Detection signal:** `/check-function-full` oracle checks: re-running one predictor alone against the same
  seed did not reproduce its interval; the Venkatraman p moved when an unrelated option was toggled.
- **Prevention rule:** wrap each resampling call (not each draw, and not the whole run) in
  `withr::with_seed(seed, ...)`; test that a resampled result is identical with and without the other
  predictors/options. A Monte Carlo p is `(b + 1) / (B + 1)`, never `b / B`.

---

## 2026-10-11 — enhancedROC: a default-settings differential run called a live control unused

- **Failure mode:** the differential run showed `workloadPopulationSize` changing nothing, and the fix plan
  disabled it unless Observed prevalence was unticked. The additional-prevalence scenarios use it whatever that
  checkbox says, so the plan would have greyed out a control that still drives projected rows.
- **Detection signal:** the Codex plan review traced every reader of the option (`R/enhancedROC.b.R` workload
  rows, `R/enhancedROC-validation.R:130`) and found the second consumer.
- **Prevention rule:** NO-CHANGE in a differential run is a statement about one context, not about the option.
  Before adding `enable:`/removing an option, grep every reader of `self$options$<x>` and `options$<x>`
  (helpers included) and re-run the differential in each reader's context.

---

## 2026-10-11 — enhancedROC: two agents built the same option at once

- **Failure mode:** a Claude session and a Codex session implemented the table-notes toggle in parallel.
  Each added a `showTableNotes` option and checkbox, which left a duplicate option in `.a.yaml` and a
  duplicate control in `.u.yaml` (a stuck skeleton in jamovi). The Codex session's search-replace also
  rewrote the inside of the Claude helper. `ListAgents` reported no peers: it lists Claude sessions only.
- **Detection signal:** the `.a.yaml` and `.u.yaml` were reported as "changed on disk" right after `prepare()`.
  `.b.R`, `.r.yaml` and six test files had mtimes under a minute old, and `ps` showed Codex app-server processes.
- **Prevention rule:** an empty `ListAgents` does not mean no peer. Before a batch of edits, also check
  `stat -f %Sm` on the analysis files. After each `prepare()`, grep for duplicate option names.

---

## 2026-10-11 — enhancedROC: the code moved while the audit was being adjudicated

- **Failure mode:** an independent audit tested commit `d6d3c71d6`; while its findings were still being
  adjudicated, commit `9fc5a9b48` changed `R/enhancedROC.b.R`. Adjudicators reproducing findings on the working
  tree would have "refuted" defects that were real in the audited version.
- **Detection signal:** the md5 of `R/enhancedROC.b.R` no longer matched the hash recorded in the report header.
- **Prevention rule:** record the audited commit and file hashes, and adjudicate against an exact copy of that
  version (`git show <commit>:R/...`); report each finding's status on the new HEAD separately.

---

## 2026-10-11 — kappaSizePower: notes written from abstracts named the wrong test and checked the wrong cells

- **Failure mode:** with the method papers paywalled, the 2026-10-09 notes on the test behind the N
  were written from abstracts and our own simulations.
  - **The 3+-rater warning was blamed on the wrong cause for 3-5 categories.** It blamed "a
    chi-square over all agreement patterns". But those cells are already pooled (Altaye, Donner &
    Eliasziw p.2482), and the measured size inflation came from plugging in the raw rating
    proportions instead of the paper's ML re-estimate at κ0 (p.2483).
  - **The likelihood-ratio test was named instead of the papers' own test.** The papers' own
    1-df test is the goodness-of-fit chi-square on all-agree cells plus one pooled disagreement
    cell.
  - **The binary rater model was credited to kappaSize, not its authors.** It is the published
    Altaye, Donner & Klar eq. (4) model.
  - **The binary 3+-rater sparse-cell notice judged the wrong cells.** It used the unpooled
    "exactly k of n" cells that the published test does not use (6 raters with a 5% finding was
    flagged at 0.0003, while its pooled cells are all at least 6.3).
- **Detection signal:** the full texts. Two independent readers per paper, reproduction of every
  published sample size (66, 66/40 and Table IV), three judges per claim, and the decisive pages
  re-read in session.
- **Prevention rule:**
  - Do not put a statement about what a published method does into a user-facing string on the
    strength of its abstract. Mark it as pending in the report until the full text is read.
  - A guard that protects an approximation must check the quantities the approximation actually
    uses: here, the cells of the test the N is sized for.

---

## 2026-10-10 — psychopdaROC: align power with its null hypothesis and repair reruns

- Power and required sample size now test each marker's AUC against 0.5 regardless
  of how many markers are selected. Adding a duplicate marker with legacy ROC
  correlation 0.99 previously changed a balanced 20-observation example from 12.1%
  power / N=250 to 99.98% / N=6, although the displayed target remained AUC 0.6.
  The legacy `correlationROCs` argument remains accepted but is hidden and ignored.
  UI labels, generated help, and the method note now describe the single-AUC
  approximation. Paired ROC power is a different hypothesis and is not implemented
  here; see [pROC's power documentation](https://search.r-project.org/CRAN/refmans/pROC/html/power.roc.test.html).
- PPV/NPV notes and prevalence-plot annotations identify a user-specified target
  prevalence separately from observed sample prevalence.
- Patient summaries treat blank outcomes consistently with missing outcomes,
  while still rejecting conflicting observed levels for the same patient.
- Exported R syntax requests execution even after jamovi releases its dataset.
  The Run action invalidates saved result images, and hidden ROC plots do not fit
  smoothing overlays.
- Regression coverage includes numerical integration of normal rejection tails,
  marker/correlation invariance, prevalence labels after reruns, patient outcome
  coding, syntax replay, and saved-image invalidation. These focused checks do not
  establish desktop jamovi acceptance or simulation-based power calibration.

## 2026-10-10 — external jYS audit: valid schemas and passing tests can miss wrong results

### Metrics, saved rows and cached plots need different evidence

- **Failure mode (reported externally):** the jYS 1.1.5 audit (`2026-10-03 jYS.md`) found
  class indices compared with 0/1 targets, Brier loss labelled as accuracy, predictions mapped by
  position after filtering, and incomplete `clearWith` lists leaving plots/Output columns stale.
  It also raised survival design/subject-weighting issues and destructive UI dependencies.
- **Detection signal:** the audit has 35 headings (1 HIGH, 14 MEDIUM, 18 LOW, 2 INFO).
  `MODIFICATIONS_REPORT_EN.md` (2026-10-10) reports fixes for the 15 HIGH/MEDIUM findings plus
  an array persistence/export issue and 186 passing tests. The external code/tests were not
  supplied or executed here; those claims do not close the remaining 20 audit headings.
- **Prevention rule:** check exact class/metric and row-ID/value fixtures, A → B cache transitions
  against fresh B, RNG scope before selection, training-fold isolation, survival design/estimand
  agreement and separate restoration/native-export paths. `check_clearwith` checks names only;
  `check_bare_set_seed` does not establish timing; renderer scans do not certify desktop export.
  Target-specific test recipes and known coverage gaps are in
  `vignettes/jamovi_external_audit_learning_guide.md`; review guide §31 links all 35 findings.
- **Teaching changes:** backend/results/plots/UI guides, create/review/validate commands, and
  library-audit/audit-module/release-review skills now carry these checks. External learn mode
  separates reports, remedies, primary API facts and local execution; it does not import jYS's
  no-build/punctuation/catalog policies, automatic clinical level guesses or `.savePart` override.
  This was a documentation/skill pass, not analysis remediation or release verification.

---

## 2026-10-09 — kappaSizePower: parity with the wrapped package hid a numerically broken engine

- **Failure mode:** the module displayed kappaSize's N, and its tests asserted parity with kappaSize.
  `PowerBinary` evaluates its cells as expanded polynomials in the first-typed proportion. With 5-6
  raters and a finding at or below 0.1% typed common-category first, a cell cancelled to exactly 0. Every
  pane then read "0 subjects" where 181,129 were needed, or the engine's `print()` threw an R error. Its
  noncentrality is a bisection stopped at a CDF error of 1e-5, so N also drifted by up to ~1e-4 relative:
  one subject near an integer, 511 at N = 5.5 million.
- **Detection signal:** an oracle built without kappaSize (normal-tail lambda; cells by enumerating every
  rating pattern, or through `lbeta`) over 900 designs. A sweep of every 3-5-decimal prevalence in both
  entry orders found 38 of 9,800 designs failing, all common-first and none rare-first.
- **Prevention rule:** parity with the package you wrap is EXEC-WIRE, not validation. Validate displayed
  numbers against an independent oracle. Probe every input whose order "does not matter" in both orders,
  at its extremes. When the module already holds a numerically stable closed form (`kappaSizeGofCells`),
  compute the displayed number from it.

---

## 2026-10-09 — kappaSizePower: a sample size for a test the output never named

- **Failure mode:** kappaSize sizes every design with a 1-df noncentral chi-square, and the Notes called
  it "the goodness-of-fit approach".
  - With three or more raters, the goodness-of-fit chi-square over all agreement patterns read on 1 df
    rejected a true kappa0 10-65% of the time at a nominal 5%. Read on its own df, it had 51-69% power at
    the shown N.
  - The N fits a 1-df likelihood-ratio test of kappa: nominal size, power 0.78-0.84.
  - For binary designs with 3+ raters the N also depends on kappaSize's rater-dependence model. At the
    same kappa a beta-binomial model needs 0.89-12.5x fewer or more subjects, and nothing said so (VAL-08).
- **Detection signal:** simulation under the engine's own model, with three tests pre-registered before
  any run: the reading the label invites, the same statistic on its Pearson df, and a likelihood-ratio
  test. Then a 160-design comparison of the two dependence models.
- **Prevention rule:** when a power formula assumes a particular test or model, name it where the number
  is printed. Simulate the naive reading the label invites, not only the intended one.

---

## 2026-10-09 — kappaSizePower validation: three harness mistakes caught before they were reported

- **Failure mode:**
  - An adjudication likelihood-ratio test reported a "size" of 0.82-0.92. BFGS on logit(kappa) stepped
    to kappa ~ 1e-22, where `lgamma(theta + x) - lgamma(theta)` at theta ~ 1e21 is noise.
  - The round-N fixture (`1e+05`) solved kappa1 against kappaSize's own N. Once the module computed N
    exactly, the design landed on 99,999, and the check would have passed without ever printing a round
    number.
  - The report first called the binary model dependence "conservative, up to 57%" from two designs.
    160 designs gave 0.89-12.5x, in both directions.
- **Detection signal:**
  - A valid 1-df test cannot reject a true null 82% of the time; a single-start replicate loop gave 0.08.
  - A smoke run after the fix showed N = 99,999.
  - The grid was widened before the disclosure sentence was written.
- **Prevention rule:**
  - Check a simulation's null distribution (mean statistic near its df) before believing an
    adjudication, and box nuisance parameters away from numerically degenerate regions.
  - Build boundary fixtures from the oracle, and assert the precondition (the shown N is the boundary
    value) before asserting behaviour.
  - Never state the direction of an effect from two designs.

---

## 2026-10-09 — enhancedROC / psychopdaROC: the positive class came from level order

- **Failure mode:** `positiveClass` was a Level option without `allowNone`, so jamovi's LevelSelector
  pre-selected `levels[0]` - for 0/1, Healthy/Disease, Benign/Malignant that is the NEGATIVE group - and
  the whole analysis ran reversed (AUC 1 - AUC; sensitivity, PPV and every cut-point describing the wrong
  group) with nothing on screen saying so. From R the same NULL meant level 2 (enhancedROC) or the last
  level (psychopdaROC), so the GUI and the R API disagreed.
- **Detection signal:** reading the client's LevelSelector `update()` (`setValue(levels[defaultLevelIndex])`,
  index 0) and checking the level order of every bundled dataset during `/validate-function`.
- **Prevention rule:** a Level option that names the event or positive class gets `allowNone: true`; when it
  is NULL the analysis waits (INFO notice + the Outcome coding table) instead of choosing. Only a numeric
  0/1 outcome defaults (1 = positive). When touching a coder, grep `levels(...)[2]`, `available_levels[2]`
  and `lv[length(lv)]`.

---

## 2026-10-09 — enhancedROC: ROC paths integrated and drawn in pROC's point order

- **Failure mode:** pROC stores `$sensitivities` in increasing-threshold order, so inside a vertical run of
  tied scores TPR descends. The CROC trapezoid (sorted by FPR only) and `geom_line()` (which sorts by x
  only) both used that order: a wrong CROC AUC and zig-zag ROC lines.
- **Detection signal:** an exact piecewise-linear CROC integral as the oracle, and a path-drop count (TPR
  must never fall along an ordered path).
- **Prevention rule:** order every ROC path by (FPR, TPR) before integrating or drawing; integrate along the
  segments exactly. Twelve other analyses still draw pROC order (TODO.md).

---

## 2026-10-09 — enhancedROC: a fix plan that added a second option for one fact

- **Failure mode:** the plan added `calibrationScale` while `predictionScale` already declared "score or
  probability of the positive class" (two options that could contradict); it said "leave the cell NULL"
  for a blank cell (NULL renders "."); and its Youden tie-break (higher sensitivity) was not invariant to
  relabelling the classes.
- **Detection signal:** an independent Codex review of the written plan, before any code was changed.
- **Prevention rule:** grep the `.a.yaml` for an option that records the same fact before adding one; a blank
  cell is `""` + footnote; a tie-break must give the same answer after relabelling the classes and flipping
  Direction (enhancedROC: closest to (0,1), then the smallest cutoff).

---

## 2026-10-09 — enhancedROC: pROC's Venkatraman test ignores each curve's direction

- **Failure mode:** `pROC::roc.test(method = "venkatraman")` ranks the raw predictor and only WARNS when the
  two curves have different directions. jamovi shows no R warnings, so under Direction = auto two markers
  with the same displayed curve were reported "Significantly different".
- **Detection signal:** the statistics lens of an adversarial review, reproduced with mixed directions.
- **Prevention rule:** when a third-party test takes objects that carry a direction (or levels), check that it
  honours them; never rely on a package warning reaching the user.

---

## 2026-10-09 — enhancedROC: citations that did not support the sentence printed

- **Failure mode:** "ties counted as one half (Mann & Whitney 1947)" (the half-credit is Hanley & McNeil
  1982), an under-coverage direction attributed to Feng et al. 2017, "under-fitting (Van Calster 2019)", "the
  Youden cut-off counts a missed case and a false alarm as equally costly" (it weighs the error RATES
  equally), and "optimal achievable performance" for the convex hull.
- **Detection signal:** `cite()` rows in `development-scripts/validate_enhancedROC.R` that grade each printed
  sentence against its source, re-run after the wording changed.
- **Prevention rule:** every citation in user-visible text gets a graded row; re-grade whenever the sentence
  changes, and grade the sentence, not just the reference.

---

## 2026-10-09 — psychopdaROC: a Level option bound to a Variables option

- **Failure mode:** `refVar` (IDI/NRI reference) was `type: Level, variable: (dependentVars)`. A LevelSelector
  lists the levels of ONE variable, so it showed nothing and the reference could never be chosen in jamovi,
  while a note told users to choose it.
- **Detection signal:** the psychopdaROC lens of the adversarial review.
- **Prevention rule:** a Level's `variable:` must name a single Variable option. To pick "one of the selected
  variables", use a Variable option of its own (now "Reference Test for IDI/NRI").

---

## 2026-10-08 — sequentialtests: a ponytail ceiling that ordinary vocabulary reached

- **Failure mode:** the flow diagram's `ponytail:` comment said a single word "much longer than ~15
  characters" would overflow its box, to be fixed "if that shows up". "Immunohistochemistry" (20) is
  an everyday test name for this module's users, and it ran out of the box and across the arrow.
- **Detection signal:** rendering the diagram with real pathology test names instead of the defaults
  and the teaching examples, which are all short.
- **Prevention rule:** test a label-fit limit against the users' real vocabulary (IHC, assay and
  imaging names) before parking it as a ceiling. A ceiling that a common input reaches is a bug.

---

## 2026-10-08 — sequentialtests: the sentences stopped saying 100.0%, the tables kept saying it

- **Failure mode:** an earlier pass made every sentence print an interior proportion as "99.95%" or
  ">99.99%", never "100.0%", and pinned it with a test. The tables, where the numbers are actually read,
  were left alone. The jamovi client prints a `pc` column as `(100 * x).toFixed(n - 2)` (one decimal at
  the default number format) and no column option overrides it, so the COVID and HIV teaching examples'
  combined specificity 0.9995 read "100.0 %" in the summary table, as did both of HIV's single-test NPVs
  and every NPV cell at prevalence 0.1%. Separately, the formulas panel printed "0.01 × 0.01 = 1e-04".
- **Detection signal:** reading the client formatter (`client/dist/assets/quill-*.js` in jamovi.app: the
  `pc` branch skips the significant-figure logic and calls `toFixed(dp - 2)`), then counting cells with
  `sprintf("%.1f", 100 * x) %in% c("100.0", "0.0")` across the presets. R's `print(table)` shows
  `99.99000` and hides the problem. The notation turned up in a text sweep that grepped `[0-9]e[-+]0`.
- **Prevention rule:** a display rule for a number applies to every sink that shows it: sentences, plot
  labels and table cells. Table cells are formatted by the client, so check them against the client's
  formatter, never against `print()` in R. A `pc` cell that can round to an endpoint gets a footnote with
  its value. Numbers in teaching text use `format(..., scientific = FALSE)`.

---

## 2026-10-08 — sequentialtests: a test-order warning about a quantity order cannot change

- **Failure mode:** the serial-positive WARNING said that putting the less specific test second "may
  not improve specificity as much as expected". Both serial rules (both-positive, either-positive) are
  symmetric in the two tests, so order changes no combined Se, Sp, PPV or NPV. It changes only how many
  second tests are performed, and the warning fired on the order that needs FEWER of them (98 vs 365
  per 1000). Three smaller defects of the same kind: "rules out 100 of every 100" for Sp .9995,
  "PPV = 1" for .9999999 in the formulas panel, and "Among 0 expected people" for 0.1. While fixing
  them, a regex that rewrote every `base::format(x, digits = 4)` into the new `.formatProb()` also
  rewrote the call inside `.formatProb()`'s own body, making it infinitely recursive. Separately,
  `development-scripts/audit_sequentialtests.R` crashed on the fixed code: a `regmatches()` note is
  `character(0)` once the quoted defect is gone, so the audit could only finish while the bug existed.
- **Detection signal:** an order-swap metamorphic check (swap the two tests, compare every combined
  figure and every notice title) in the independent review. The recursion showed up in a
  `grep -A3 "\.formatProb = function"` after the bulk rewrite. The audit crash came from the first
  re-run after the fixes.
- **Prevention rule:** before a notice compares two inputs, check that the quantity it talks about
  actually depends on that comparison. A heuristic copied from teaching ("screen first, confirm
  second") is a cost convention, not an accuracy property. Any number turned into words ("N of every
  100", "= 1", "0 people") goes through a formatter that cannot print a boundary for an interior value.
  After a regex rewrite of call sites, grep the definition of the function you introduced. In audit
  helpers, collapse free-text notes with `paste(note, collapse = " ")` so a PASS row cannot crash.

---

## 2026-10-08 — sequentialtests: schematic plots kept their axes, and the audit misread the catalog

- **Failure mode:** the flow diagram and population-flow plot blanked `axis.text` and `panel.grid`,
  but jamovi's themes set the CHILD elements explicitly (`axis.text.x/.y` and `axis.line` in
  "default", `panel.grid.major/.minor` in "minimal"), so both schematics showed coordinate axes or a
  grid. Separately, the `/check-function-full` audit reported the 13 `.()` msgids containing `\n` as
  "never extracted to the catalog". They were extracted and translated: the audit's `grep -F` had a
  doubled backslash inside single quotes and matched nothing. The audit also claimed two decimals
  always separate an imperfect value from 100%, true for combined sensitivity/specificity and false
  for PPV/NPV at prevalence 0.999.
- **Detection signal:** rendering every plot to PNG under `jmvcore:::getGlobalTheme(<name>, "jmv")`
  and looking at it. The tests passed `ggplot2::theme_bw()`, which sets no child elements. The
  catalog claim fell apart when the before/after `tr.po` diff listed old Turkish for each `\n`
  msgid. The PPV bound was found by the Codex review of the fix plan.
- **Prevention rule:** blank the child theme elements by name on any non-data plot, and render
  under all four jamovi themes (default, hadley, minimal, iheartspss) before calling a plot fixed.
  Test a theme fix with a ggtheme that sets the children explicitly, never `theme_bw()`. Before
  reporting "absent from the catalog", parse the `.po` rather than grep it. When you claim a bound
  ("never within 1e-4 of 1"), check it against every quantity that goes through the helper, not
  just the first one.

---

## 2026-10-08 — decisioncalculator: in-house intervals were written only where epiR had a row of the same name

- **Failure mode:** all five rows of `epirTable_number` (LR+, LR-, DOR, Youden's index, NNDx) are
  computed in the analysis, but they were copied into epiR's result frame and written only for rows
  epiR also returned. An epiR error, or a future epiR that renames a statistic, blanked intervals the
  code already had, and the notice said "the two interval tables are left blank". Latent: epiR
  2.0.96 returns every statistic, even for degenerate tables.
- **Detection signal:** a `TODO (cleanup)` left by `/review-function`, confirmed by mocking
  `epiR::epi.tests` to fail (`local_mocked_bindings(.package = "epiR")`). All five rows came up blank.
- **Prevention rule:** never gate a value you compute yourself on a third-party result containing a
  row or column of the same name. Write your own values on their own path, and keep only the rows
  the package really supplies inside its `tryCatch`. Test the package-failure path with a mock, not
  by reasoning about it.

---

## 2026-10-07 — decisioncalculator: a format fix patched one notice of three, and "the GUI sends int32" did not hold

- **Failure mode:** the earlier `base::format(scientific = FALSE)` fix covered only the inversion
  notice, under a test named "counts in notices are never printed in scientific notation". The
  sparse-group notice still printed "1e+05" from the R wrapper. The cut-off cohort notice printed
  "100/1e+05" even from integer (GUI) input, because `vapply(..., numeric(1))` had already made the
  counts doubles, and `paste0()` formats a round double the same way `jmvcore::format()` does.
- **Detection signal:** `/release-review-function` read every count that reaches a notice and probed
  a "per 100,000 screened" table with integer literals.
- **Prevention rules:**
  - When fixing a formatting defect, grep every site in the file that prints a count, and make the
    test cover each one. A test name that says "never" must exercise more than one site.
  - Integer input does not protect a derived value: `vapply(numeric(1))`, `as.numeric()` and
    double arithmetic all produce doubles.

---

## 2026-10-07 — decisioncalculator: a never-positive test got a likelihood ratio from the group sizes

- **Failure mode:** when a test-result row is all zero, the likelihood ratio of the result the test
  never gave is 0/0. The all-cells 0.5 correction turned it into (n0 + 1) / (n1 + 1), a function of
  the group sizes alone. At TP 0, FP 0, FN 10, TN 100 the Measures table showed LR+ 9.18 and DOR 9.57.
  The nomogram was drawn, and its panel said a positive result "raises the probability from 9.1% to
  47.9%". Youden's J for that table is 0. In the never-negative mirror, the LR- got the same artifact,
  and the nomogram notice told the user to "Check the test coding".
- **Detection signal:** `/review-function` probed a never-positive table with UNEQUAL groups. Every
  earlier degenerate fixture (validation D7/D10, the audit script) used n1 == n0. There the artifact
  is exactly 1, which reads as the correct "uninformative" answer, so 1,696 passing expectations never
  saw it. `decision` was not affected (it refuses a one-level test), and `cotest` and
  `screeningcalculator` were not applicable (their sensitivity and specificity inputs are bounded to
  0.01-0.99). A subagent checked all three by running them.
- **Near miss in the fix:** `format(n, scientific = FALSE)` inside the R6 class still printed "1e+05".
  The umbrella NAMESPACE has `import(jmvcore)`, so a bare `format()` there is `jmvcore::format`.
  The memory note said the package imported only selected jmvcore functions; it has been corrected.
- **Prevention rules:**
  - Build degenerate fixtures with unequal margins (n1 != n0). A symmetric fixture can turn an
    artifact into the right-looking answer.
  - A ratio whose numerator and denominator are both zero is not estimable, before any continuity
    correction. Report it blank and footnoted, and never draw it on a nomogram.
  - In package code, write `base::format()`.

---

## 2026-10-07 — decisioncalculator: a format branch chosen on the raw value, a duplicated column, an ungraded guard

- **Failure modes:**
  - `nomogrammer()`'s `p2percent()` chose its decimal branch on the raw p (`p >= 0.995`) but printed
    `signif(p, 3)` at whole percents. So p in (0.9945, 0.995) printed "Post(+) = 100%" beside a
    panel reading 99.5% (decisioncalculator 90/10/0/80). cotest, decision and screeningcalculator
    share the helper.
  - The Measures table's "post-test reference-negative probability" was the NPV again, and its
    footnote said so. Meanwhile P(reference-positive | negative test), the nomogram's Post(-), was
    in no main table.
  - An inverted 2x2 (sens + spec < 1) raised a notice only when the nomogram was switched on.
- **Detection signal:** `/check-function-full` rendered the nomogram for a zero-cell table and read
  the subtitle against the panel. It also printed PPV, NPV and the two post-test columns side by
  side for three tables.
- **Near miss:** the first fix for the inversion warned on the point estimate J < 0. That fires on
  about half of correctly coded, uninformative tests, the trap the decisioncombine guard fell into
  on 2026-09-29. Codex's review flagged a different defect (a sign disagreement between raw and
  corrected counts). The saved guard rule caught this one before the run. The shipped guard is
  graded: STRONG only when the Agresti-Caffo interval lies wholly below 0, INFO otherwise.
  Exact null enumeration gives a STRONG rate of 0.03-2.8% across designs.
- **Prevention rules:**
  - Choose a formatting branch on the value as it will be rounded, not on the raw value. Test the
    boundary with adjacent doubles, not only with round numbers.
  - A column whose footnote says "identical to X" is a duplicate. Remove it, or replace it with the
    quantity the reader actually needs.
  - Before writing any threshold notice on an estimate, re-read the guard rule (sampling-error gate)
    and enumerate the null.

---

## 2026-10-07 — jamovi sends whole numbers as int32; decisioncalculator crashed from ~430 subjects

- **Failure mode:** the jamovi 28.3 client encodes any `Number.isInteger(value)` option as
  `AnalysisOption.i` (int32), and `jmvcore::parseOptionPB()` plus `OptionNumber` hand R an
  `integer`. decisioncalculator's MCC multiplied the four margins in integer arithmetic, which
  overflows 2^31 - 1 once N exceeds about 430 (balanced). `.run()` then aborted with "missing value
  where TRUE/FALSE needed", so a 500-case validation study (180/20/30/270) gave no result in
  jamovi. The defect dated from 2025-08-13. The same audit found that a numeric `NA` table cell
  reaches jamovi as a double NaN, printed "NaN", under notes promising a blank cell.
- **Detection signal:** the earlier validation called the R wrapper with double literals, so it
  never saw an integer. The independent review (`development-scripts/audit_decisioncalculator.R`,
  D07/D08) replayed jamovi's own option message through `Options$fromProtoBuf()` using the
  RProtoBuf bundled in jamovi.app. It also read the client bundle to see how a cell is rendered.
- **Prevention rules:**
  - Treat every `type: Number` option as possibly integer, in the GUI as well as from `table()`.
    Take products of counts in double at the product (`as.numeric(a) * b`), and keep display
    counts integer.
  - A cell with no value is `""` plus a footnote: the only blank cell, and `$asDF` reads it back
    as `NA`. Never claim "left blank" for an `NA` cell.
  - Test an analysis's int32 path with `D08` from that script, not only the R wrapper.

---

## 2026-10-06 — An emptied table kept its old row names; timeupdatedsurvival never showed a result

- **Failure mode:** jmvcore's `Table$deleteRows()` resets the keys, the cells and the row count,
  but not the private row names. Only `addRow()` rebuilds them. A table that held rows and is
  left empty (an early return, a section switched off) keeps phantom names. `$asDF` then fails
  with "invalid 'row.names' length", and `fromProtoBuf()` fails with "subscript out of bounds"
  when the emptying happens in `.init()`. 269 direct calls in 70 files were exposed; only
  agreement and pathsampling had a workaround, and their two copies differed.
  - The sweep's guard test also found `timeupdatedsurvival` calling `deleteRows(rowNo = 1)`.
    `deleteRows()` takes no arguments, so clearing the `rows: 1` placeholder threw before any
    table was filled. Every fitted model showed only an error footnote.
  - Behind that crash sat a second defect. The analysis kept its fit in a private field named
    `.results`, which is jmvcore Analysis's own field for the results tree, so
    `private$.results <- results` replaced the tree with a plain list. Fixing the first crash
    alone would have made the analysis fail harder.
- **Detection signal:** reviewing the two private-field writes in agreement and pathsampling
  after the cotest security audit, then reproducing on a bare jmvcore Table (0 rows, 0 keys,
  2 names). The `.results` clobber surfaced as "attempt to apply non-function" blamed on a method
  that exists; injecting a log line into the swallowing handler and checking
  `class(a$results)` after `a$run()` (a `list`) found it.
- **Prevention rules:**
  - Empty a table with `.deleteTableRows(table)` (`R/utils.R`), never `table$deleteRows()`.
    `test-utils-delete-table-rows.R` fails on any direct call in `R/` (parsed, so comments do
    not count). An upstream issue draft is in
    `development-ideas/jmvcore-issue-deleteRows-rowNames.md`.
  - Never name an analysis private field after a jmvcore Analysis field: check
    `names(jmvcore::Analysis$private_fields)` first. Guarded by
    `test-timeupdatedsurvival-regressions.R` and, after decisiongraph was fixed on 2026-10-07
    (its `.retrieveState()` NULLed the whole tree at the start of every run),
    `test-decisiongraph-regressions.R`. Still unreviewed: 19 writes to other jmvcore private
    members in 10 analyses (`private$.data` 14, `.status` in jrecode, `.info` in venn).
  - When fixing a crash, re-run the analysis to the end: code the crash used to block may be
    broken too.

---

## 2026-10-06 — cotest: a notice promised a blank row that jamovi prints as "NaN"

- **Failure mode:** when the dependence makes a result combination impossible in both disease
  groups, the row's three numeric cells hold `NA_real_`. jmvcore's `Cell$asProtoBuf()` sends
  that as a double, because `inherits(NA_real_, "numeric")` is checked before `is.na()`, and
  jamovi's cell formatter begins `if (isNaN(it)) return "NaN"`. The notice said "That row is
  left blank". The user saw three bare "NaN" cells with no footnote, under a notice describing
  something else. Rows forced to exactly 0 or 1 already carried a "Not an estimate" footnote;
  the impossible row was the one structural case without one.
- **Detection signal:** `/release-review-function cotest` ran an independent oracle that builds
  the joint table and applies Bayes per cell directly. A mismatch on a structurally empty row led
  to reading how the row is serialised and drawn: jmvcore `Cell$asProtoBuf()`, then the 28.3
  `resultsview`/`quill` bundles. testthat sees only `asDF`, where the value is a plain `NA`.
- **Prevention rule:** describe a missing table cell by what jamovi draws, not by the R value.
  A numeric `NA` prints "NaN" and a `NULL` prints "." (from the 28.3 client code). Put the
  explanation on the cell as a footnote. Guarded by "an impossible combination is footnoted on
  its row; the notice does not promise a blank" in `test-cotest-release-review.R`.

---

## 2026-10-06 — cotest, sequentialtests: the GUI silently replaced an out-of-range entry

- **Failure mode:** both `events.js` files clamped every numeric box to its `.a.yaml` bounds on
  change. A clinician who typed `80` for an 80% sensitivity got 0.99, and `10` for a 10%
  prevalence got 0.999. The analysis ran on those values with no message. Left alone, jmvcore
  rejects the same entry with "test1_sens must be between 0.01 and 0.99 (is 80)", because the
  jamovi client does not enforce an option's `min`/`max` (its bundle checks only enumerated
  values). The clamp turned an informative error into a silent wrong answer.
- **Detection signal:** `/review-function cotest` read `cotest.events.js` next to the `.a.yaml`
  bounds and called `cotest(test1_sens = 80)` from R to see what jmvcore does without the clamp.
  testthat cannot reach the JS, so 506 passing tests said nothing about it.
- **Prevention rule:** never clamp, round or rewrite a user's typed value in `events.js`. Let
  jmvcore's range check reject it. A JS handler may write into controls only on an explicit user
  action whose effect is visible, such as choosing a worked example. Guarded by "an out-of-range
  entry is rejected, never silently clamped in the GUI" in `test-cotest.R` and
  `test-sequentialtests-release-review.R`.

---

## 2026-10-05 — cotest: a notice claimed a provenance the code could not know

- **Failure mode:** when a worked example overrode `indep`, the notice said it had replaced
  "values you supplied". A plain `cotest(preset = "psa_dre")` leaves `indep` at its default, so
  that sentence was false. The same pass found two smaller defects. `asSource()` exported a test
  name containing `"` or `\` as unparseable R, because jmvcore does not escape String options.
  The degenerate-LR notices and the joint-probability lines also said "Test 1"/"Test 2" after
  the user had named the tests.
- **Detection signal:** `/check-function-full cotest`. A differential run of each preset with no
  overrides gave the false notice, and `asSource()` was probed with a quote in a free-text option.
- **Prevention rules:**
  - A message may assert only what the code can observe. A value equal to its default may be
    the user's choice or untouched, so word it as either.
  - Every free-text `String` option needs a `.sourcifyOption()` override with
    `encodeString()`, as decisioncompare and cotest now have.

---

## 2026-10-05 — cotest: a fix tested only from R syntax warned on every worked example in the GUI

- **Failure mode:** the IR-16 fix warns when a user's typed test name labels a worked example's
  numbers. It counted any non-blank name box as "typed". But `cotest.events.js` writes the
  example's OWN names ("HPV", "Pap cytology") into those boxes when an example is selected. So in
  jamovi every worked example warned that "the numbers do not describe those tests". The
  regression test called `cotest(preset = "hpv_pap", test1_name = "Ki67")`, which is a state the
  GUI never sends for an untouched example, and it passed.
- **Detection signal:** `/check-function cotest --profile release` read the events.js preset
  writer next to the backend check, then reproduced the GUI's option state from R:
  `preset = "hpv_pap", test1_name = "HPV", test2_name = "Pap cytology"`.
- **Prevention rule:** when an analysis has an `events.js` that writes into option boxes, a test
  of any backend logic that reads those options must also run with the values events.js writes.
  testthat's defaults are not the GUI's state. Fixed per slot, case-insensitively, and in a
  translated session also against the English name the GUI writes.

---

## 2026-10-05 — cotest: a fix pass that re-tested only what it had flagged

- **Failure mode:** the morning validation of cotest flagged nine text defects, and the fix pass
  repaired them. Its re-run tested only those sentences. The fix pass itself introduced two new
  defects: the LR-band wording in the table note no longer matched the panel, and an unsourced
  "a sensitivity below 0.5 often means the values were swapped" note. It also left
  other false sentences untouched:
  - "independence moves the answer more than any other";
  - "Independence is the optimistic assumption";
  - prevalence notices claiming the result is "driven mainly by the prevalence";
  - "close to the chance diagonal" for an inverted test;
  - "Both tests were applied in parallel".
- **Detection signal:** an independent reviewer agent with no access to the validation report,
  script, tests or CHANGELOG audited the code cold. Every claim it made was re-executed before
  filing, and all 15 it could execute were confirmed.
- **Prevention rules:**
  - After rewording generated text, re-test every displayed sentence, not only the flagged ones.
    In particular, drive each notice into the case where its claim would be false (a strong pair
    at extreme prevalence, a test below the chance diagonal).
  - For a scientific-correctness pass, have hypotheses generated by a reviewer who has not seen
    the previous findings. The author of a fix is not an independent checker of it.
  - Two texts that describe the same convention (LR bands) must be generated from one source or
    tested for agreement.

---

## 2026-10-05 — library-audit test pinned a string instead of the defect

- **Failure mode:** `test-meddecide-library-audit.R` guarded the 2026-07-13 finding (a
  translatable fragment glued to `e$message`) by requiring the exact fixed string
  `.fmt(.("Error in plot: {msg}")` in `R/nogoldstandard.b.R`. The nogoldstandard fix pass
  deleted the dead base-graphics renderer that held it (it was reachable only without ggplot2,
  which is an Import). The test then failed although the defect could not recur there.
- **Detection signal:** one failing expectation right after a commit that removed code. The
  audit report was then read for the finding the expectation stood for.
- **Prevention rule:** an audit regression test asserts the absence of the defect pattern (here
  `.("...: ")`). It does not assert the presence of one repaired string. Check the pattern against
  the originally audited source (`git show <fix>^:file`) and a seeded copy before relying on it.

---

## 2026-10-05 — cotest: numbers right, words wrong

- **Failure mode:** every number cotest displays matched a blinded 50-digit oracle and a 2e7
  Monte Carlo, but the prose around them made false statements. The dependence essay claimed
  "100%" and "85%" directions that reverse when the dependence lies mainly in one disease group.
  Magnitude words were on post/prevalence, which cannot exceed 1/prevalence, so a rise from 92%
  to 99.9% read "minimal change". One decimal place printed 0.006% as "0.0%". A negative
  dependence truncated at its floor was described as "the largest value". The copy-ready
  sentence omitted the parallel rule's own positive arm.
- **Detection signal:** `/validate-function cotest depth=exhaustive` drove every sentence
  through every branch: null effect, structural 0/1, negative rho, prevalence at both ends. It
  also re-measured the essay's percentages over three sampling ranges instead of the one they
  were drawn from.
- **Prevention rules:**
  - Interpretive text is a reading guide, not a verdict. Label it as a rule of thumb, name its
    source, and keep the numbers in the table as the authority (user instruction, 2026-10-05).
  - Put magnitude words on a prevalence-free scale (the likelihood ratio), never on
    post/prevalence.
  - An empirical percentage in guidance text needs an artifact and the sampling range it holds
    for. Otherwise state the condition in words.
  - Any message that names a bound or a direction ("largest", "lower") is checked with a
    negative parameter.

---

## 2026-10-05 — nogoldstandard: discarded bootstrap resamples were not random

- **Failure mode:** latent-class bootstrap counted a resample as failed when a rare test
  came out constant, because poLCA dropped the column. Those are exactly the resamples where
  that test's sensitivity is 0. Dropping them pulled its interval off the boundary: 2 positives
  in 150 gave 1.5-9.0% with 18% of resamples discarded; keeping them gives 0.0-8.9%, none
  discarded.
- **Detection signal:** following up the "Some bootstrap replicates failed" notice: asking
  which resamples failed, not just how many.
- **Prevention rule:** a bootstrap failure rate is a selection mechanism. Before discarding
  failed resamples, check that failure is unrelated to the statistic. If the failures are
  boundary values of the estimator, compute them instead.

---

## 2026-10-05 — nogoldstandard fix pass: a package that removes a column without being asked

- **Failure mode:** latent class with a test that has one observed result (all negative, all
  positive, or a positive level that never occurs) stopped with "gradient function must return
  a numeric vector of length 5". poLCA drops a constant manifest variable and only prints an
  ALERT. `.runLCA` then read k-1 tests' starting values for a k-test likelihood.
- **Detection signal:** an edge-case sweep of 13 data shapes x 5 methods x bootstrap on/off,
  classifying each failure as a `reject()` message or a raw R error. Five review passes and 494
  expectations had run on this analysis; none used a constant test with latent class.
- **Prevention rules:**
  - When a third-party fitter's output is indexed by position, check that it kept every input.
    Validate before the call (here: reject a constant test) rather than realigning afterwards.
  - Any analysis with several test slots gets a constant-column probe for every method.

---

## 2026-10-05 — nogoldstandard security audit: a recorded rule applied to 4 of 369 analyses

- **Failure modes:** the syntax pane wrote `test1 = HPV DNA`, which does not parse, and a
  crafted column name would appear there as live R code. The rule ("any analysis that exports
  syntax needs a `.sourcifyOption` override", entry above at the decisioncombine VAL-03 fix)
  was applied to 4 analyses; 369 declare a Variable option (how many of those actually export
  broken syntax is unmeasured). Separately, test names reached
  table cells raw, where the client's HTML filter blanks `<LOD flag` and cuts `a<b` to `a`.
- **Detection signal:** `/security-audit-function` running `asSource()` through `parse()`, and
  probing cells with `<`-names. Formula injection was already closed and stayed closed.
- **Prevention rules:**
  - A class-level rule in CHANGELOG gets a sweep TODO the day it is written, not a fix in the
    one analysis that surfaced it (TODO.md, "syntax pane" block).
  - A user-derived label in a table cell goes through `.diagCellText()` at the sink.

---

## 2026-10-05 — nogoldstandard release review: the fix that made a rare state the default

- **Failure modes:**
  - **A selected test dropped without a word.** `allowNone` (added earlier the same day) makes
    "variable chosen, positive level unset" the state of every newly added test. The backend
    skipped such a slot. Rule methods then ran on the remaining tests: three tests became a
    two-test composite, which is the all-positive rule. Latent class rejected with "add more
    tests" although three had been added.
  - **A notice blamed the bootstrap for a blank it did not cause.** `.bootCI()` ran on the
    column that all/any-positive blank by construction. Its resamples are all 1, so every run
    with bootstrap said "Some bootstrap intervals left blank".
  - **Prior described half right.** The penalized-EM notice said Beta(2,1) adds "one
    pseudo-positive result to every test". On specificity it adds a pseudo true negative.
- **Detection signal:** `/release-review-function` probes of the partial-configuration state,
  and of each rule method with bootstrap on. The 479 existing expectations passed on all
  three defects.
- **Prevention rules:**
  - When a fix makes a state reachable by default (`allowNone`, a new `default:`, a removed
    guard), run the analysis in that exact state before calling the fix done.
  - A slot the user filled is never dropped silently. Either analyse it or name it in an INFO
    notice and wait.
  - Decide what is blank by construction before computing its interval, not after.

---

## 2026-10-05 — nogoldstandard review: a positive level the client picked, and a lesson that did not travel

- **Failure modes:**
  - **Positive level chosen by the client.** The five positive-level options had no
    `allowNone: true`. The decisioncompare pass had established the day before that the client
    then pre-selects `levels[0]`. In pathology coding that is usually the negative level
    (`neg`/`pos`, `Benign`/`Malignant`, `0`/`1`), so every test could run reversed. Latent class
    analysis is symmetric under that reversal: the healthy class would be reported as
    "high-positive", with sensitivity and specificity swapped.
  - **Prior shown and prior applied kept in sync by hand.** The prior notice printed constants
    from `.runBayesian`. The penalty itself is hard-coded in `nogoldstandard_refine()`. Two of
    the constants were never used.
  - **Bootstrap search not scaled down.** Penalized-EM replicates ran the full 4 + 2k search,
    about 2.5 min at `nboot = 1000`.
  - **Turkish 80% complete.** 59 of the analysis's strings had no Turkish, safety notices
    included.
- **Detection signal:** `/review-function`, which read the previous day's CHANGELOG entry
  against this analysis, plus `codetools::checkUsage` on the R6 methods lifted out as plain
  functions.
- **Prevention rules:**
  - When a CHANGELOG lesson names a class of defect ("every `Level` that must be chosen
    explicitly"), grep every analysis with that shape, not just the one being fixed:
    `grep -L allowNone` over the `.a.yaml` files that declare `type: Level`.
  - A notice that reports a computation's parameters reads them from where the computation
    lives, or carries a comment naming that place.
  - Bootstrap replicates warm-start from the full-sample solution, with a short search.
    Confirm by measurement that intervals do not change.

---

## 2026-10-04 — nogoldstandard deep audit: perfect agreement read as perfect accuracy, and a check that could not fail

- **Failure modes:**
  - **Boundary fit with no warning.** Three identical tests passed every estimability check. The
    analysis then reported 100% sensitivity and specificity, with a 100-100% bootstrap interval.
    The data fit perfect tests and tests that share the same errors equally well. The
    identification check targets ridges, not this boundary case.
  - **A check that could not fail.** With three tests, an interior fit reproduces every pairwise
    table exactly, so the bivariate residual is about 1e-29 whatever the dependence. Every row
    still read "Consistent with independence", which contradicted the table's own note.
  - **Wrong pair implied.** With four tests, the residual flagged C vs D when B copied A,
    because the latent classes absorb the A-B dependence.
- **Detection signal:** `/check-function-full` notice-trigger and follow-up probes on data built
  with known structure (identical tests; B copying A in 60% of cases). The 385 existing
  expectations passed on all three.
- **Prevention rules:**
  - A latent estimate at 0 or 1 always raises a notice. A zero-width percentile interval is
    blanked, never shown.
  - A diagnostic whose statistic is zero by construction reports "not assessable", not a pass.
  - Probe each assumption check with data that violates it on purpose. A check that never fires
    on violated data is not a check.

---

## 2026-10-04 — nogoldstandard release check: one variable in two slots, and a fractional count reaching `%d`

- **Failure modes:**
  - **Same variable, two slots.** The five test slots were never checked for repeats. Columns
    were then assigned by name, so the second copy stayed all-NA. `composite` aborted with
    "missing value where TRUE/FALSE needed", and `latent_class` filled a table with duplicate
    row keys.
  - **Fractional bootstrap count.** `nboot` was `type: Number`, so 150.5 was accepted and then
    aborted the run at `sprintf("%d", nboot)` in the interval note.
  - **Fixed rows built in `.run()`.** Four tables whose rows are fixed by the options were built
    with `addRow()` in `.run()`. The gate's detector misses computed rowKeys, so it reported 0.
- **Detection signal:** adversarial runtime probes (duplicate slot, special-character names,
  fractional `nboot`) during `/check-function --profile release`. The full suite of 381
  expectations passed on the defective code.
- **Prevention rules:**
  - Any analysis with several single-variable slots rejects a variable that is used twice.
  - A count that reaches `%d`, `seq_len()` or `matrix(nrow =)` is `type: Integer`, never `Number`.
  - A zero from `check_init_row_structure` is not proof. Read the `addRow()` sites yourself.

---

## 2026-10-04 — decisioncompare release check, second pass: an "explicit" level that the client chose, and strings the catalog never saw

- **Failure modes:**
  - **Levels that were not explicit.** The explicit-mapping contract said no level is ever
    inferred. Yet without `allowNone: true` the jamovi client pre-selects `levels[0]` in every
    `LevelSelector`, so positive and negative started identical and a quick fix could leave an
    inverted mapping.
  - **Strings the catalog never saw.** `jmvcore::.(` followed by a line break, with the literal
    on the next line, is invisible to the catalog extractor. Three notes were "wrapped" but could
    never be translated.
  - **Braces rewritten.** `.fmt()` rewrites `{`/`}` inside values, so a level labelled `{1+}` was
    recorded as `(1+)` in the rule meant to document the exact recoding.
  - **Radar drawn wrong.** A filled `geom_polygon` on a three-level discrete polar axis closes
    back through the middle spoke, so the shaded area was a crescent, not the agreement profile.
  - **Concurrent writer.** An agent outside Claude Code (IDE-hosted Codex, not in `ListAgents`)
    edited the same analysis mid-check and left `.h.R` stale, so every run errored until its
    `prepare()`.
- **Detection signal:** a 109-agent review workflow (5 dimensions, 3-lens adversarial verify),
  then a 71-agent verification of the fixes. The concurrent writer showed up as mtimes that did
  not match this session's edits.
- **Prevention rules:**
  - Every `Level` option that must be chosen explicitly gets `allowNone: true`.
  - Keep each `.()` string literal on the same line as `jmvcore::.(`. After `i18nUpdate()`, grep
    `catalog.pot` for a new msgid before calling it translatable.
  - Format user labels with positional `sprintf()` templates, not `.fmt()`.
  - Draw radar charts as a closed `geom_path` on a continuous angle, repeating the first spoke.
  - Before final verification, compare the target files' mtimes with your own edits. If something
    else is writing, verify in an isolated copy and do not run `prepare()` in the shared tree.

---

## 2026-10-04 — decisioncompare: a mode switch greys out a box but keeps its value

- **Failure mode:** the explicit-mapping pass added `referenceType` and disabled the Prior
  probability box (`pp`) in consensus/method modes. A disabled jamovi control keeps its value and
  still reaches R. So a `pp` ticked in disease mode had three effects in comparator mode:
  - `.validateInputs()` announced "PPV/NPV will be calculated using the supplied population
    prevalence" for an analysis that reports no PPV/NPV.
  - The CI box (`enable: (!pp)`) stayed disabled, so comparator intervals could not be requested.
  - A pair of mutually exclusive enable rules could also deadlock: tick `ci` in comparator mode,
    switch back, and both boxes were ticked, both disabled, and the analysis stopped with
    "Conflicting Options".

  The same pass, and the IR-01 pass before it, never ran `i18nUpdate()`, so 59 backend msgids
  were in no catalog at all.
- **Detection signal:** release-profile check. The UI walk-through came from reading the
  `.u.yaml` enable rules against the backend's option reads; Codex flagged the same pair
  independently. A Turkish-coverage script parsed every `.()` in `.b.R` and looked it up in
  `tr.po`.
- **Prevention rules:**
  - When a mode disables a control, the backend must also ignore that option in that mode.
    Greying out the control is not enough.
  - Mutually exclusive checkboxes use `enable: (!other || self)`, so a ticked box can always be
    unticked whatever another control did to its partner.
  - After any pass that adds or rewords a `.()` string, run `jmvtools::i18nUpdate()` and count
    the analysis's empty `msgstr` before calling it done.

---

## 2026-10-04 — decisioncompare: an audit oracle encoded the old method, not the documented routing

- **Failure mode:** a parallel pass on 2026-10-03 switched Cochran's Q (three tests, at most 30
  informative cases) from the chi-square approximation to an exact conditional p with no df. Seven
  audit checks and four validation checks went red overnight. The module was right (its p equals a
  brute-force count over all 3^m arrangements and an independent multinomial derivation); the
  oracles had hard-coded `pchisq(Q, 2)`. Two harness slips came with the re-basing:
  - `c(p = s)` where `s <- k[2]` carries the name `f` produces the name `p.f`, so `[["p"]]` failed
    with "subscript out of bounds".
  - A hand fraction (7547/2^20) compared with `pbinom` arithmetic at tolerance 1e-15 failed on
    rounding alone.
- **Detection signal:** re-running the audit against a clean `git archive HEAD` copy before writing
  the validation report; every FAIL named the Cochran row or a phrase the other pass had reworded.
- **Prevention rules:**
  - When a module picks a method by a documented rule (here the method note), make the oracle apply
    the same rule and check the rule separately (the note's text), rather than hard-coding one method.
  - Verify a newly introduced exact test against brute-force enumeration on small cases and an
    independently derived formula on large ones before updating any expectation to its value.
  - Unname counts before building named result vectors (`k[[2]]`, not `k[2]`).
  - Compare a hand fraction with floating-point library output at 1e-12, not 1e-15.

---

## 2026-10-02 — decisioncompare: a ranking by one metric printed beside a significance test of another

- **Failure mode:** the narrative panels ranked tests by balanced accuracy (sensitivity and
  specificity weighted equally) and printed that ranking beside McNemar's test of overall accuracy
  (weighted by prevalence). At low prevalence the two point in opposite directions. The copy-ready
  text then named, as the "highest" test, the one the analysis had found significantly LESS
  accurate (75% against 90%). No sentence was literally false; the error was in what was left out
  and in the juxtaposition. Two smaller lessons came from the same pass:
  - A test extracted a number with a greedy `.*\(95% CI` and broke as soon as the paragraph gained
    a second interval.
  - The audit's own proposed regression property, that per-class p-values stay unchanged when the
    diseased rows are quadrupled, was wrong. The point estimates stay; test statistics scale with n.
    Codex caught it in the planning step.
- **Detection signal:** an independent audit (`development-ideas/decisioncompare-independent-review-2026-10-02.md`)
  built a fixture where the two metrics disagree: a sensitive and a specific test at 20% prevalence.
  The wrapper-level checks had all used fixtures where they agree.
- **Prevention rules:**
  - When text names a "best" item by metric A beside a test of metric B, include a fixture where A
    and B disagree, and make every "significant" sentence state its direction.
  - Anchor regexes that pull a number from generated prose on that sentence's unique wording, never
    on a phrase that can recur.
  - For metamorphic tests on duplicated or resampled data, separate quantities that stay invariant
    (point estimates) from those that scale with n (test statistics, p-values, interval widths).

---

## 2026-10-02 — jjpiestats/jjbarstats McNemar: a retired rule outlives its fix, and its test passes both ways

- **Failure mode:** the 2026-10-01 decisioncompare fix retired "exact binomial below 25 discordant
  pairs", but two shipped analyses still applied or taught it. Pie Charts replaced the chart's
  McNemar p with the exact binomial (Bentur data: 0.070 shown, recommended asymptotic 0.034), and
  both analyses' notices said to quote it. The jjbarstats test for the old notice asserted its
  title and count ("Few discordant pairs", "Only 8 discordant pairs"). It passes unchanged under
  the new low-power notice, which keeps the title, so it guarded nothing about the rule itself.
- **Detection signal:** the module sweep recorded in memory during the decisioncompare fix. A
  prototype run of the old jj tests against the new code then showed only two of them failing.
- **Prevention rules:**
  - When retiring a rule, assert that its phrases are absent ("exact binomial",
    "anti-conservative", "below 25"). Asserting that a notice with the right title exists is not
    enough.
  - Before deleting a gate, check the evidence range of the source that retires the rule.
    Fagerland et al. (2013) evaluated 10 to 100 pairs, so the total-pairs gate at 10 marks the edge
    of the evidence. It was kept; only its advice changed. The 25-discordant-pair cut-off had no
    source at all.
  - statsExpressions ignores `paired` when `type = "bayes"`. Check for Bayes before paired in every
    method label, or a Bayesian chart gets named McNemar.

## 2026-10-01 — decisioncompare McNemar: a textbook rule of thumb that the evidence had overturned

- **Failure mode:** the pairwise comparison followed the traditional rule: exact binomial below 25
  discordant pairs, continuity-corrected chi-squared above. Fagerland, Lydersen & Laake (2013)
  evaluated these against the alternatives in 9595 scenarios and recommend neither "in any
  situation". The exact test's type I error was "barely above 3%, even for as much as 100 matched
  pairs", and power suffered accordingly (Cavo data: exact p = 0.052, mid-p 0.035). The 25-pair
  cut-off has no source. The memory notes repeated the old rule, so it was being recommended to
  other analyses too.
- **Detection signal:** the reference audit's Level 4 check of a proposed citation. A paper put
  forward to support the paired intervals turned out to recommend against the paired tests. The
  validation had graded the "<25 discordant" switch "correct, threshold unsourced"; it checked the
  arithmetic of the rule, not whether the rule was the right one.
- **Prevention rules:**
  - When an analysis picks a test variant by a rule of thumb (n < 25, expected count < 5,
    "exact for small samples"), look for a recent comparative evaluation of the variants before
    accepting the rule, and cite it.
  - Run the published worked examples through the full analysis (Fagerland 2013 Table 6 here) as
    oracles.
  - Record a superseded rule in memory as superseded rather than deleting it, so it is not
    re-learned from older code.
- **Second failure mode, introduced and caught the same day:** to show empty cells, the mid-p rows
  wrote NULL instead of NA in the statistic column. One reader of that column, the 3-test Summary
  and Report, found "the Cochran row" with `grepl("cochran", first row key)`. Pairwise row keys
  embed user variable names, so with a test named "Cochrane" and no computable Q,
  `if (TRUE && logical(0))` stopped the analysis. Before the NULL change, the same substring match
  had silently presented a pairwise McNemar result as Cochran's Q.
  - **Detection:** a second adversarial review round, whose path-hunting lens built adversarial
    variable names.
  - **Prevention:**
    - When a cell's type changes (NA to NULL, number to text), grep every reader of that column
      and make each one length-safe.
    - Never identify a results row by a substring of a key that embeds user input; compare the
      exact key.

## 2026-10-01 — `/reference-verifier decisioncompare`: a band-edge oracle taken from the code, and a proposed citation that contradicted the method

- **Failure modes:**
  - The validation's VAL-09 fix made LR+ = 10 land "on its band edge" and pinned the result in a
    regression test. The edge was the module's own `>= 10`. The source the analysis cites,
    Jaeschke 1994, puts exactly 10 in "5 to 10", which is moderate, and the sibling `decision`
    already did. The test enshrined the deviation.
  - The same report proposed citing Fagerland et al. 2014 because it "recommends the closed-form
    intervals used here". Its own abstract recommends McNemar tests other than the two the analysis
    reports. Its 2013 companion says not to report those two at all.
- **Detection signal:** reference-verifier Level 4. It reads the sentence the analysis displays
  next to what the cited text says, including the inequality at a band edge, and each candidate
  reference against *every* method the analysis uses, not just the one it was proposed for.
- **Prevention rules:**
  - A band-edge oracle quotes the source's inequality (`> 10`, "5 to 10"), never the code's.
  - When a test pins an edge, cite the source in the test.
  - Before adding a reference, check what it recommends *against*: a paper that endorses the
    interval but not the test cannot be listed as support for the analysis.

## 2026-10-01 — `/prepare-translation decisioncompare`: a number format outside `.()`, and an escape the editor decoded

- **Failure modes:**
  - The report sentences were translated, but the values spliced into them came from
    `sprintf("%.1f%%", x)` outside `.()`. A Turkish sentence therefore read "... 85.0% ..." next to
    a translated "(%95 GA: %80.1-90.2)". A unit's position is locale text too.
  - Merging the 3-test Cochran fragments into one msgid with the Edit tool turned a typed
    `χ²` into a literal `χ²`. That puts non-ASCII in an R file that had none (an R CMD
    check WARNING), the same trap as memory Pitfall 4.
- **Detection signal:** a Turkish runtime smoke test. It injects tr.po into jmvcore's `.i18n`
  cache with `LANGUAGE=tr`, runs 11 fixtures with every panel on, and greps for English template
  fragments and `%%`/`%n$` residue; the misplaced `%` showed up in the rendered sentence. The
  non-ASCII count was diffed against HEAD (0 then, 1 after the edit).
- **Prevention rules:**
  - When translating, also wrap the number-plus-unit formats that feed translated sentences
    (`.("%.1f%%")` translated as `%%%.1f`).
  - After any Edit that types a `\u` escape into R code, run
    `LC_ALL=C grep -c '[^ -~<tab>]' R/<file>.b.R` against HEAD and repair it via a Python
    heredoc. The jamovi extractor decodes `\uXXXX`, so the escape and the literal give the same
    msgid; re-running `i18nUpdate()` proves the catalog did not move.

## 2026-10-01 — `/fix-function decisioncompare`: a significance verdict whose direction came from other rows than its p-value

- **Failure modes:**
  - The Summary and the Manuscript-Ready Report chose the "significantly more accurate" test by
    comparing standalone accuracies, each computed on that test's own available rows, while the
    McNemar p beside it used only the rows both tests had. With one test done on a subset of hard
    cases, the sentence named the test that was significantly *less* accurate on the paired cases
    (5 discordant pairs one way, 25 the other).
  - The 0.5 correction meant for an infinite likelihood ratio (empty denominator cell) also ran on
    0/0, a test that never called positive. It produced LR+ = (TN+1)/(FN+1) and the label
    "Moderate positive evidence" for a test with no positive call.
  - Copy-ready text printed "p = 0.000"; the Methods paragraph left out Cochran's Q and the Holm
    adjustment that the shown p-values carried; the heatmap's manual fill scale came before
    `+ ggtheme`, whose own fill scale replaced it in jamovi.
- **Detection signal:** `/validate-function decisioncompare depth=exhaustive`, with a fixture built
  for unequal missingness (test A on 300 rows, test B on the 100 hard ones) and a cross-output
  check of the named winner against the sign of the paired accuracy difference. Every earlier
  test used complete data, where standalone and paired accuracies point the same way.
- **Prevention rules:**
  - A sentence that reports a test result takes its direction and its numbers from the rows that
    test used. Do not mix estimands computed on different row sets in one sentence.
  - A correction for an infinite ratio checks both cells: 0/0 is "not estimable", not infinite.
  - Copy-ready text goes through one p formatter ("< 0.001", never "0.000").
  - Fixtures for paired comparisons need unequal missingness between the tests; complete data hides
    every row-alignment defect.

---

## 2026-10-01 — `/fix-function decisioncombine`: an exemption covering half of a structural case, and notices that said more than their condition

- **Failure modes:**
  - "Sparse Cell Counts" exempted rows with an empty DISEASE margin (VAL-01, 2026-09-28) but not
    their mirror, an empty TEST margin. `.analyzeSinglePattern()` treats all four empty margins
    alike: no correction, ratios blank or exactly 1. So every pattern no patient shows was
    reported as resting on "very few cases". A test with one result in every case got the same
    sparse notice. With one test it also got a serious "Poor Discrimination" whose likelihood-ratio
    advice cannot apply, and with two or three tests nothing named it at all.
  - Two notices claimed more than their `if` tested. "Discrimination Not Established" said every
    interval includes 0, but the condition is only that no lower limit exceeds 0, and an exact
    pattern lying wholly below 0 contradicts the sentence. The collective-inversion warning said a
    reversed level "swaps" sensitivity and specificity, but it complements them.
  - A notice that could not fire ("Test N Has No Complete Cases": validation already guarantees
    four joint complete cases). An empty-state gate tested two of the four variable slots, so
    picking Test 2 first was silent while picking Test 1 first gave an error.
- **Detection signal:** a probe with one test held constant. The 2026-08-28 edge-case test
  *asserted* the misleading sparse notice for exactly that fixture ("with zero cells flagged"),
  so the suite pinned the defect for a month. Codex reviewed the plan and found the two
  condition-versus-sentence mismatches, each with a counterexample.
- **Prevention rules:**
  - An exemption for a structural case must use the same predicate as the computation it
    describes. Here that is `empty_margin` in `.analyzeSinglePattern()`; a hand-picked subset of
    it leaves the mirror case flagged.
  - Read every notice sentence back against its `if`. "Every interval includes 0" needs
    `lower <= 0 <= upper` for every rule; the code tested `lower <= 0` alone.
  - A test that asserts a notice fires should say why that notice is *true* for its fixture, not
    just that it appears.

---

## 2026-10-01 — `/release-review-function decisioncombine`: the overflow rule written that morning, applied to one helper only

- **Failure modes:**
  - The fix pass below wrote the rule "cast counts to double before multiplying them" after finding an
    integer overflow in the Newcombe helper, and applied it to that helper only. The new missingness screen
    multiplied `sum()` counts in its Mantel-Haenszel ratio. From about 93,000 cases, five values missing in
    one variable, even completely at random, stopped the whole analysis with "missing value where TRUE/FALSE
    needed". The screen runs on every run, before any table is built.
  - The combination table's odds ratio, `(tp_adj * tn_adj) / (fp_adj * fn_adj)`, multiplied `table()`
    integers whenever no continuity correction applied. From two cells above 46,341 the DOR and its interval
    were blank, with no notice, on 6 of 8 rows at 200,000 cases. The R warning that explained it never
    reaches jamovi, and the forest-plot notice blamed "a pattern no patient shows".
  - jmvcore's `format()` prints a double 100000 as "1e+05", and R syntax passes the seed as a double.
- **Detection signal:** reading every product of two counts in the file, then one probe at 100,000 and
  200,000 cases (reference missing at random, complete data, a reflex design). The earlier verification ran
  "designs up to 100,000 cases", but none with a 50/50 split and missing values in every variable, which is
  where the products peak.
- **Prevention rules:**
  - When an overflow is found, grep the whole file for products of counts, not just the helper it was found
    in. `table()`, `sum(<logical>)`, `nrow()` and `length()` all return integers. Cast at the product
    (`as.numeric(a) * b`) rather than at the source when the count is also printed, because jmvcore's
    `format()` would print a double 100000 as "1e+05".
  - Design a large-n test to maximise the product, not the n: a 50/50 split across two cells, and at least
    one missing value per variable so every guard runs.

---

## 2026-10-01 — verifying that fix pass: an exact test that crashed at 2,000 cases, and a severity measured on a different scale from its test

- **Failure modes** (found by a four-lens verification workflow AFTER the fix pass was green: 352 tests, 1,489
  expectations, 0 failures):
  - `stats::mantelhaen.test(exact = TRUE)` always fits a conditional MLE and its interval with `uniroot()` on
    natural-scale densities. On large, strongly selective data those densities underflow, and the screen written
    to catch reflex testing stopped the whole analysis on a 2,000-case reflex design ("f() values at end points
    not of opposite sign"). The pre-fix code ran the same data. Only the p-value was ever used.
  - The screen's severity (a crude ratio of recording rates) and its test (stratified by the reference standard)
    measured different things. The crude ratio hid a 2.5-fold within-group difference, and it inflated a
    1.2-fold one to a serious warning at large n. Its first replacement, the larger within-group ratio, was
    noise in small groups: 27 disease-present Test 1-negative cases turned a true 1.5-fold difference into a
    serious warning.
  - The screen worded what the combination table contains before knowing whether a table would be built. Beside
    "No Complete Cases" it printed two contradictory descriptions of a table that never existed, and its "by
    construction" figures were false in one-class samples.
  - The reference standard was never screened against the tests' joint result, so discrepant resolution (the
    reference obtained only where the tests disagree) raised nothing.
  - My heatmap limit change saturated single-valued panels. The paired table showed labelled blank rows after a
    validation error. A reference cited only through `setRefs()` would be trimmed from the shipped modules.
  - RF-05g, the only test of the optimism value, used a dominant-rule fixture whose true optimism (0.0007) lay
    inside the test's tolerance (0.01). A bootstrap that never ran would have passed it.
- **Detection signal:** the regression lens compared HEAD with the working tree on generated designs up to
  100,000 cases, and the HIGH defect reproduced from its script in a minute. The guard lens checked every notice
  sentence against the table actually produced. The statistics lens enumerated all 286^2 bootstrap outcomes of a
  near-tie sample to obtain an exact optimism.
- **Prevention rules:**
  - Run new statistical code at n >= 2,000 and on structural (zero-cell) tables. Exact routines can fail
    exactly where asymptotic ones are accurate, so wrap only the third-party call and fall back.
  - Measure a guard's severity on the same scale as its significance test (here a Mantel-Haenszel rate ratio
    within the reference groups), and prefer a pooled estimate to the maximum of noisy subgroup estimates.
  - Word consequences only after the outcome they describe is known (store the findings, emit them later).
  - A test whose tolerance exceeds the expected effect proves nothing. Test a quantity where it is large and
    known exactly.
  - Declare every reference key cited at run time in the `.r.yaml` as well: the updater trims `00refs.yaml` to
    the keys the yaml cites.

---

## 2026-10-01 — fixing the `/review-function decisioncombine` findings: a shipped overflow, a degenerate paired test, and a guard graded on the wrong quantity

- **Failure modes:**
  - The Newcombe paired interval I planned to move "verbatim" from `decisioncompare` (shipped) counted
    cells with `sum()` of logicals. That returns integers, so the four-margin product overflowed R's
    integer range from a few hundred cases per group, became NA, and `if (NA)` stopped the whole
    analysis. A 2,000-case `decisioncompare` with paired differences on failed outright.
  - My first design for the paired table put McNemar's test and the Newcombe interval on every
    strategy-vs-test row. But 18 of 21 rows (all 4 with two tests) compare NESTED rules: a Parallel rule
    contains its own tests, and a Serial rule is contained in them. So one discordant cell is zero by
    construction, McNemar's p reduces to 2^(1 - b) whatever n is, and the interval crosses an
    impossible 0.
  - My first missingness guard graded severity on purity ("every missing case shares one result"):
    - Reflex testing plus 3% random loss dropped to a plain warning, though the complete cases were
      100% one result.
    - An equivocal-level reflex (ISH after IHC 2+) was never serious.
    - A crude Fisher test blamed any accurate test for missingness that followed disease status alone,
      where sensitivity and specificity are unbiased.
  - Moving the screen before the level checks changed which error an all-missing reference column
    shows ("Missing Level" instead of "No Complete Cases").
- **Detection signal:**
  - A Codex review of the written plan, and a four-lens design-review workflow (statistics, guard
    calibration, jamovi integration, clinical wording) run BEFORE coding. Each finding came with a
    counterexample and a simulation.
  - An existing test (`notices survive every early return`) caught the precedence change.
- **Prevention rules:**
  - Cast counts to double before multiplying them, and test any shared statistical helper with at
    least 1,000 cases per group.
  - Before applying a paired test to two rules, ask whether one nests the other. For nested rules,
    report the reclassified share with its Wilson score interval and no p-value.
  - Grade a data-quality guard on an effect size that bounds the bias (here the ratio of recording
    rates), gated by a test conditioned on the confounder the reader would blame (the reference
    standard). Attribute each flag to one driver.
  - Add a new diagnostic without reordering existing exits. A screen that needs no validated input
    can run before them.
  - Review the written plan adversarially before coding when a change adds statistics. All four of
    these defects were found on paper, before a line was written.

---

## 2026-10-01 — `/review-function decisioncombine`: a colour scale that ran backwards for LR-, and a missingness pattern no pass looked for

- **Failure modes:**
  - The heatmap shares one red-to-blue diverging scale across metrics with opposite "good" directions,
    on a linear scale. For LR-, where small is good, the worst value (3.63) was drawn in the "good" blue
    pole and the best (0.024) in near-neutral pink. For LR+ and DOR, every value except the largest washed
    out to neutral. The 2026-09-27 validation marked the colour midpoints "READ only" and verified only
    the tile labels, so the direction was never tested.
  - Seven review passes checked missing data only as "complete cases, disclosed". None asked how a
    pathology dataset comes to have missing tests. In a reflex design (Test 2 recorded only after a
    positive Test 1), complete-case analysis keeps only Test 1-positive patients. "Test 1 alone" then
    read 100% / 0%, Serial sensitivity went from 70.9% to 79.7%, and the ranking crowned a conditional
    rule, under a generic "Removed N cases" warning.
- **Detection signal:**
  - The plotted fills read back through `ggplot_build()` and set beside the values, for one metric at a
    time.
  - A probe built from a clinical workflow (reflex HER2 testing) rather than from random missingness.
- **Prevention rules:**
  - For any diverging colour scale, state each metric's "good" direction and test the fill at both ends.
    Ratios go on a log scale centred on 1. A midpoint that is only read, never rendered, is not
    verified.
  - Missing-data checks include structural missingness: test whether missingness in one test depends on
    another test's result, because clinical testing sequences create it. Gate the warning on sampling
    error (Fisher's exact test, structural signature) and simulate it under MCAR before shipping.

---

## 2026-09-30 — fixing the `/check-function-full decisioncombine` findings: a notice graded on one rule that spoke for all, a `%` that broke the Rd, and two searches that found nothing

- **Failure modes:**
  - My first version of the new discrimination notice graded only the top rule's Agresti-Caffo interval,
    but its text spoke for every rule ("no evidence that any rule scored here separates..."). Intervals
    differ in width between rules, so another rule could exclude 0 or reach 0.40. It also made
    "Discrimination Not Established" a serious warning, which fired on about a third of samples of an
    acceptable test (true J 0.45) at 10 to 15 patients per group.
  - The same flaw sat in an older notice. With one test, "No Rule Performs Better Than Chance" was a serious
    warning fired whenever J <= 0. That is 27% of samples of a correctly coded test with true J 0.15 at 15
    per group, and the warning told the user the test was anti-predictive and to review its level. Fixed the
    same day: such a test now gets the chance-level note and the graded discrimination notice.
  - I wrote "95%" into an `.r.yaml` description. It reached the Rd as `95\\%`, which opens an Rd comment and
    swallowed the rest of the results-table row. The neighbouring descriptions spell "95 percent" for this
    reason, and a memory note already said so.
  - Two searches returned nothing, and I read that as "nothing there":
    - A grep of the `.po` files for an `.a.yaml` help-text phrase: long msgids are wrapped over several
      lines, so the phrase was split.
    - A grep of the tests for an old ranking sentence: IR-01b built it from `paste0()` pieces, and the first
      suite run failed on it.
- **Detection signal:**
  - Codex's post-implementation review gave a 20 + 20 counterexample. The statistics, regression and
    calibration lenses of a 45-agent review workflow found the same defect independently, and the
    calibration lens measured the alarm rate.
  - `tools::checkRd()` on the regenerated Rd reported "Only 6 columns allowed in this table (row 3 has 11)".
  - `jmvtools::i18nUpdate()` listed the help texts as catalogue entries.
- **Prevention rules:**
  - A notice that makes a claim about every rule is graded on every rule. A check on the top-ranked row
    licenses a sentence about that row only.
  - Before choosing a new notice's severity, simulate how often it fires on an acceptable input at small n.
    This is the 2026-09-29 rule applied to a new notice, not just to an old guard.
  - Run `tools::checkRd()` on every regenerated `.Rd`. Never put `%` in a `.yaml` description; write "percent".
  - Search `.po` catalogues with a parser, not grep. Search tests for an old sentence by a short distinctive
    fragment (three or four words), because tests split long strings with `paste0()`.

---

## 2026-09-29 — `/check-function decisioncombine --profile release`: a version bump the updater undoes, and a comment about a panel that did not exist

- **Failure modes:**
  - The review pass earlier today bumped `decisioncombine.a.yaml` to 1.0.84 and regenerated the header.
    The user's `_updateModules.R` run then set the yaml back to 1.0.83: `set_analysis_versions()` writes
    `new_version`[1:3] into the umbrella's own `.a.yaml` of every analysis it ships, and a `meddecideT`
    analysis ships to JamoviTest. The header stayed at 1.0.84. The 09-27 entry below saw the same rollback
    for decision and recorded it only as "the yaml was rewritten".
  - `.validateInputs()` returned quietly on an empty selection "to let the instructions panel speak". No
    such panel existed, so a new analysis showed three empty tables and nothing else. The comment dates
    from 2026-09-23 (`cf4537d63`), and every review pass since then read past it.
- **Detection signal:**
  - The yaml's mtime moved to 18:49:38 while the user's run was going; only the `version:` line differed.
    A grep of the updater for writes to `^version:` found `set_analysis_versions()`.
  - The `style_welcome` step asked what the user sees before choosing anything, and the `.r.yaml` had no
    item for it.
- **Prevention rules:**
  - Never bump one analysis's version by hand as part of a fix. The updater owns it through `new_version`.
    After an updater run, regenerate the umbrella header so it matches the stamped yaml.
  - A comment that names another results item ("the instructions panel", "the table below") gets checked
    against the `.r.yaml` like any other claim.

---

## 2026-09-29 — fixing decisioncombine IR-02: a guard on a bare point estimate raised a false alarm half the time

- **Failure modes:**
  - My first fix raised "Positive Levels May Be Inverted" whenever any test's Youden's J was below
    0. For a correctly coded test with no diagnostic value, J is below 0 about half the time at ANY
    sample size, so the serious warning fired on 41 of 100 such analyses. In a single-test
    analysis it also replaced the accurate "No Rule Performs Better Than Chance" notice.
  - The older collective check ("-/-" ranks first, or every named rule is at or below chance) had
    the same flaw and predates this fix: about 27% false alarms with two tests unrelated to the
    disease. Graded the same way (the pattern behind it must clear chance); all inversion
    warnings together now fire on about 7% of such samples.
  - Adding single-test and pairwise rows made identical classifiers common (Test 1 alone equals
    Parallel when Test 2 adds nothing). The ranking's runner-up was the winner's own twin, so an
    exact identity was reported as possible "sampling variation".
- **Detection signal:** a 4-lens adversarial review workflow (22 agents). The statistics lens
  simulated the guard under the null and measured the alarm rate; the regression lens compared
  1,000+ outputs with the shipped copy. My own smoke tests used only informative fixtures, where
  every alarm was a true alarm.
- **Prevention rules:**
  - A guard that fires when a point estimate crosses a threshold must be graded by its sampling
    error: fire the serious notice only when the confidence interval clears the threshold (here the
    Agresti-Caffo 95% interval for J, the method decision.b.R uses), and give a quieter note inside
    the interval.
  - Before shipping any guard, simulate its false-alarm rate on correctly coded null data, not just
    its detection rate on the data it was written for.
  - When rows that can duplicate each other are added, re-check every consumer of "the next-best
    row" and "the tie list".

---

## 2026-09-29 — `/independent-reviewer decisioncombine`: a two-scenario simulation became a blanket "conservative" claim

- **Failure modes:**
  - The 09-27 validation simulated LR/DOR interval coverage in 2 scenarios, saw over-coverage,
    and the 09-28 fix wrote it into the sparse-cell notice as "conservative, most of all where
    the 0.5 correction was applied". On a 24-design grid, LR+/LR- cover 0.888/0.894 for a
    near-perfect test on 10/30 patients, exactly where the correction fires. Fagerland 2015
    §6.3.1 reports the same.
  - Both earlier passes checked every displayed number and missed what the ranking leaves out.
    Single tests are never candidates, so it named Parallel (J 0.50) beside Test 1 alone (J 0.80).
  - Harness: `exists("rf")` found `stats::rf` when my result object was absent. Also, `gold = gold`
    passed to a generated wrapper is read by `enquo()` as a column literally named "gold".
- **Detection signal:**
  - An independent pass with a parameter grid covering the regions where the notice fires.
  - A literature check on the claim's direction.
  - A check that asks what the ranking should contain, not only whether its numbers are right.
- **Prevention rules:**
  - A simulation result becomes user-facing text only when the grid spans the conditions that
    trigger that text (near-perfect tests, rare patterns, small n), and a primary source agrees.
    Otherwise say "approximate".
  - For any ranking or "best rule" output, test the candidate set: include the obvious
    comparators, such as each single test.
  - In audit scripts, call `exists(x, inherits = FALSE)`, and pass wrapper arguments by value with
    `do.call()`.

---

## 2026-09-28 — `jamovi/i18n/tr.po`: an escaping filler double-escaped, and a blanket "repair" corrupted six other entries

- **Failure mode:**
  - To fill three reworded Turkish msgstr, I edited the old translations read back from `tr.po`.
    That text was already PO-escaped (`\"`), and my filler escaped it again (`\\"`), so
    `msgfmt` failed.
  - My first repair was a file-wide replace of the escape sequence I assumed was broken. It missed
    the real one and instead rewrote six LEGITIMATE `\\\"` sequences in other analyses'
    translations.
- **Detection signal:**
  - `msgfmt -c` reported "keyword level unknown".
  - The repair's own count (6 replaced against 5 grep lines) did not match the defect.
  - An entry-level diff against the pre-round snapshot showed what had really changed.
- **Prevention rule:**
  - Unescape text read from a PO file before re-escaping it.
  - Never repair escape sequences with a file-wide replace: fix the exact entries, restore any
    collateral line from the snapshot, then require `msgfmt -c` clean plus an entry-level diff
    showing 0 changed and 0 lost translations.
  - Snapshot `jamovi/i18n` before every `i18nUpdate()`.

---

## 2026-09-28 — decisioncombine forest plot (VAL-04): my fix shipped a regression that only an adversarial review found

- **Failure modes:**
  - The first redesign set the image size in `.run()`. jamovi's export and redraw path builds a
    fresh object and never runs `.run()`, so the exported figure fell back to 800 x 600 and the
    overprinting VAL-04 was about came back, on exactly the image a clinician pastes into a
    report.
  - `scales::label_number()` rounded log ticks to one shared accuracy (0.001 printed as "0").
  - My "label both sides of 1" fallback read `lim` as the data range. For a transformed scale
    ggplot passes the EXPANDED range, and `geom_vline(xintercept = 1)` pulls 1 into it. So every
    facet whose intervals sat on one side of 1 got 2-4 labels crammed into the 5% padding.
- **Detection signal:** a 4-lens probe workflow (144-cell option grid, degenerate data, the
  export path, visual read), then a second workflow that re-ran the repros against the patch and
  hunted regressions. Three lenses independently found the overprint. All my own checks had
  passed, because they looked at the facets the fix targeted, not at the one-sided ones.
- **Prevention rules:**
  - Set an Image's size in `.init()` from the options (house pattern: `enhancedROC.b.R`) when it
    must survive export or reopen.
  - A breaks function sees expanded limits: guard any "missing side" logic by a share of the
    span, and thin breaks to a minimum gap.
  - Label log axes with base `format()`, not `label_number()`.
  - After fixing a plot, re-run an independent review over the whole option and data space, not
    only over the cases the fix was written for.

---

## 2026-09-28 — `/validate-function` + `/fix-function decisioncombine`: five defects no parity test could see

- **Failure modes (code):**
  - A notice promised "reported as blank" while the table printed NPV 0% with a Wilson interval.
  - The ranking de-duplicated rules on their tp|fp|fn|tn string, which merged DIFFERENT rules that
    shared a 2x2, so "2 rules tie" was reported when 3 did.
  - jmvcore's `OptionVariable$valueAsSource` returns the bare column name, so the exported syntax
    `gold = Golden Standart` did not parse.
  - One `facet_wrap(scales = "free_x")` put log-symmetric ratio intervals on a linear axis with no
    line at 1.
  - A single-test analysis had no inversion guard below 10 cases per group.

  Every tabulated number was right: 328 checks against hand arithmetic, a blinded oracle and epiR
  all passed.
- **Failure modes (process):**
  - I edited `development-scripts/validate_decisioncombine.R` while two `Rscript` runs were
    executing it. R reads a `--file` script incrementally, so the runs would have read
    byte-shifted code.
  - The validation script's `ggplot_build()` opened the default pdf device and rewrote the tracked
    `Rplots.pdf` in the repo root.
- **Detection signal:**
  - Code: a notice sentence checked against the table cell it describes; a fixture built so two
    distinct rules share counts; the exported syntax run in `Rscript --vanilla` with a
    non-syntactic column name; the rendered PNG looked at.
  - Process: `git status` showed `M Rplots.pdf`, which was clean at session start.
- **Prevention rules:**
  - Test what a notice says against the table, not only that the notice fires.
  - De-duplicate on identity (which rule), never on value (which counts).
  - Any analysis that exports syntax needs a `.sourcifyOption` override for Variable options
    (house pattern: `R/tableone.b.R`). The jmvcore default is unparseable for non-syntactic names.
  - Ratios go on a log axis with a null line, in their own panel.
  - Never edit a script a running R process is reading: snapshot it and run the copy.
  - Start any script that builds plots outside a render call with `grDevices::pdf(NULL)`.

---

## 2026-09-27 — `/fix-function decision`: a version bump that reached the header but not the yaml

- **Failure mode:** the release review bumped `jamovi/decision.a.yaml` to `1.0.84` and ran `prepare()`, so
  `R/decision.h.R` and NEWS.md said 1.0.84. Three minutes later the yaml was rewritten and went back to
  `1.0.83`, and that is the version that was committed. The yaml is the source of truth, so the next
  `prepare()` would have rolled the header back to 1.0.83 with nothing on screen.
- **Detection signal:** `stat` put the yaml's mtime (18:22) after the header's (18:19), and
  `version = c(1,0,84)` in the header disagreed with `version: '1.0.83'` in the yaml. `release_gate.py`
  checks only the package version.
- **Prevention rule:** after the last yaml edit of a pass, regenerate the header and compare it with the yaml.
  A header older than its yaml is stale. To check one analysis without module-wide `prepare()` writes, copy its
  three yaml files and a one-entry `0000.yaml` into a scratch dir and run `jmvtools::prepare()` there
  (`env -u ELECTRON_RUN_AS_NODE`). A gate check is filed in TODO.md.

---

## 2026-09-27 — `/security-audit-function decision`: a renderer claim read off minified code was half wrong

- **Failure mode:** the audit read jamovi's minified `bt()` renderer and stated that it drops a
  non-allowed tag "WITH its text". The code comment on `.richText()` and the regression test's
  comment repeated that. In fact `bt()` unwraps a non-allowed tag and keeps its inner text; only
  script/style lose content. `<LOD` renders blank because it is an unclosed tag, discarded at end
  of input. `<Negative>` renders blank because it is an empty element. The fix was right; the
  explanation was not.
- **Detection signal:** two independent verifiers disagreed with the claim. One re-read `yt()`
  (`return l` keeps the children). The other ran the extracted `bt/yt/gt` under jsdom:
  `"<x>kept?</x>"` renders `kept?`.
- **Prevention rule:** a statement about client rendering goes into a comment only after the
  client code has been RUN on the input (extract the function from
  `/Applications/jamovi.app/.../client/dist/assets/*.js`, evaluate it under jsdom). Reading
  minified code is enough to find the renderer, not to describe what it does.

---

## 2026-09-27 — `/release-review-function decision`: five passes changed the numbers, none said so

### Numbers changed with no version bump and no release note

- **Failure mode:** the 09-25, 09-26 and 09-27 passes changed displayed numbers:
  - levels are excluded instead of pooled;
  - only one likelihood ratio is corrected;
  - Youden's index has an Agresti-Caffo interval.

  None of them bumped the analysis `version:` or wrote a NEWS entry. The last shipped meddecide
  copy was `1.0.83`, and the umbrella still said `1.0.83` while behaving differently. The newest
  `decision` release note was from August.
- **Detection signal:** the release review compared `git -C ../meddecide show
  <last>^:jamovi/decision.a.yaml` against the umbrella, and grepped NEWS.md for the changed
  behaviours. `release_gate.py` checks only that the package version agrees across files, so it
  stayed green.
- **Prevention rule:**
  - A pass that changes a displayed number, a verdict or a default bumps the `.a.yaml`
    `version:`.
  - The same pass adds its user-facing entry to NEWS.md. CHANGELOG.md is for developers and
    does not replace it.
  - Before a release verdict, compare the analysis version with the last shipped submodule copy.

### A recorded recipe that had never run as written

- **Failure mode:** the memory recipe that runs `release_gate.py` with one parked analysis counted
  as shipped died with `NameError: __file__`. It exited 1 before any check ran, so a diff against
  the normal run looked like a finding.
- **Detection signal:** the traceback in the diff.
- **Prevention rule:** run a recipe once before saving it, and check its exit status before reading
  a diff of its output. The recipe is fixed.

## 2026-09-27 — `/check-function-full decision` + fixes: an invariant asserted from the check's message, not its code

### "Unreachable" was argued from what a check says it catches

- **Failure mode:** the audit called the NA guards on sensitivity, specificity and the predictive
  values unreachable because `.prepareAnalysisData()` refuses anything but a 2x2 table. But the
  recoded factor levels were fixed before the joint filter that drops the OTHER variable's
  unselected levels. So an emptied margin kept its level, and the table was still 2x2. Gold
  `N,N,N,N,P` against test `P,N,P,N,E` loses its only disease-present case with `E`. The analysis
  ran on and showed a blank sensitivity beside a specificity. With no positive test at all, it
  printed LR+ = LR- = 1.00 from the corrected table. The first cut of the fix deleted the guards
  and turned those blanks into `NaN`.
- **Detection signal:** a second-model review (Codex) asked to verify the reachability claim built
  a static counterexample. Re-running it on the original and on the edited code showed both
  outputs.
- **Prevention rule:**
  - Before deleting a guard as unreachable, construct the input that would reach it, one per
    exclusion path (missing values, explicit NA level, each variable's unselected levels, their
    combination), and run it on the old code.
  - A check that tests a SHAPE (`dim == c(2, 2)`) only guarantees non-empty margins if the levels
    were re-derived after the last row filter (`droplevels()`).

### Notices rendered in the order the code raised them

- **Failure mode:** the notices panel showed notices in insertion order. The worse-than-chance
  ERROR ("check the level selection before reading any number") is raised late in `.run()`, so it
  sat below missing-data warnings and a sample-size note.
- **Detection signal:** a differential run with an inverted test and a few missing rows, reading
  the rendered severity words in order.
- **Prevention rule:** a notice collector sorts by severity at render time (stable `order()`),
  whatever order the validators run in. A test asserts the rendered order, not only that the
  ERROR is present.

### A translation that adds the percent sign the value already has

- **Failure mode:** 9 Turkish msgstrs wrote `%{pct}` (Turkish puts `%` before the number), but
  `{pct}` is filled with `sprintf("%.1f%%")`. Turkish users saw "(%12.3%)" in the exclusion summary,
  the prevalence notices and the misclassification panel. Every English test passed.
- **Detection signal:** a mechanical msgid/msgstr check: placeholders, HTML tags, sprintf
  conversions, newlines, and no `%` next to a placeholder that carries its own. It was run over
  the existing translations, not only the new ones.
- **Prevention rule:**
  - When a placeholder's value is pre-formatted with its unit, the msgstr must not add the unit.
  - Validate every translation of the analysis, old and new, before writing `tr.po`.
  - Then run the analysis under the real Turkish catalog (`tools/i18n_rebuild_json.R` into a temp
    tree, injected into `jmvcore`'s `.i18n` cache) and scan for `NaN`/`Inf`, `…` (unfilled
    placeholder) and doubled percent signs.

### A sort that turned "above" into "below"

- **Failure mode:** once the notices were sorted by severity, three ERRORs still ended "Check the
  data, any exclusions reported above". The exclusion WARNINGs they point to now render BELOW them.
  The order test passed because it checked severities, not what the text says about position.
- **Detection signal:** an adversarial review of the fix, reading the rendered notices on the
  error paths. Two independent skeptics reproduced it.
- **Prevention rule:** when you change the order of rendered items, grep their texts for
  positional words (above, below, following, preceding) and make them position-free.

### A bare word as a msgid is shared with every analysis that uses it

- **Failure mode:** decision filled its discrimination word with `.("no")`. jjdotplotstats uses
  the same msgid in "with {adjustment} adjustment". Translating it for decision ("sıfır", zero)
  put a Turkish word meaning "zero" into jjdotplotstats' still-English sentence.
- **Detection signal:** a catalog review listed every previously empty msgstr the session filled
  and checked each one's `#:` sources.
- **Prevention rule:**
  - Before filling a msgstr, check every `#:` source of that msgid.
  - Give short band or role words an analysis-specific msgid ("chance-level", not "no").
  - The jamovi string extractor also reads `.("...")` inside R comments, so do not quote a `.()`
    call in a comment.

### A stale test read as a missing seed

- **Failure mode:** `test-meddecide-library-audit.R` expected "Random seed: 777" under
  agreement's Krippendorff and TDI tables. The 2026-09 agreement fixes changed both on purpose,
  and the test was not updated:
  - TDI's percentile bootstrap became a distribution-free order-statistic interval, so there is no
    resampling and no seed to show.
  - Nominal alpha on continuous measurements is now refused, so the test's continuous data never
    reached the bootstrap.

  The failure looked like a code defect in a module the session had not touched.
- **Detection signal:** reading the code at each asserted table and running both data types. The
  seed note appears with Interval alpha, and TDI has no random part.
- **Prevention rule:**
  - A deliberate change that removes randomness or refuses an input updates every test that
    asserts the old random output.
  - A seed assertion states the option that makes the random part run (`krippMethod = "interval"`)
    and asserts no seed where nothing is random.

### A mutation harness that replaced the wrong copy

- **Failure mode:** mutants of `agreement.b.R` loaded with `sys.source()` into the namespace
  passed the seed test. The test builds `agreementClass` directly, and under `load_all()` it finds
  the copy exported into `package:ClinicoPath`, not the namespace copy.
- **Detection signal:** two mutants that should fail both passed. That is too clean to trust.
- **Prevention rule:**
  - Replace a class in the namespace AND in `package:ClinicoPath` when a test references it by
    name.
  - Treat "every mutant passed" as a harness bug until one mutant is shown to fail.

### Two bands of one scale shared a Turkish word

- **Failure mode:** the shared msgid "Fair" was translated "Orta", the same word as "Moderate".
  In agreement's and pathagreement's kappa Interpretation column, Turkish users could not tell the
  Landis-Koch Fair band (0.20-0.40) from Moderate (0.40-0.60). The new notes that say "0.20 reads
  Makul" named a label that never appeared.
- **Detection signal:** the skeptics of an independent fidelity review rejected a proposed
  correction because the new string was fine. Both pointed to the existing shared entry instead.
- **Prevention rule:** after a translation pass, list distinct short English labels that share a
  Turkish msgstr. Any pair from one scale (a band function, a `switch()`) is a defect. Check every
  `#:` caller of the shared msgid before changing it ("Makul" also fits the Excellent/Good/Fair/Poor
  scales of checkdata, enhancedROC, psychopdaROC and riverplot).

### A complete catalog does not mean translated output

- **Failure mode:** after agreement's catalog reached 1294/1295 translated entries, a Turkish run
  still showed an English interpretation table. Its 37 guide panels are hard-coded HTML string
  literals: 38 blocks, about 12,000 words, never inside a translation call. The extractor never
  sees them, and no catalog measure counts them.
- **Detection signal:** running the analysis under the real Turkish catalog and counting which
  English sentences still appear verbatim: 2 of 352, and one of them was a guide sentence.
- **Prevention rule:** measure translation coverage on the rendered output, not only on the
  catalog. A long plain string literal assigned to an HTML variable in a `.b.R` is untranslatable
  by construction. Filed as a TODO (i18n) at `.populateGwetExplanation`.

### Severity from the sign of a point estimate

- **Failure mode:** decision raised its ERROR "worse than chance… check the level selection before
  reading any number" whenever Youden's index was below 0. A coin-flip test at -0.005 (n = 201,
  Agresti-Caffo interval -0.142 to 0.132) got it; the same test at +0.005 got a warning.
- **Detection signal:** a parallel read-only `/review-function decision` in another session, which
  probed both sides of 0 with mirror fixtures.
- **Prevention rule:** a notice that claims a direction ("worse than", "inverted") is keyed on an
  interval that excludes the null, not on the estimate's sign. When the interval includes the
  null, say "no evidence" and report both sides alike.

### A copy-ready paragraph without its exclusions

- **Failure mode:** the manuscript paragraph gave only the analysed n ("in 67 cases"). The 13
  excluded cases (3 missing, 10 at an unselected level) went unmentioned, although the exclusion
  notices tell the user to report them (STARD 2015).
- **Detection signal:** the same parallel review, reading the paragraph against the notices shown
  beside it.
- **Prevention rule:** text meant to be pasted into a manuscript carries its own denominators: the
  total, and the excluded cases with their reasons.

### A mutant that the render test could not see

- **Failure mode:** the first Fagan render test asserted `file.size > 5000` after
  `image$saveAs()`. `saveAs()` writes a blank canvas of about 5 KB even when the renderer returns
  `FALSE`, so a mutant that drew nothing passed.
- **Detection signal:** running every new test against a mutant of its fix.
- **Prevention rule:** measure the empty baseline of an image before choosing a size threshold.
  The nomogram is about 70 KB, so assert well above the blank canvas.

## 2026-09-26 — `/check-function decision --profile release`: generated docs that outlived the code

- **Failure mode:** the 2026-08-29 `/document-function` output (`vignettes/decision-documentation.md`,
  `testing_decision.md`) still listed five pre-rename titles (e.g. "Copy-Ready Report", "EpiR Table
  Ratios") after the 09-25/26 review, and ticked "translation plans completed". At the time 112 of
  327 `.()` strings were missing from `catalog.pot` and 125 had no Turkish translation.
- **Detection signal:** the release profile's documentation-completeness step; the stale titles
  were found by diffing the docs' tables against the `.r.yaml`, the i18n gap by comparing the file's
  `.()` literals with `catalog.pot` and `tr.po` using `tools/release_gate.py`'s own parsers.
- **Prevention rule:** a review that renames an option or output also greps
  `vignettes/<fn>*documentation.md` and `testing_<fn>.md`. A checklist box is ticked only on a
  measurement made that day, never carried over from a generator's template.

## 2026-09-26 — `/independent-reviewer decision` + repair: rounding that is fair in one direction only, and trusting a documented contract

### A precision rule in absolute decimals applied to a ratio-scale quantity

- **Failure mode:** the previous day's repair banded likelihood ratios "on the printed value" at two
  decimals. That keeps 0.05% relative precision at LR+ 10 but only 5% at LR- 0.1, so LR- 0.0969
  printed "0.10" and read "moderate" while its reciprocal, 10.3, read "strong".
- **Detection signal:** an independent audit fixture sitting just below a boundary (0.0969), plus a
  metamorphic check: swapping both positive levels must mirror the band.
- **Prevention rule:** round ratio-scale quantities to significant figures, not decimals. Test every
  band on both sides of 1 through the level-swap mirror. Put fixtures just inside each boundary,
  not only on it.

### A repair changed which table feeds a number and silently broke an identity stated elsewhere

- **Failure mode:** correcting only the likelihood ratio whose formula contains the zero cell was
  right. But the DOR stayed on the corrected table, so on a one-sided zero cell the displayed DOR
  no longer equalled LR+/LR- (115.5 vs 126.2). A footnote still said it did.
- **Detection signal:** a cross-output invariant (DOR = LR+/LR-) run on the zero-cell fixture, not
  only on clean tables.
- **Prevention rule:** after changing which inputs feed any displayed number, re-run every
  cross-output identity on the degenerate fixtures and grep the text that asserts the identity.
  Cover both mirror cases (LR+-only and LR--only corrected); a mutant that breaks one side passed
  the first version of the tests.

### Validation checked the numbers, not what the screen fails to say

- **Failure mode:** 363 passing checks, yet the default output never named which level was
  "positive". Inverting both levels mirrors every headline and no guard fires. The
  one-row-per-patient assumption was also never stated.
- **Detection signal:** searching the default visible output for the chosen level names, after
  first confirming the searched text was not empty.
- **Prevention rule:** an audit includes "what the user cannot see" checks: coding definitions shown
  by default, and design assumptions the data cannot reveal disclosed.

### The repair itself: a documented contract that the client does not honour, and a known trap re-learned

- **Failure mode:** four defects in the first version of the fix.
  1. `format: sf:3` was added so the table would match the narrative, per the documented token
     list. jamovi 28.3 reads only log10/pvalue/zto/pc from a column format, so it did nothing.
  2. Entity-escaping user labels in a `setNote()` made them show literally (`&lt;20%`), because
     the note renderer escapes `&` itself.
  3. Bracketed names ("Histology [final]") truncated the note. This trap was already in memory.
  4. `sprintf` was replaced with `formatC`, which follows `OutDec`, so a comma locale sent every
     narrative panel to its fallback text.
- **Detection signal:** an adversarial review that ran jamovi's own client JavaScript and note
  renderer. Each new test was then checked with a mutant.
- **Prevention rule:**
  - Verify any rendering claim against the renderer (client code, jsdom), not the guide.
  - Before touching an API (`setNote`, `.fmt`), read the memory entries that name it.
  - When swapping a formatting function, pin `decimal.mark`.
  - A regression test counts only once a mutant of the fix makes it fail.

### Wording that was true when written stops being true when the code around it changes

- **Failure mode:** a review of every visible string, rendered across 12 scenarios, found
  sentences that the code no longer honoured:
  - The "uninformative" notice said sensitivity + specificity is "exactly 1" and that both LRs
    equal 1, but it fires on a three-decimal Youden, so LR+ 1.67 could appear beside it.
  - The zero-cell notice warned of "infinite likelihood ratios" that the correction had
    already made finite.
  - The missing-data notice gave an N that later exclusions made wrong.
  - One-sided bands ("more than 1 in 5 missed") were given even at 0% sensitivity.
  - The "Copy-Ready Clinical Report" invited pasting study estimates into a patient report.
- **Detection signal:** reviewers read the RENDERED output per scenario, not the source. Two
  skeptics then checked each finding, and the same concept was compared across panels.
- **Prevention rule:**
  - When a number or rule changes, grep every sentence that describes it.
  - Prefer exact figures ("27 of 258 missed") over bands.
  - Name what a panel is for, and what it is not for.
  - Re-render all scenarios after rewording, because new text can mislead too.

### References on an always-visible item are listed on every run

- **Failure mode:** jamovi lists the references of every visible item. The notices panel is
  always visible, so its YAML references were listed even when no notice cited them. A user
  copying the reference list would cite Haldane-Anscombe with no zero cell, or Schuetz with no
  exclusion.
- **Prevention rule:** give each notice its own references (`.addNotice(refs = )`) and
  `setRefs()` the panel from the notices shown. Drop a correction's references from items when
  the correction did not run. `setRefs()` is serialized each run and never restored, so it is
  what jamovi lists.

### A claim that cannot be sourced may simply be wrong

- **Failure mode:** About and the `pprob` help gave "rare diseases (0.001-0.01)" as a typical
  range. No source supports it, and rare-disease definitions put the threshold near 0.0005 (EU:
  under 5 per 10,000).
- **Detection signal:** a literature agent tasked with citing the sentence found only sources
  that contradict it.
- **Prevention rule:** when adding references, treat "no source found" as a finding about the
  claim. Remove or correct the claim; never leave it unreferenced or cite something adjacent.

### Existence is not appropriateness

- **Failure mode:** a same-day reference audit graded every reference as existing and on topic.
  An adversarial vote (three lenses per reference) still found four placements a reviewer would
  reject:
  - a SARS-CoV-2 review as the general reference;
  - two web pages duplicating archival sources;
  - a DOR paper on a table that shows no DOR.
- **Prevention rule:** judge each reference against the output item it is attached to, and against
  the stronger sources already cited there.

## 2026-09-25 — `/validate-function decision` + `/fix-function decision`: numbers inherited, bands on doubles

### An interval taken from a dependency without checking what it is

- **Failure mode:** decision showed epiR's Youden and NNDx intervals. The Youden interval is the
  sum of the two Clopper-Pearson bounds, with 99.7% exact coverage under a "95%" label. The NNDx
  interval takes min/max of 1/bounds, so whenever the Youden interval crossed 0 it printed an
  interval that excluded its own estimate (6.67 shown as -3.08 to 1.73). An inverted test got a
  negative "number needed". Parity with epiR passed throughout, because parity was all it tested.
- **Detection signal:** a within-run invariant (every interval contains its estimate), then
  coverage simulation: 3.7% for NNDx at se .60 / sp .55, n 25+25.
- **Prevention rule:** agreement with the wrapped package (EXEC-WIRE) proves plumbing, not
  validity. Every displayed interval gets a containment invariant and a coverage check against an
  independent method. Youden's index is a difference of two independent proportions (now the
  Agresti-Caffo interval, see below). NNDx is the inverse of the positive part of that interval.

### A narrative band tested `== 1` on a derived double

- **Failure mode:** sens 1/3, spec 2/3 gives LR+ = 0.99999999999999989. Three panels banded the
  same LR with `==`, `>` and `>=` in different places. An exactly uninformative test read
  "evidence AGAINST disease ... level inverted", and LR+ = 10 was "moderate" in one panel and
  "strong" in the other two.
- **Detection signal:** brute force over all rational-uninformative tables up to n = 40 (917
  mis-banded), and an exact-boundary fixture (LR+ = 0.625/0.0625).
- **Prevention rule:** one classifier per concept (`.lrBand`, `.discriminationBand`), shared by
  every panel. Compare derived values to a boundary with a tolerance, and cite the convention in
  the classifier (Jaeschke 1994; Hosmer, Lemeshow & Sturdivant 2013).

### A replacement interval judged on the wrong part of the parameter space

- **Failure mode:** the first replacement for epiR's Youden interval (Newcombe hybrid score) was
  judged on a sensitivity/FPR grid of 0.05-0.95, where it averaged 0.95. The adversarial review
  enumerated sensitivity = specificity = 0.98 at n 20+20 and found coverage of 0.88. That is the
  corner accurate tests occupy. Agresti-Caffo stays at or above 0.935 there and everywhere else
  in 0.50-0.98, n 15-50. Separately, a single-point simulation (0.927 against 0.95 +/- 0.015)
  looked like an implementation defect but was the method's exact coverage at that point
  (0.9377, identical to DescTools).
- **Detection signal:** exact enumeration over every (TP, FP) table, grid restricted to where
  diagnostic tests sit, three methods side by side.
- **Prevention rule:** judge an approximate interval by exact coverage (mean and minimum) over
  the region the analysis will actually see. For accuracy statistics that means sensitivity and
  specificity up to 0.98 at small n. At a single point, the oracle is the method's exact
  coverage there, not the nominal level.

### A ggplot scale limit deleted the line it was meant to frame

- **Failure mode:** `scale_y_continuous(limits = )` in the shared nomogram helper censored any
  post-test probability below 0.317% to NA. The negative-result pathway then vanished for a
  strong rule-out test at 5% prevalence, and for every prior at the 0.1% UI minimum.
- **Detection signal:** `ggplot_build()` layer data had one finite point in the negative group,
  confirmed by looking at the rendered PNG.
- **Prevention rule:** axis limits must contain every plotted endpoint (widen them), or use
  `coord_cartesian()`, which clips without deleting. Assert the number of finite points per
  group in the layer data.

### Two tooling traps met on the way

- `.claude/completions/update_refs.sh` counts packages in commented-out code
  (`#     htmlTable::htmlTable()`) and added `htmlTable` to decision's refs. Review what it adds
  and revert false positives.
- Two footnotes copied verbatim from epiR's help page were wrong definitions (DOR, NNDx), and
  two tests pinned the wrong wording. When a text fix lands, grep `tests/` for the old sentence
  in the same pass.

---

## 2026-09-25 — `/fix-function agreement` (afternoon): guards that tested a symptom

### An exact-fit guard waited for a NaN that never came

- **Failure mode:** the Bland-Altman slope guard treated a p-value as "no test" only when it was
  not finite. For B = 2A the residuals are rounding error and `summary.lm()` returns a finite
  p = 3e-283, which printed "< .001" under the proportional-bias caveat.
- **Detection signal:** a deferred lead ("exact relation prints p = 0 with no note"), reproduced
  in two lines of base R before any edit.
- **Prevention rule:** decide "degenerate" from the data (relative residual SD against machine
  precision), never from what the downstream routine happens to return. Test the degenerate case
  with an input that produces a finite, tiny p-value, not only one that produces NaN.

### A source-grep test pinned a decision that was later reversed

- **Failure mode:** `test-zzz-meddecide-release-20260921.R` required the Fisher-z mean of pairwise
  correlations. The release review replaced it with the plain mean, on purpose (the Fisher-z form
  jumped at |r| = 1), and the test failed for a day as "pre-existing".
- **Detection signal:** 4 failures in the zzz contract file on an otherwise green suite.
- **Prevention rule:** when a pass reverses a documented decision, grep `tests/` for the old
  decision's source pattern in the same pass and rewrite that test to pin the new one.

### A test error that was the shell's locale

- **Failure mode:** FIX-18 errored in a batch run. The Bash tool starts Rscript with no `LANG`,
  so `yaml::read_yaml()` fails on the κ in `agreement.r.yaml`.
- **Detection signal:** the error disappeared under `LANG=en_US.UTF-8`, and the file is unchanged
  from HEAD in that region.
- **Prevention rule:** test drivers set `LANG`/`LC_ALL` to UTF-8. Re-run a lone error in isolation
  before counting it as a regression.

---

## 2026-09-25 — release review of `agreement`: the same lesson, relearned the same day

### I checked Krippendorff's alpha against the routine the analysis calls

- **Failure mode:** my headline oracle script compared the Krippendorff table with
  `irr::kripp.alpha`, which is what the table calls, and reported OK. irr divides each case's pairs
  by m_u − 1 only when the matrix holds an NA, and by 1 on complete data, so alpha with 3+ raters
  was off (0.4355 against 0.4374). It also returns 1 for a single category.
- **Detection signal:** a read-only verifier computed the coincidence-matrix formula by hand and
  cross-checked it with `irrCAC::krippen.alpha.raw`.
- **Prevention rule:** in any verification script, the oracle line must not call the function that
  the analysis calls. Grep the script for the analysis's own `pkg::fn` before trusting an OK.

### `make.names()` used as a column id merged two categories

- **Failure mode:** the frequency table keyed columns by `make.names(label)`. "ER+" and "ER-" both
  map to `ER.`, so one column showed the second category's counts.
- **Detection signal:** a lead from the adversarial review, reproduced with ER-/ER+.
- **Prevention rule:** give data-driven columns positional ids (`c1`, `c2`, …) and put the label in
  the title. Refresh titles on every run, because the column outlives the run.

### A hand-listed reset set drifted from the tables it had to cover

- **Failure mode:** `.run()` cleared notes on 12 named tables. Twenty `rows: 1` tables and the
  All-Pairs, Item-Modal, Pairwise, bootstrap and inter-rater notes were not in the list.
- **Detection signal:** the stale-output class kept reappearing in leads, one table at a time.
- **Prevention rule:** derive reset sets from `self$results$items`, never list them. A new table
  then cannot miss the reset.

### A new option changed the unit of analysis, and the model did not follow

- **Failure mode:** `caseIdVariable` linked a case's rows across conditions, but the mixed model
  kept `(1|case_id) + (1|rater)` with no case-by-condition term. It treated the three ratings of one
  case under one condition as independent replicates. Type I error was 0.175 at nominal 0.05.
- **Detection signal:** a statistical reviewer simulated null data and compared the result with a
  paired t-test on the case means.
- **Prevention rule:** before shipping an option that changes what a case is, simulate the null
  Type I error, and compare with the simplest valid test of the same hypothesis.

### Quantile cut-points over data with a point mass at the ceiling

- **Failure mode:** quartiles of agreement percentages included the unanimous cases. With a quarter
  or more of cases at 100%, the upper quartile was 100%. Every band then shifted, and "Poor" was
  written into the dataset for cases where 4 of 6 raters agreed.
- **Detection signal:** a verifier counted band sizes by hand on a realistic 6-rater fixture.
- **Prevention rule:** take data-driven cut-points only over the cases the cut-points actually sort.

### `factor(x, lv, TRUE)` is `labels = TRUE`, not `ordered = TRUE`

- **Failure mode:** my test fixtures built factors with levels "TRUE1", "TRUE2" and no order.
- **Detection signal:** a control expectation, placed before the assertion, failed.
- **Prevention rule:** always name `ordered =`, and put a control expectation in every fixture test.

---

## 2026-09-25 — the wrapped library was treated as the oracle (`agreement` fix pass)

### Three irr routines were wrong, and a parity test on easy data said they matched

- **Failure mode:**
  - `irr::stuart.maxwell.mh` drops every category with equal marginals and pairs categories by
    position on a non-square table. It printed X² = 4.00, p = 0.046 where the test gives 0.145,
    p = 0.930.
  - `irr::kappa2` without `sort.levels = TRUE` puts levels in the order the two raters used them,
    so weighted kappa read 0.370 instead of 0.213.
  - `irr::finn`'s two-way model uses the one-way df.
  - The 2026-09-23 validation recorded "Stuart-Maxwell matches DescTools", but its fixture had
    no category with equal marginals.
- **Detection signal:** a reviewer searched 20,000 random tables for the ones where the two
  implementations disagree, instead of checking one table.
- **Prevention rule:**
  - A package the analysis calls is not an oracle for it. Compare against an independent
    implementation or the formula, on a fixture built to hit the edge: equal marginals, a category
    one rater never used, raters using different level sets.
  - Before crediting a match, run the test against the old code and see it fail.

### Removing a hard stop exposed every path it had been shielding

- **Failure mode:** the 2-rater headline used `reject()` for weights on unordered factors.
  Replacing it with a note would have let subgroup, bootstrap and hierarchical kappa lay weights
  over the alphabetical order. They had never seen that input. The paired comparison even
  carried a comment saying its guard was "NOT REACHABLE TODAY".
- **Detection signal:** `grep self$options$wght` after the change, looking for readers that
  lacked their own guard.
- **Prevention rule:** before relaxing a `reject()` or an early return, list every later reader
  of the input it filtered out, and give each one the guard (here `private$.wghtEffective()`).

### Interpretation bands copied from the ICC onto coefficients whose chance level is 1/m

- **Failure mode:** Robinson's A and Kendall's W are about 1/m for raters who agree no better than
  chance, not 0. On ICC-style bands, 46% of pairs of independent raters read "Moderate agreement".
- **Detection signal:** a simulation of independent raters, run through the labels.
- **Prevention rule:** before banding a coefficient, simulate independent raters and check the
  label they get. Band the chance-corrected form, (mA − 1)/(m − 1) or (mW − 1)/(m − 1).

### A new refusal path left the previous run's output in place

- **Failure mode:** four of the fixes added early returns or refusals: Bland-Altman below 3
  pairs, Krippendorff on measurements, consensus and level of agreement on measurements. Each
  wrote its note but left cells, plot state, a seed note or dataset columns from the previous run,
  because jamovi restores a table's cells and keeps state on the same analysis object. Tests on a
  fresh object pass, and the stale output only appears on a rerun.
- **Detection signal:** two Codex review passes (`npx -y codex-mcp-server`), which reran one
  analysis object with the data swapped.
- **Prevention rule:** every new early return or refusal blanks everything the success path
  writes (cells, state, notes, Output columns), preferably once at the top of the function. Test
  it with the rerun-with-swapped-data pattern (`agr_rerun_with`, `rerun25`), not a fresh call.

### `cor(x, x)` is not exactly 1

- **Failure mode:** a perfect pair returned 1 − 2e-16. It passed an `abs(r) >= 1` check and its
  Fisher z of 18.7 set the mean correlation to 0.99.
- **Detection signal:** the new regression test failed on the fixed code.
- **Prevention rule:** compare against 1 with a tolerance (`1 - sqrt(.Machine$double.eps)`)
  wherever a transform has a singularity at the boundary.

---

## 2026-09-24 — explanatory text drifted from the limits it explains (`agreement` grading section)

### The guide and the refusal sentences quoted figures the gates never used

- **Failure mode:** the simulation grid was rerun and `AGREEMENT_LATENT_GATES` updated, but the
  guide still said "model-based kappa from 30 cases", "intervals only with 4 pathologists" and
  "a median of 6 ratings per case", against gates of 50 cases, 3 pathologists and never shown.
  The refusal for 3-pathologist intervals quoted 85-91% coverage, but that was measured at 30-50
  cases. At 100 or more cases, 3 pathologists covered 0.922-0.979, so the limit itself was set
  on evidence from the wrong region. The skew sentence blamed a 70% result on every share from
  50% up, when κ_m passed at 58%.
- **Detection signal:** an adversarial review that read every sentence against the constants and
  against `summary_latent.csv`, not against the code.
- **Prevention rule:** a number that explains a gate is built from the gate's constant
  (`sprintf(.(…), G$…)`), never typed. A simulation figure quoted to a user names the cell region
  it came from. When a limit moves, re-derive every quoted figure from the summary file. The
  pinned-constants test says which texts assume which constants.

### The all-ratings kappa fix reached the headline and missed three siblings

- **Failure mode:** the headline Fleiss/Conger moved to every observed rating
  (`.fleissAllRatings`). The bootstrap row (same label), the hierarchical per-institution kappa
  and the bootstrap percent agreement still dropped cases, or counted a single rating as
  agreement. On incomplete data each printed a different number under the headline's name.
- **Detection signal:** the review; tests now compare each sibling with the headline on data
  with missing ratings (`test-agreement-fixes-2026-09-24.R`).
- **Prevention rule:** same as the entry below. After changing how a statistic is computed,
  `grep` for every other site that prints it under the same label, and test them against the
  headline on the input that exposed the difference (here, missing ratings).

### The grid checked validity at study sizes up to 200 x 10; nobody timed 1000 x 20

- **Failure mode:** the grading-tendency fit (`clmm`, one fixed effect per pathologist) scales with
  ratings x pathologists: 14 s at 300 x 10, 439 s at 1000 x 20, with no guard and no warning. The
  simulation grid had never gone above 200 cases or 10 raters, so the tests only ever saw fast fits.
- **Detection signal:** a runtime reviewer that stress-tested sizes beyond the grid.
- **Prevention rule:** for any model fitted inside an analysis, time it at the largest study a
  user plausibly has, not just at the validation sizes, and add a pre-fit ceiling with a note
  when the fit cannot be made fast. The same reviewer found that single-read cases counted toward
  the case minimums: a gate must count what the simulation counted.

### A section's tests reported 0 pass, 3 skip, and looked green

- **Failure mode:** `test-agreement-grading-section.R` uses `skip_on_cran()`. When run through
  `testthat::test_file()` from `Rscript`, `NOT_CRAN` is unset, so every block was skipped and the
  file printed no failures.
- **Detection signal:** a per-file skip count in the suite runner.
- **Prevention rule:** set `Sys.setenv(NOT_CRAN = "true")` in any runner outside
  `devtools::test()`, and treat a skip count above zero as something to explain.

---

## 2026-09-24 — a fix applied to one member of a family is the dominant failure in `agreement`

### Eleven defects were the SAME shape: correct at one site, missed at its siblings

- **Failure mode:** `/check-function-full agreement` found that most of its defects were fixes
  applied to one member of a family and not to the others. `.checkpoint()` was in 3 of 4
  `nBoot`/`pairedBootN` loops, so the fourth froze the pane uncancellably at up to 10,000
  replicates. The `dropped_replicates` disclosure was in 1 of 2 bootstrap tables.
  `.mergeDeclaredLevels()` was used by 2 of 4 scale-building sites; Gwet AC2 and Krippendorff
  built their ordinal scale from the column-order union, so G1 < G3 < G2. The
  `vapply(as.character)` factor-code fix was at 3 of 6 row conversions. The `.init()` retitle of
  mislabelled ICC columns covered 2 of 3. Finn's scale-size guard protected the factor path and
  not coded-numeric ratings, where `finnLevels = 10` turned 0.000 "Poor" into 0.919
  "Outstanding" in silence. The 0/0-to-`NA` rule was fixed in one per-class F1 table and not the
  other.
- **Detection signal:** reading each sibling after finding the first. A parallel sweep per defect
  class found siblings the audit had missed: Robinson's A's bootstrap and three per-case loops had
  no checkpoint, a fourth naive union sat in `.calculateBootstrapCI`, and Robinson's A and case
  clustering had error handlers that would swallow a restart.
- **Prevention rule:** after fixing any defect, state its CLASS and sweep every member before
  closing, preferably with a whole-file mechanical check. Two now exist for this file: every
  `.checkpoint()` inside a `tryCatch` must sit under a handler that re-raises
  `code == "restart"`, and every `self$options$X` read must name an option in `.a.yaml`. The
  second caught a read of a non-existent `caseClusterHeatmap` option minutes after it was
  written; jmvcore raises on it.

### A formula oracle is not a truth oracle

- **Failure mode:** the new binary route's latent-scale ICC matched a direct `lme4::glmer` refit
  to 1e-5, so the implementation was right, but the NUMBER was wrong. glmer's Laplace
  approximation shrinks the case variance with few ratings per case. In simulation the latent ICC
  ran -0.19 low at 2 raters, -0.08 at 3, -0.05 at 4 and -0.02 at 5
  (`development-scripts/validate_agreement_latent_icc_bias.R`), and 2 raters is the commonest
  pathology design.
- **Detection signal:** one simulated dataset came back 0.507 against a true 0.556. It was
  quantified before being dismissed as noise.
- **Prevention rule:** a new estimator gets two checks, never one. Check the formula against an
  independent call, and check recovery against simulated truth across the design range users will
  hit. The route is now withheld below 5 raters, with the measured figures in its note.

### Tests that pinned the defect

- **Failure mode:** three existing tests asserted the old wrong behaviour and failed only when it
  was fixed. `test-agreement-itemmodal.R` asserted the zero-width `[1, 1]` interval, a fabricated
  claim of perfect precision. `test-agreement-release-review.R` asserted the min-single-cell
  sparse note, which fires on nearly every 3x3 table. VAL-agreement-06 asserted that categorical
  ratings fill no hierarchical table. Separately, 136 of 269 agreement `test_that` blocks were
  smoke-only (`expect_s3_class`), including the block that loads `agreement_perfect` and asserts
  nothing about its kappa.
- **Detection signal:** the full-suite run after the fix, compared against a baseline taken before
  any edit (744 pass / 0 fail).
- **Prevention rule:** take the baseline first. Read every newly failing test before touching it,
  because a test that pins a defect is updated to the corrected contract with the reason in a
  comment, not deleted. Run every new regression test against the UNFIXED code too: all 18 new ones
  failed there, which is the only evidence they guard anything.

---

## 2026-09-23 — a new option can change a table's numbers without being one of its dependencies

### `kappaCIMethod` reached five tables and was in none of their `clearWith` lists

- **Failure mode:** the *Kappa interval method* option (added the same day) changes the limits in
  five tables through one shared helper, `.pairKappaWithCI()`. No `.r.yaml` item named it under
  `clearWith`, so in jamovi a user switching Wald to Fisher z kept the old interval on screen until
  the re-run overwrote it. (Row duplication could not follow here: the reset block at the top of
  `.run()` calls `deleteRows()` on every `rows: 0` table. An earlier draft of this entry said
  otherwise; an adversarial review of the pass caught it.)
  Every test passed: the R wrapper builds a fresh results object per call, so a missing
  `clearWith` is invisible to testthat by construction.

- **Detection signal:** `/check-function agreement --profile release`. The option inventory
  records, per option, whether the `.r.yaml` mentions it anywhere (`visible:` or `clearWith`);
  `kappaCIMethod` was the only computational option with no `.r.yaml` reference at all. That
  column, not a test, found it.

- **Prevention rule:** an option is either cosmetic or a dependency. When a new option is read by
  a method that writes into a table, add it to that table's `clearWith` in the same edit, and
  trace the helper to every *consumer of its output*, not every caller. This pass traced the five
  callers of `.pairKappaWithCI()` and still got two things wrong: the intra-rater caller took the
  helper's SE and rebuilt its own Wald interval, so the option never reached that table although
  the description now said it did; and the subgroup forest plot and the summary panel draw the
  same interval without being callers at all, so they kept stale limits. A release gate check for "option read by a
  table-writing method but absent from that table's `clearWith`" is filed in TODO.md.

- **Same pass, same shape:** two tables declared CI columns that `.init()` hid unconditionally
  and `.run()` never filled — a structural fact expressed as a runtime toggle. The declarative
  form (no column) removed eleven lines and a `setVisible(FALSE)` that the review checklist
  reads as a failure signal.

- **Same pass, `check_external`:** `irrCAC::gwet.ac1.raw()` in irrCAC 1.4 (CRAN 2026-04-27)
  returns a ONE-SIDED p, `1 - pt(AC/SE, n-1)`; irrCAC 1.0 (CRAN 2019-09-23, the only earlier
  release) returned the two-sided `2*(1-pt(|AC/SE|, n-1))`. The analysis displayed the 1.4 value
  as *p-value* beside two-sided kappa tests. The validation suite pinned Gwet's *coefficient*
  against irrCAC and never its p. Found by deparsing the installed 1.4 function; the package ships
  no NEWS. Rule: when a table cell comes straight from an upstream field, pin every displayed
  cell (estimate, SE, interval, p), and read the upstream formula for the p once.

- **The first fix was wrong too, and its test could not tell.** The pass folded irrCAC's value,
  `2 * min(p, 1 - p)`. That is right on 1.4 and doubles the p on 1.0, and `DESCRIPTION` does not
  pin irrCAC. The fix now recomputes the two-sided p from the coefficient and SE, which both
  versions return. The pass's regression test compared `2 * min(p1, 1 - p1)` with the module on a
  fixture where AC/SE was 13: `1 - pt(13, 66)` is exactly 0 in double precision, so the test
  compared 0 with 0 and passed against the unfixed code as well. **Prevention rule: before a
  p-value regression test is credited, compute the old and the new value on its fixture and
  assert they differ** (`expect_gt(abs(new - old), tol)`). A strong-signal fixture underflows
  every p to 0, and every p-value transform agrees at 0. Pick a fixture with the statistic near
  1 to 3, and add one on the other side of zero when the transform has a sign.

---

## 2026-09-23 — a bad argument in a vignette was hiding a bug in the analysis

### Correcting a test input revealed a defect that errored a whole feature

- **Failure mode:** `agreement`'s Mixed-Effects Comparison passed the
  `multipleTestCorrection` OPTION LEVEL straight into `stats::p.adjust()`. Those are two different
  vocabularies: the level for Benjamini-Hochberg is `bh`, while `p.adjust()`'s methods are
  `holm`/`hochberg`/`hommel`/`bonferroni`/`BH`/`BY`/`fdr`/`none`. So selecting
  "Benjamini-Hochberg (FDR)" reached `match.arg()` and **errored the whole analysis** — the user got
  no result, not a wrong one. The sibling call site in the same file mapped the level through a
  `switch()` correctly; only one of the two did.

- **Detection signal:** nothing in the module. The shipped vignette had been calling the analysis
  with `multipleTestCorrection = "BH"` — an *invalid option level*, which jamovi's own option layer
  rejected first. That rejection masked the backend bug completely. The defect only appeared when
  the vignette was corrected to pass the real level `bh`, and the error moved one layer down from
  the option validator to `p.adjust()`. Two wrongs had been cancelling for as long as both existed.

- **Prevention rule:** **an invalid input in a test or a vignette is not a cosmetic problem — it is
  a blindfold.** When a fixture supplies a value the schema rejects, every layer behind that
  validator goes untested, and the document that was supposed to demonstrate the feature is
  demonstrating the error message instead. Fix invalid fixture arguments when you find them, and
  re-run: the interesting failures are the ones that appear afterwards. Related: `error = TRUE` in a
  knitr chunk turns every failure into rendered output, so "render succeeded" says nothing about
  whether the document is correct. Check the rendered artefact for `Error`, not the exit status —
  this vignette re-knitted "successfully" at one point into 135 KB of cascading errors, down from
  2.5 MB, because a data path did not resolve.

- **Second rule:** **an option level is not an API argument.** Wherever a `type: List` level is
  handed to a third-party function, the mapping belongs in one named helper that both ends share.
  Two call sites, one mapped and one not, is the shape this defect always takes.

---

## 2026-09-23 — a green suite can be green because it stopped looking

### Three vacuous guards, found only because something forced them to be re-read

- **Failure mode:** across three rounds of work on `agreement`, three separate checks reported
  success while testing nothing. (1) `IR2-07b` in the acceptance harness was written with the
  literal string `"PASS"` in its result column; it reported PASS while its observed value was `NA`,
  and had never compared anything. (2) A neighbouring assertion compared six cells that were all
  `NA` on both sides — `all.equal(NA, NA)` is `TRUE`, so it passed vacuously; the fixture had
  drifted onto the variance boundary where the fix correctly blanks those cells. (3)
  `test-benford-release-review.R` walks benford's AST for `jmvcore::format` calls — the moment the
  module-wide sweep converted all 47 of them, that walk would find zero, `problems` would be
  `character(0)`, and the test would have gone green **because its subject no longer existed**.
  Nobody would have noticed: the file's name and its passing status would both look right.

- **Detection signal:** none of the three was caught by running the suite — running the suite is
  what produced the false green. (1) was caught by reading the matrix CSV and noticing an
  `observed` column that said `NA` next to a `PASS`. (2) was caught by asking why (1)'s fixture had
  no numbers in it. (3) was caught by an agent scoping the sweep, which asked what each existing
  test would still be testing *after* the change it was about to make.

- **Prevention rule:** **a check that can only be read as passing is not a check.** Three concrete
  habits, all of which paid here. Never write a literal verdict into a result table — compute it
  from the comparison, so the row can go red. Before crediting any numeric agreement, require the
  compared values to be finite; `all.equal` treats `NA == NA` as agreement, and so does
  `all(is.na(x))` on a zero-length vector. And when a change removes the thing a test searches for,
  the test is part of the change: retarget it in the same pass, or it becomes a permanent
  false green.

- **Second rule, same pass:** **when a mechanical sweep is proposed, the deliverable is the trap
  list, not the sweep.** A 430-site rewrite across 34 files was safe as a one-line `sed` for 429 of
  them — but only because a scoping pass first enumerated the call shapes and found the three that
  were not: a `do.call` form that would have *errored* at runtime under a token swap, a call
  passing `context =`, which is a real formal of `jmvcore::format` and was silently swallowing the
  value instead of substituting it (a live bug the sweep would have preserved byte-for-byte), and
  `R/utils.R` itself, where the swap would have turned the wrapper's own delegation into infinite
  recursion. The same pass measured that the guard test's glob `R/*.b.R` had been blind to 13 live
  calls in `R/stagemigration-part*.R` the whole time.

- **Third rule:** **prove provenance before claiming it.** The sweep's verification run showed 9
  failures across 231 files. Two were genuinely exposed by the work; the rest were pre-existing —
  but that was established by swapping the pre-sweep sources back in and re-running the identical
  harness, not by reasoning about byte-identity. One of the nine looked like a regression
  (`pathagreement-wiring`, 0 failures before, 1 after) and was not: it passes in isolation and in a
  six-file harness both before and after, and only fails inside a 231-file batch. A large batch is
  evidence about the batch.

---

## 2026-09-23 — a fix pass needs its own adversarial review, because it writes new defects

### The `agreement` remediation closed 16 findings and introduced a BLOCKING one

- **Failure mode:** closing the audit's FIX-07 meant letting the rater variance decomposition
  accept ordered factors. It did that by merging both rater columns' declared levels with
  `lv_list[order(-lengths(lv_list))]` then `Reduce(union, lv_list)`. When neither column's level
  set contains the other — an `Absent < Focal < Diffuse` scale where rater A never used Focal and
  rater B never used Diffuse, which is exactly what jamovi produces from a CSV — the merged order
  is **not determined by the data**. It depends on which variable the user dropped into the box
  first. Measured on one dataset: `vars = c("RA","RB")` reported *"Most of the disagreement is a
  systematic offset between raters"* (systematic share 0.70) and `vars = c("RB","RA")` reported
  *"No systematic rater offset is identifiable in these data"*. A second fixture moved the rater
  component 20-fold. The `ordinal_codes` note truthfully printed the fabricated order, so the
  disclosure was present and the number was still wrong. The pre-fix code refused non-numeric
  ratings outright, so this failure mode did not exist before the fix.

- **Detection signal:** not the acceptance harness. `development-scripts/audit_agreement_2026-09-23.R`
  went 16 CONFIRMED-DEFECT → 29/29 PASS and the 11 `test-agreement*` suites went 517 → 616 passing,
  with the defect live the whole time. It was found by an adversarial review run **after** the
  fixes, by a reviewer told to assume the fix was wrong, which built the degenerate level sets on
  purpose. Three of the four reviewers also caught majors: a quantitative iota graded on the kappa
  scale beside an ICC panel grading the same number differently; a note asserting Pearson publishes
  no interpretive bands when a widely cited medical rule of thumb does; and three tables rendering
  `90% CI` as a span over columns still titled `95% CI Lower`.

- **Prevention rule:** **a fix pass is a change, and changes get reviewed — by someone who did not
  design them.** A green acceptance harness proves the reported defects are closed; it says nothing
  about what the fix wrote. Budget an adversarial pass over the fix diff, with the reviewers told to
  assume it is wrong, and give at least one of them the pre-fix source so it can A/B replay every
  result table. That reviewer diffed 45 tables at 1e-10 against the pre-fix build and separated
  "this pass broke it" from "this was already broken" — a distinction no amount of after-the-fact
  reading recovers.

- **Second rule, from the same pass:** **a merged ordinal scale must be unique, not merely
  consistent.** The old check asked whether each column's order *contradicted* the merge; the
  failing cases were *underdetermined*, not contradictory, and passed it. The condition to test is
  nestedness by inclusion — every level set a subsequence of the largest — which makes the merged
  order unique. The same helper backed weighted kappa in six other places, so one fabricated scale
  could reach the headline coefficient; fixing it at the helper also surfaced a latent bug where
  All-Pairs Kappa let every rater pair re-derive its own scale.

- **Third rule:** **a hard-coded verdict in a test harness is not a test.** `IR2-07b` in the audit
  script was written with the literal string `"PASS"` in the result column. It reported PASS while
  its observed value was `NA` — it had never compared anything. `all.equal(NA, NA)` is `TRUE`, so a
  neighbouring assertion was passing vacuously too. Every verdict in a harness is computed from the
  comparison, and any comparison that can see `NA` needs a finiteness guard before its result is
  credited.

---

## 2026-09-23 — a measurement taken while an analysis is parked is not a measurement of the module

### A clean module read as six unused dependencies and eight test failures

- **Failure mode:** `agreement` was moved to `menuGroup: meddecideT` so it could be worked on in
  isolation. `_updateModules.R` then stopped shipping it and deleted its files from
  `../meddecide`, and every instrument that reads the module reported the consequences as
  defects. `release_gate.py --root ../meddecide` said `Imports: 31 checked, 6 unused` — so the six
  packages only `agreement` calls (`DescTools`, `irrCAC`, `lme4`, `lmerTest`, `psych`, `vcd`) were
  added to `prune_imports` and their `@importFrom` tags deleted from the sibling's
  hand-maintained `R/zzz_imports.R`. The sibling test suite said eight failures — seven of them
  `cannot open the connection` from `readLines(file.path(root, "R", "agreement.b.R"))`, because
  the audit test's analysis list is a hard-coded snapshot of membership. Nothing in either output
  named the cause. `prune_imports` is a standing DELETE order, the only way to remove an Import,
  so a reading taken during a temporary routing state was written into permanent config.

- **Detection signal:** `prune_conflicts()` — the plan-time guard added the previous day
  (2026-09-22, below) — raised `prune_imports would remove DescTools, irrCAC, lme4, lmerTest, vcd,
  which shipped R code uses` the moment `menuGroup: meddecide` was restored, and `--dry-run`
  reported it before anything was written. The guard worked exactly as designed. What it cannot
  do is fire at *authoring* time: while the analysis is parked the entry is genuinely correct for
  what the module ships, so the collision is invisible until someone promotes. It also does not
  read `R/zzz_imports.R`, so the deleted tags were nobody's finding. The 2026-09-22 note recorded
  "all 17 current entries across four modules are clean"; that was true, and was measured against
  *shipped* files only — the question nobody had asked was what the entries do to the *parked*ate
  ones.

- **Prevention rule:** nothing may be derived from which analyses a module holds today —
  membership is one `menuGroup:` line per analysis and changes without notice. Derive it, never
  record it; where it must be recorded, record the condition under which the record expires.
  A test names its analyses by listing `jamovi/*.a.yaml`, or guards each read with
  `skip_if_not(file.exists(f), "<name> does not ship in this module")` — a skip naming the
  analysis is diagnostic, `cannot open the connection` is not. Before adding a `prune_imports`
  entry, check `grep -l 'menuGroup: <module>[TPD]' jamovi/*.a.yaml`: if anything is parked, the
  Imports you are reading are a snapshot. Enforced by `tools/promotion_screen.py`, which now
  counts a pruned package a parked analysis calls as a promotion blocker and prints the list;
  guide §29. Measured 2026-09-23: **0 shipped, 54 parked** — meddecide 29, OncoPath 17,
  jsurvival 4, ClinicoPathDescriptives 3. Every one is a plan error waiting for whoever removes
  that analysis's suffix.

- **Two things the sweep itself taught.** (1) A hand-written sweep matching `<Group>[TPD]$` found
  30 collisions; the detector matching `(?:Extra)?[DPT]+$` found 54. The 24 it missed were all
  `...ExtraD` groups. Reconcile a detector against a hand list *in both directions* before
  trusting either. (2) Deciding "unused" needs the parser or a whole-file masker, never a
  line-at-a-time one. On `R/agreement.b.R`, `psych::` appears 7 times raw; a line-at-a-time
  string/comment masker still reports 1, because `:7616` (`<code>psych::cohen.kappa()</code>`)
  sits inside a multi-line HTML string whose own line carries no quote character. A whole-file
  masker and R's parser both report 0. That single false positive is the difference between
  "psych is prunable" (true, and it stayed pruned) and "psych is used" (false).

---

## 2026-09-23 — library audit round 4 (meddecide): a grep with 620 hits is not a check

### A table appeared empty and then jumped — the third audit in a row to say so

- **Failure mode:** a table whose whole row set is known before the data is seen
  (`epiR::epi.tests()` always returns LR+, LR-, DOR, Youden, NNDx) was declared `rows: 0` and
  built with `addRow()` inside `.run()`. jamovi draws the empty header first and restructures
  when the computation returns, so the user watches the table jump on every run. The rule
  against it — review guide §6 — has been written since round 1 (2026-07-13), and meddecide was
  told about the same class in **all three** of its audits: MEDIUM, MEDIUM, then LOW.

- **Detection signal:** the library reviewer (`2026-09-16 meddecide` [LOW]), three times.
  Locally, pre-submission checklist item 5 was `grep -n "addRow(rowKey *= *[\"']" R/*.b.R` —
  **620 hits across the umbrella**, because almost every hit is one extra *conditional* row
  added to a table that already has an `.init()` skeleton, which is correct and does not blink.
  An unreadable check is an absent check; this is the same failure the `.()` padding grep had in
  round 3 (200 hits, 14 real).

- **Prevention rule:** change the **unit**, not the pattern. `check_init_row_structure` in
  `tools/release_gate.py` asks the question of the *table*: no `rows:` in the `.r.yaml`, nothing
  reachable from `.init()` (following `private$.helper()` calls transitively) names it, and
  **every** `addRow()` it receives uses a literal string `rowKey` — the proof that the row set
  was known when the code was written. That is **1 shipped hit** across all five modules
  (`OncoPath waterfall::responseDurationTable`) and 57 promotion-debt hits, against 8 shipped
  from a call-level probe of which 6 were the benign conditional-row shape. Guide §6 "Enforce
  it"; the checklist item and the `create-function` / `release-review-function` templates now
  call the gate instead of the grep. **Known blind spot, documented at every copy:** a loop index
  over a fixed-length result (`for (i in 1:nrow(res)) addRow(rowKey = i)`) is not a literal key,
  and that is precisely the shape this report named — a 0 here is not proof.

### A seed set for one bootstrap stayed set for the whole session

- **Failure mode:** every analysis in a jamovi session runs in one R process. `agreement` and
  `lassologistic` called `set.seed(seed_val)` and never restored the RNG state, so the next
  analysis the user added — resampling without a seed of its own, because it had no reason to —
  drew from a deterministic stream and returned the same "random" bootstrap CI on every run.
  Nothing errors; the numbers just stop being random. One module was using three idioms at once:
  `withr::local_seed()`, a hand-rolled `.Random.seed` save/restore, and the bare call.

- **Detection signal:** the library reviewer (`2026-09-16 meddecide` [LOW]). No local check, and
  no rule anywhere — the response filed at the time cited the review guide for a section that
  did not exist.

- **Prevention rule:** seed scoped to the function — `withr::local_seed()` — never globally;
  and show the seed beside any result that depends on it. Guide §28; enforced by
  `check_bare_set_seed` (WARN, 0 shipped across all five modules), which blanks strings and
  comments first so generated R code in an `.asSource()` template is not a false hit.

---

## 2026-09-22 — `prune_imports` was an unchecked standing order

### A config list deleted dependencies the code still needed, and only users found out

- **Failure mode:** `prune_configured_module_imports()` deletes each configured package from a
  generated submodule's DESCRIPTION **unconditionally** — the list says "remove P" and P is
  removed, whether or not the module still needs it. It exists because
  `sync_namespace_with_description()` is add-only: nothing else can ever remove a stale Import
  from a sibling repo's persistent DESCRIPTION. That makes every entry a claim about the code
  that silently expires the moment a newly shipped analysis starts using the package.
  It expired once already: `magrittr` was pruned from OncoPath (2026-09-16), `%>%` vanished
  from the generated DESCRIPTION, and `waterfall` could not run in jamovi at all.

- **Detection signal:** none at the time. Since then three checks in `verify_module()` block
  the module before install (undeclared `pkg::`, "prune_imports still imported", bare-symbol
  resolution) — but all three run *after* apply, prepare and document, i.e. after the sibling
  working tree has been rewritten, and all three are skipped entirely under
  `modes$extended: false`, which still lets the prune itself run. The user's question — "if I
  add another function they may need, doesn't that cause a problem?" — was the real signal.

- **Prevention rule:** a standing instruction is re-derived from reality on every run, as early
  as the data allows. `prune_conflicts()` (`_updateModules_utils.R`) now re-checks every entry
  at **plan** time against the umbrella sources the module is about to ship, so a stale entry is
  a plan error that `--dry-run` reports before anything is written. A `requireNamespace()`-gated
  use counts as a use: jamovi installs Imports and never Suggests, so pruning a guarded package
  does not make the capability optional, it makes it dead. Measured against the real config, all
  17 current entries across four modules are clean — the guard costs nothing today.
  Its limits are stated in its own comment: it cannot see the `magrittr` shape itself (a bare
  symbol with no tag names no package, so no source scan can find it); that class stays with the
  bare-symbol check in `verify_module()`, which has a real NAMESPACE to resolve against.
  Secondary fix: the "prune_imports still imported" message used to say *"remove its
  @import/@importFrom tag"* — advice that is exactly backwards when the config is the stale side.
  It now names both remedies and says not to assume the config is right.
  Tests: eight cases in `tests/testthat/test-update-modules-plan.R`, plus the OncoPath audit
  test, whose pinned `c("cluster", "tidyr")` had already gone stale against the working tree and
  is now the invariant (`prune_conflicts()` returns nothing) plus the one literal worth keeping:
  `magrittr` must never enter that list.

- **What the adversarial review of the new guard found (65 agents, 25 confirmed findings).**
  Two mattered here. (1) A `pkg::` call in a **formals default** — `function(x, engine =
  DescTools::CCC)` — was invisible: formals are a pairlist, not a call, so the walker stepped
  over them. That was a hole in `scan_r_package_usage` itself, so it blinded the new plan guard
  AND the long-standing `pkg::`-declaration check in `verify_module()`. Fixed in the walker, so
  both gain at once; all five submodules stay clean and all 17 prune entries still pass. Trap
  worth remembering: a parameter with no default is the empty symbol, and `for (d in
  as.list(formals))` raises *"argument 'd' is missing, with no default"* — index straight into
  `is.call()`, never bind it. (2) A grep implementation of this guard would have been wrong:
  over all umbrella `R/`, 15 of 17 entries have a `P::` hit (the umbrella carries every draft),
  and even scoped to shipped files, `robustbase` and `psych` hit **comment lines only**. Parsing
  with `keep.source = FALSE` is what makes the guard usable; there is a regression test for it.

---

## 2026-09-22 — library audit round 5 (OncoPath): an inferred cause, believed for ten months

### Users saw `attempt to apply non-function` and we blamed the wrong object

- **Failure mode:** `jmvcore::Group$insert(index, item)` has no bounds check. For any index above
  `length(items)` it evaluates `.items[index:length(.items)]`; R's `:` counts DOWN, so both slices
  run off the end and the results tree fills with `NULL`. The next traversal calls
  `NULL$asProtoBuf()` — which is exactly `attempt to apply non-function`, arriving through the
  serialization path. Measured on jmvcore 2.7.38 against a real `waterfall` run: 21 items,
  `insert(999,)` → 1978 items / 1955 `NULL`s; `insert(22,)` → 1 `NULL`. **A `jmvcore::Html` at the
  same index fails identically** — the element type is irrelevant. `insert(1, ...)` into an *empty*
  group is the same bug (`1:0` is `c(1, 0)`).

  What we concluded instead, in 2025-12: *"ALL dynamically inserted `jmvcore::Notice` objects cause
  serialization errors."* `R/survival.b.R` had ten notices — nine at index 1 or 2, one at 999.
  Removing the `insert(1, ...)` did not help (the 999 was still live), removing all ten did, and
  the wrong lesson was drawn from the difference. The claim had in fact been written into
  `CLAUDE.md` as mechanism on 2025-11-16, **six weeks before the incident it purports to explain**,
  and six later write-ups in `tests/*.md` each cite `CLAUDE.md` as their authority. None tested it.
  Cost: `jmvcore::Notice` was abandoned for hand-rolled HTML — **80 `.addNotice()` helpers,
  1,408 call sites, 0 uses of the native element** — and the false mechanism propagated into
  `CLAUDE.md`, three guides, five command files, a template library and a code breadcrumb the
  jamovi library reviewer reads.

- **Detection signal:** the library reviewer (`2026-09-22 OncoPath` [LOW]) — correcting *their own*
  earlier advice, and reading our breadcrumb to do it. Every local check missed it because nothing
  tested the claim: it was documentation agreeing with itself. `.claude/commands/fix-notices.md`
  had taught `self$results$insert(999, n)` since 2025-11-14, and the pattern spread to 321 call
  sites at index 999 before the first crash.

- **Prevention rule:** an inferred cause is labelled as inferred until it is measured, and a fix
  that removes N things at once has not identified which one mattered. Enforced by
  `tools/release_gate.py` `check_sentinel_insert` (**FAIL**; 0 hits in the umbrella and all five
  siblings the day it was written) plus the corrected teaching sites; guide §13.

### A WARN that is red in every module is a broken check

- **Failure mode:** `check_news` warned that `NEWS.md` had no heading for the `DESCRIPTION`
  version, in all five siblings, forever. But `.github/workflows/release.yaml` publishes nothing at
  all for a four-component version, which is what the updater writes on every regeneration. Four of
  the five warnings were about a file the release pipeline never opens, and they buried the fifth —
  OncoPath at 1.0.83, genuinely about to publish a release whose body would read `Release 1.0.83.`
  It had already happened 14 times in 16 workflow-era releases.
- **Detection signal:** the reviewer supplied the consequence we had not traced (the extractor's
  `(^|[^0-9.])<version>([^0-9.]|$)` regex and its placeholder fallback). The gate itself had been
  reporting the symptom since 2026-09-18 and was skimmed, exactly as a permanently red line is.
- **Prevention rule:** a detector must ask the question that matches the thing that breaks. Rewritten
  to mirror the workflow's own cascade — silent on dev builds, and it names the placeholder body it
  would publish. 5/5 red → 1/5. Related: the heading must be written **before** the version bump,
  because the workflow skips a version whose tag exists, so a release cannot be re-cut.

### Fixing the third instance is not sweeping the class

- **Failure mode:** `diagnosticmeta` and `waterfall` greet a user with a red
  `ERROR: Variables required` the moment the analysis is opened, before anything has been chosen.
  Round 1 raised the fatal half of this class, round 2 the empty-state half; both were marked DONE.
  Round 2's fix moved the banners into a new `notices` channel and re-created them there
  (`0dbd3d348`), and `48b8edb13` — **one day before this audit** — fixed `swimmerplot` alone and
  wrote the reasoning the reviewer then quoted back at us.
- **Detection signal:** the reviewer, at three named sites. A class sweep found **7 empty-state and
  9 fatal-via-banner shipped hits** across the five modules — including `swimmerplot`'s own second
  instance, which the reviewer missed while holding swimmerplot up as the model.
- **Prevention rule:** guide §25, with the empty-state / fatal split and the two detector
  refinements (measured: 53% false positives without them, 0/15 with). Not gated yet, and the guide
  says why rather than shipping a noisy gate.

### Tabular data rendered as raw HTML ignores results theme and loses user interactions

- **Failure mode:** reference tables in `diagnosticmeta` were rendered inside HTML blocks using raw
  `<table style="...">` markup with fixed `#ddd` borders and light headers. They ignore jamovi's
  dark results theme, cannot be copied as LaTeX or tabular data (Copy outputs raw markup rather than
  a grid), and cannot be translated via `.()`.
- **Detection signal:** the reviewer (`2026-09-22 OncoPath` [MEDIUM]). The sweep found 97 shipped
  `<table>` blocks across five modules (33 computed, 25 static grids, 27 prose, 12 exempt help).
- **Prevention rule:** tabular data belongs in a `type: Table` result in `.r.yaml`, with static rows
  in `.init()` and computed values in `.run()`. Reserve `type: Html` solely for complex packages with
  mature HTML rendering engines (gt/gtsummary) or empty-state layouts. Guide §26.

### Module self-description contradictions propagate through separate authorship channels

- **Failure mode:** capability claims (RECIST v1.1 compliance vs adaptation) differed between
  `DESCRIPTION`, `README.md` and `jamovi/0000.yaml`; bug-report URLs pointed to different repositories;
  `diagnosticmeta.a.yaml` used a `|` literal block scalar so description lines were rendered with
  awkward paragraph breaks; example datasets shared identical descriptions.
- **Detection signal:** the reviewer (`2026-09-22 OncoPath` [LOW]).
- **Prevention rule:** single source of truth for repository URLs, folded `>` block scalars for
  analysis descriptions, distinct dataset descriptions, and aligned clinical standard qualifications.
  Enforced by `check_description_newlines`, `check_issue_urls`, and `check_dataset_descriptions` in
  `tools/release_gate.py`; guide §27.

### Declared-but-unused dependencies left behind after refactoring

- **Failure mode:** `stringr` remained declared in `DESCRIPTION` `Imports:` and `R/zzz_imports.R`
  after its sole call (`str_to_title()`) was removed in a refactor. The `@importFrom` tag hid the
  staleness from `R CMD check`, forcing every user install to resolve and load an unused package.
- **Detection signal:** the reviewer (`2026-09-22 OncoPath` [LOW]); `check_unused_imports` in
  `tools/release_gate.py` (which also found `psych`).
- **Prevention rule:** remove unused dependencies from `DESCRIPTION` and `R/zzz_imports.R`; guide §10.

---

## 2026-09-20 — routing an analysis out of a module took its imports with it

`Rscript _updateModules.R` stopped OncoPath at verify: `called but not resolvable from the
namespace: . (swimmerplot-html.R)`.

- **Failure mode:** `#' @importFrom jmvcore .` was never on `swimmerplot.b.R`. OncoPath got the
  import from `waterfall.b.R`, which carried the tag for the whole module. Suffixing waterfall's
  and ihcheterogeneity's `menuGroup` with `T` (the documented JamoviTest dev routing) left
  swimmerplot as OncoPath's only analysis, and the module namespace lost `.` — so every `.()`
  call in `swimmerplot-html.R` and `swimmerplot.b.R` would have died at run time with
  `could not find function "."`. Same class as the 2026-09-16 `%>%` audit: a bare symbol
  resolves only from the module's own namespace or its imports, and `Imports:` alone puts
  nothing in scope.
- **Detection signal:** the dependency guard in `verify_module()` — the only check that sees it.
  `devtools::load_all()`, the umbrella test suite and `R CMD check` all pass, because the
  umbrella namespace has `.` from twenty other `.b.R` files.
- **Prevention rule:** the `@importFrom` tag belongs on the file whose analysis uses the symbol,
  not on whichever sibling happens to ship alongside it today. Module membership is temporary —
  the `T`/`P`/`D` menuGroup suffixes move analyses between modules on a whim, and each move
  silently re-computes what the target namespace imports. Before trusting a module's namespace,
  run `Rscript --vanilla tools/submodule_smoke.R <sibling repo>`: it checks the *installed*
  namespace, which is the only place this shows up.

---

## 2026-09-21 — `swimmerplot`: what adversarial verification actually caught

Six agents were asked to REFUTE the twelve fixes rather than confirm them. Five refuted, and the
regression sweep came back major. Every one of the following was found by that pass, not by me.

### A fix can ship the very bug it is fixing, in a new spelling

- **Failure mode:** the fix for "a stale response row survives and the rates sum to 125%" introduced
  "a response category called `missing` collides with the no-response row and the rates sum to 62.5%".
  Both are the same defect - a row key that is not unique - and I wrote the second while fixing the
  first, because I reused `paste0("response_", x)` without asking what `x` could be.
- **Prevention rule:** when a key is built by concatenating a user-supplied string onto a prefix, ask
  what user value reproduces a reserved key. The fix is a sentinel the concatenation cannot generate,
  not a longer prefix.

### Two mechanisms for one invariant means one of them is dead

- **Failure mode:** I added a reset at the top of `.run()` AND a prune inside `.updateSummaryTable()`,
  for the same guarantee. The reset runs first and always, so the prune's "has anything gone stale?"
  test was always true, and it rebuilt the five rows it had just been given on every single run. My
  regression test passed only because it called the method directly and skipped the reset.
- **Prevention rule:** after adding a guarantee in one place, re-derive whether the other place can
  still observe the state it was written for. And when a test has to bypass the normal entry point to
  exercise the code it covers, that is evidence the code is unreachable, not evidence of good isolation.

### The obvious idempotent operation is not always safe

- **Failure mode:** `deleteRows()` before a rebuild loop looks perfectly idempotent. jmvcore's
  implementation clears `.rowKeys` and `.rowCount` but leaves `.rowNames` untouched, so rebuilding to
  an EMPTY set leaves phantom row names with no keys, and `fromProtoBuf` indexes out of bounds.
- **Prevention rule:** read the library method you are relying on for idempotence. Here the answer was
  to not call it at all on the common path - compare the current key set to the wanted one and rebuild
  only on a difference, which also removes the cost from every repeat.

### A house rule beats a general principle, and a test is where the house rule lives

- **Failure mode:** I split a translated string to get markup out of the message catalog - a good
  general principle - and thereby reverted a fix that a standing test exists to protect. This module's
  rule is that `.()` wraps a COMPLETE sentence; a whole-sentence template with markup and a `{message}`
  placeholder satisfies it, and a two-word fragment plus loose tags does not. Worse, I had written my
  own test asserting the opposite, so the repo contained two tests that could not both pass.
- **Prevention rule:** before applying a general principle to a repo, grep the test suite for the thing
  you are about to change. If a test names the exact string, that test is the specification. And when
  two of your own tests disagree, the older one guarding a documented reviewer finding wins.

### Auditing names is not auditing effects

- **Failure mode:** I validated the example script's argument NAMES against the schema, declared it
  fixed, and shipped a file where eight calls still rendered nothing because they supplied an event
  variable without the boolean that switches event markers on - under headings promising an adverse-event
  timeline. The names were all real. A separate example titled "Date/Time Format Handling" passed
  `timeType = "raw"` and numeric columns, never touching the dataset's actual dates.
- **Prevention rule:** for examples, "it parses" and "the arguments exist" are the weakest checks
  available. Execute the file and assert on the OUTPUT - that events exist, that the dates path ran -
  because an example's job is to demonstrate an effect, not to survive argument matching.

## 2026-09-21 — `swimmerplot`: what a five-lens review found that three fix passes did not

23 findings, 23 held under adversarial verification. The three previous passes had closed 60 findings
in the same file. What made these different is worth recording.

### A helper that returns "the natural unit" is a trap the moment two callers differ

- **Failure mode:** `.asNumericTime()` returned each class's own epoch unit - days for `Date`, seconds
  for `POSIXct`. Every one of its six callers compares a start against an end, so a `Date` start with a
  `POSIXct` end compared 18262 against 1583020800. Person-time came out 104,106,728 months beside a
  correct mean duration of 2.5, silently, because the two neighbouring estimators build a
  `lubridate::interval` on the original objects and are immune.
- **Prevention rule:** a conversion helper feeding comparisons must return ONE scale, not each input's
  preferred one. And when two functions compute related quantities by different routes, feed them the
  same normalised input - the fact that only one of them was wrong is what made this invisible.

### Two code paths doing the same job, only one of them defensive

- **Failure mode:** `.processEventMarkers` filters markers to the patient's window and raises a notice
  naming what it dropped. `.processMilestones`, written for the same kind of data, never compared a
  milestone to the timeline at all - and the module's own test dataset has 13 of 49 outside it.
- **Prevention rule:** when two sibling paths handle the same shape of input, diff their guards, not
  just their outputs. The asymmetry is the finding; neither path looks wrong on its own.

### A fix can be correct and still ship the wrong rows

- **Failure mode:** I capped an export at 500 rows and wrote a note saying "in the order the plot uses".
  Both true in isolation - but `.applySorting` reverses the factor levels because ggplot draws level 1
  at the bottom, so `[1:500]` took the plot's BOTTOM 500. With the default longest-first sort, the 100
  longest-followed patients were exactly the ones dropped.
- **Prevention rule:** when you truncate an ordered collection, assert which END you kept against the
  thing the user sees, not against the data structure. One `identical(export, head(rev(levels), 500))`
  would have caught it the day it was written.

### Reconciliation is a property of the page, not of a function

- **Failure mode:** six separate findings were all the same shape - two numbers on one screen that
  cannot both be right under one reading. Mean Duration times n against Total Person-Time. Person-time
  rows summing to less than the total. "Most common response CR (37.5%)" above "No recorded response
  62.5%". A group note printing 0% beside a warning saying rates were withheld. Every individual
  function was correct.
- **Prevention rule:** review the rendered OUTPUT as a reader, not the functions as an author. Add the
  arithmetic check a sceptical clinician would do - do the rates sum, do the rows add to the total, does
  the prose agree with the table - because no unit test on a single method can fail for this.

### The expensive line is rarely where you would look

- **Failure mode:** a data.table fast path, added for speed, split its own finished one-row-per-patient
  aggregate into n one-row tables so that a shared `bind_rows()` could put them back together. That was
  70% of every large run; 10,000 patients took 92 seconds.
- **Prevention rule:** profile before optimising and after adding a "fast path" - and be suspicious of
  any code that converts a result into the shape a later shared step expects. The fix was deleting one
  line and guarding another.

## 2026-09-21 — `swimmerplot`: auditing the audit

### A crosswalk that checks one level of a document proves nothing about the others

- **Failure mode:** I reported "zero citations" for an analysis that had six. My check walked
  `items[*].refs` and the `.a.yaml` root, and never looked at the `.r.yaml` document root, where the
  analysis-level `refs:` block actually lives. The finding survived because the output said `refs=0`
  for all 18 items, which is true and irrelevant. An independent reader found it in minutes.
- **Prevention rule:** when a schema allows a key at more than one level, enumerate the levels before
  concluding it is absent anywhere. And state the shape of the check in the finding itself — "no item
  carries refs" is a claim I could have falsified; "zero citations" is the one I could not, because it
  hid the assumption.

### The guard that fits the neighbouring block is not automatically the right guard

- **Failure mode:** `advancedMetrics` accumulated duplicate rows because it lacked the `rowCount == 0`
  guard that `summary` has four lines above it. The obvious fix — copy the guard — would have been
  worse than the bug: `summary` has five fixed rows, while `advancedMetrics` has 0, 2, 4 or 6 depending
  on two options, and `.run()` fills them with `setRow()`, which *rejects* a missing key. A frozen row
  set would abort the analysis instead of merely duplicating rows.
- **Prevention rule:** before copying a guard from adjacent code, ask what invariant it protects and
  whether this data has the same one. "Fixed set" and "option-dependent set" need different mechanisms
  — `rowCount == 0` for one, `deleteRows()` for the other.

### Retiring a channel is cheaper than keeping two in agreement

- **Failure mode:** severity messages lived in three places — the notices panel, an `Html` item toggled
  with `setVisible`, and the instructions panel. Each had its own reset path, and the notices panel
  never mentioned the other two. The narrow fix is to emit the missing warnings in both places; that
  leaves two reset paths and two chances to drift.
- **Prevention rule:** when the same category of content has two homes, delete a home rather than
  synchronising them. Here it also removed every `setVisible(FALSE)` from the file, so the house rule
  that it must never signal failure is now satisfied by construction instead of by review.

### An example nobody runs is not documentation

- **Failure mode:** the shipped worked example called the analysis 19 times, and 17 of those calls
  passed argument names that have never existed — plus six impossible enum values. It had drifted
  through at least one option rename with nothing to catch it, because no test executes it.
- **Prevention rule:** validate example scripts against the generated wrapper signature, not by eye —
  option names and enum LEVELS both. The cheapest version is a parse of every `fn(...)` call in
  `inst/examples/` against the `.a.yaml`; the honest version executes the file.

## 2026-09-20 — `swimmerplot`: the last mile is still the product

### A definition that is 80% right is a definition that is wrong

- **Failure mode:** the glossary said PD is a ">=20% increase in sum of target lesion diameters". Every
  word is in RECIST 1.1 - and the definition is still wrong, because it omits the nadir as reference,
  the 5 mm absolute minimum and new lesions. A reader who knows RECIST sees nothing amiss; a reader who
  does not now has a rule that misclassifies patients. SD had the same shape, and PR and SD/PD use
  DIFFERENT references, which the panel never mentioned.
- **Prevention rule:** for any clinical definition shown to users, quote the source section and check
  each clause against it, including the reference point. Then cite it in the panel, so the next reader
  can do the same check in ten seconds instead of trusting the paraphrase.

### "Missing" and "not reached" are different facts

- **Failure mode:** the follow-up CI was formatted only when BOTH bounds were non-NA. For a reverse
  Kaplan-Meier the upper bound usually is not reached, so the common case printed nothing and the lower
  bound - the informative half - was destroyed by a guard written for "no interval at all".
- **Prevention rule:** an NA in a statistical result is a value with a meaning, and the meaning differs
  by position. Format each bound separately and give the unreached one its conventional name ("NR"),
  rather than testing the pair and discarding both.

### A number that is a function of its neighbour is noise, and a stratification can be a bias

- **Failure mode:** "Follow-up Density" is 100/Mean Time in the same row - a second column presenting
  one column's information as if it were a finding. Worse, the table splits follow-up by BEST overall
  response, which a patient can only earn by surviving to be assessed: the textbook guarantee-time bias,
  presented without a word of caution in a clinical tool.
- **Prevention rule:** before adding a derived column, check whether it is invertible from one already
  present; if it is, it needs a reason to exist beyond convenience. And any table that stratifies
  outcome by a post-baseline achievement needs the bias named on the table, not in documentation.

### The option key is not the word

- **Failure mode:** `self$options$timeUnit` - "months" - was interpolated into sixteen translated
  sentences. Each sentence was translated and each unit stayed English, which is invisible in
  development and to every English-speaking reviewer.
- **Prevention rule:** an enum key that reaches a user-visible string needs a `switch()` of translated
  words. The generic form: anything crossing from configuration into prose gets translated at that
  boundary, and the raw key continues on to the library that needs it.

## 2026-09-20 — `swimmerplot`: measure the library before designing around it

### The error the user sees is the one thrown last, not the one that matters

- **Failure mode:** text that is not a number became `NA` in `as.numeric()`, the NA rows were removed by
  a validity filter three steps later, and the filter reported what IT knew: "end times are >= start
  times". Every layer behaved correctly and the user was told to check an ordering that was never the
  problem. The same shape appeared twice more - unparseable dates reported as "missing", and a
  stop-the-analysis branch whose only notice was "Time units".
- **Prevention rule:** diagnose at the conversion, where the original value is still in hand, and quote
  it. A coercion that can produce NA is a place where information is destroyed; count what it destroyed
  before moving on. Downstream a missing value has no history, and any message built from it will be
  about the wrong thing.

### Benchmark the API before you redesign around it

- **Failure mode:** a 2000-patient export took 135 s. The tempting conclusion is that the loop or the
  values are expensive. Timing a BARE jmvcore Table showed 250/500/1000 `addRow()` calls costing
  2.1/8.3/32.9 s with no values at all - quadratic, in the library, and `setRow` on pre-added rows is
  identical. That ruled out three "optimisations" that would have changed nothing.
- **Prevention rule:** before optimising code that calls a framework in a loop, time the framework call
  on its own with the work removed. Here it turned an open-ended performance project into a five-line
  cap, and it is the same measurement that justifies the cap to the user.

## 2026-09-20 — `swimmerplot`: the figure is an output too

### Normalising in the consumers instead of at the source

- **Failure mode:** five different places called `.normalizeResponse()` on the way into a table, and the
  plot - which never called it - was left colouring by the raw factor. The result was a figure whose
  legend disagreed with every table beside it, in a way no table-level test could catch.
- **Prevention rule:** normalise once, where the column is created, and give the normalised form its own
  name. If several consumers each normalise for themselves, the one that forgets is invisible, and the
  cost of finding it is a visual diff.

### A catch-all around a renderer hides the error it was written for

- **Failure mode:** `scale_color_manual()` with 8 values throws at build time on 9+ levels. The renderer
  wrapped plot construction in a fallback, so the user got the simplified plot with no message - the
  option they had just chosen destroyed the figure and reported success. The audit found it only by
  calling `ggplot_build()` directly.
- **Prevention rule:** a fallback that swallows an exception must record what it swallowed, and a fixed
  palette must be checked against the data's cardinality before it is applied, not after. When testing a
  renderer, build the plot - returning TRUE proves nothing, since that is exactly what the fallback does.

### Sorting is not the same as displaying

- **Failure mode:** `.sortPatients()` computed a correct order and set it as the factor levels. ggplot
  puts level 1 at the BOTTOM of a discrete y axis, so all four sort orders were displayed upside down
  for as long as the feature has existed. Every unit test of the ordering passed, because the ordering
  was right.
- **Prevention rule:** when an ordering exists to be looked at, assert it on the rendered axis labels,
  not on the data structure. `rev(panel_params$y$get_labels())` gives top-to-bottom, which is what the
  reader sees and what the option promises.

## 2026-09-20 — `swimmerplot`: one option, one thing

### A shared gate couples features that have nothing to do with each other

- **Failure mode:** `.advancedMetricLabels()` opened with `if (!personTimeAnalysis) return(character(0))`
  and then appended ORR and DCR inside it. Written that way the coupling is invisible - the response
  rates are right there under a `responseAnalysis` test - but the outer guard had already decided. Two
  unrelated features shared one switch, and the interpretation text was gated separately again, so the
  page could describe a table it had just suppressed.
- **Prevention rule:** an early `return()` at the top of a function that serves more than one feature is
  a coupling, not a guard. Give each family its own predicate (`want_pt`, `want_resp`), and check that
  every consumer of a feature - table rows, table population, interpretation paragraph, syntax - is
  gated on the same one. The test is a truth table over the options, not a single happy path.

### Ask the option, not the data structure

- **Failure mode:** the group test guarded on `"response" %in% names(patient_summary)`. But
  `.summarizeByPatient()` always emits that column, filled with NA when no response variable was chosen,
  so the guard never fired and the table published "A: 0 of 4 responded (0.0%)" for data that records no
  responses whatsoever. The structure said yes; the user had said no.
- **Prevention rule:** to find out what the user asked for, read `self$options`. A column's presence
  answers a different question - whether a code path upstream created it - and helper functions that
  build a fixed schema make the two answers diverge silently.

### An empty result needs a reason, not just an absence

- **Failure mode:** five `return()` statements ended `.updateGroupComparisonTests`,
  `.updateMilestoneTable` and `.updateEventMarkerTable` early, leaving a visible table with zero rows.
  In the DEFAULT configuration two of them were empty on every run. A reader cannot distinguish
  "nothing to report" from "this is broken".
- **Prevention rule:** pair `visible:` with the reason the item can be empty. Option-driven emptiness
  belongs in the `visible:` expression, where jamovi hides the item without a run; data-driven emptiness
  belongs in a table note written at the point of the `return()`, where the reason is still in scope.

## 2026-09-20 — `swimmerplot`: a filter without a count is a silent data loss

### Every filter needs a counter on the other side

- **Failure mode:** three separate places removed data and said nothing - events outside a patient's
  window, milestone slots above "Maximum milestones", and milestone slots with a blank name. Each read
  as correct defensive code in isolation. What made them bugs is that the surviving rows were then used
  as the denominator, so an event table with three Deaths deleted reported "Scan 4 (80%)".
- **Prevention rule:** when you write a `keep <- ...` filter, write the count of `!keep` in the same
  commit, with the reasons broken out. If the filtered result feeds a percentage, the disclosure also
  has to say which denominator the percentage uses. A filter is a claim about the data; an uncounted
  filter is an unfalsifiable one.

### "Patients" in a message is a unit, and units have to be checked

- **Failure mode:** `.validateClinicalData` ran `sum(is.na(response))`, `length(duplicated(id))` and
  `which(durations > limit)` over a frame with one row per EPISODE, then printed every count as
  "patients". Beside it the summary table counted patients properly, so the page contradicted itself in
  the default configuration for any longitudinal dataset - which is what a swimmer plot is for.
- **Prevention rule:** in multi-row-per-subject data, treat every `nrow()`, `sum(is.na(...))` and
  `duplicated()` as a unit error until proven otherwise. Making each message name its denominator
  ("for 1 of 3 patients") is the cheap fix that makes the next one self-evident, and it disposes of the
  "1 patients" plural at the same time.

### Resolve identity once, before the loop

- **Failure mode:** the milestone loop took the slot's label from `self$options[[name_opt]]` at three
  different points inside the body. That made a blank name a skip condition rather than a fallback, and
  made two slots sharing a name indistinguishable by construction - the table grouped on the label.
- **Prevention rule:** compute the identity of each item (its key, its label) once before iterating, in
  code that can see all the items at the same time. Collisions and blanks are only visible from there;
  inside the loop each iteration looks perfectly reasonable.

## 2026-09-20 — `swimmerplot` display modes: a coordinate is not a statistic

### The same number means different things in different coordinate systems

- **Failure mode:** milestone and event tables called `as.numeric()` on the value the plot draws at. In
  relative mode that value is a duration and the table was right; in absolute mode it is a position on
  the study-time axis and the table published it as "Median Time". Nothing in the code was obviously
  wrong - each half was correct about its own coordinate system, and only the pair was a bug.
- **Prevention rule:** when a quantity is reused for drawing and for reporting, name the coordinate
  system in the conversion function and convert once, there. The invariance test is the cheap oracle:
  the same data in every display mode must give the same statistic, and a hand-computed reference says
  which one. Here it also exposed that dates and raw numbers had silently disagreed for years.

### A guard written for one special case was really about a general property

- **Failure mode:** median/protocol reference lines were suppressed `if (is_date_scale)`. The author was
  right that date axes cannot carry a duration line, but the actual property is "does this axis measure
  duration from each patient's own start" - which raw absolute times also fail, and which equal start
  times satisfy even in absolute mode. Two thirds of the truth table were wrong.
- **Prevention rule:** when a guard names a data TYPE, ask what property of that type it is standing in
  for, then test the property. `is_date_scale` became `.isDurationAxis()`, and the case it had been
  over-rejecting (everyone starts at 0) came back for free.

### Converting to a unit and then subtracting is not the same as subtracting and then converting

- **Failure mode:** relative display rewrites each time as `time_length(interval(anchor, t), "months")`.
  Person-time then subtracted two of those. But a calendar month measured from the anchor is not the
  same length as one measured from the episode's own start, so the identical dataset reported 3.98
  months relative and 4.02 absolute - and an earlier fix in the same function had already patched one
  symptom of this without finding the cause.
- **Prevention rule:** calendar arithmetic does not distribute over subtraction. Keep the original
  Date/POSIXct values and measure the interval you actually want; convert to a unit last, once. When a
  display option can change a reported number, that is the whole bug - test the invariance directly
  rather than the number.

## 2026-09-20 — `swimmerplot` follow-up: the answer depended on how the file was sorted

### Two sites deciding the same thing, one of them by row order

- **Failure mode:** a patient's censoring status was read with `tail(...)` / `[length(...)]` - the last row
  in storage order - while the arrow marking that same patient's ongoing treatment was positioned with
  `which.max(end_time)`. For anyone with more than one episode the two could disagree, and re-sorting the
  identical rows changed the median follow-up. Three sites made this decision (arrow, data.table summary,
  base summary) and each had its own spelling of it.
- **Prevention rule:** when the same fact is derived in more than one place, the duplication is the bug
  before any individual line is. Extract one helper and route every site through it, even when only one of
  them is visibly wrong - the others are the next report. The test that proves it is a permutation test:
  same rows, different order, same answer.

### A vacuous test passes for the same reason the bug hides

- **Failure mode:** my first regression test gave its two patients identical follow-up times, so swapping
  their statuses was a symmetry and the test passed against the *unfixed* file. It looked like a green
  guard and guarded nothing.
- **Prevention rule:** run every new regression test against the pre-fix file before believing it. When it
  passes there, the fixture is degenerate, not the fix redundant - here the two ends had to differ (12 and
  20) so the correct and incorrect rules give different numbers (16 vs 15).

### `NA` fails the positive test, so it silently joins the other arm

- **Failure mode:** `status %in% "censored"` is `FALSE` for a missing value, and `as.numeric()` of that
  turned every patient with no censoring value into a completed event in the reverse Kaplan-Meier, biasing
  the median down. Two separate validity checks ran over the same column and neither counted them.
- **Prevention rule:** a two-arm classification needs three arms in the code. Test for each arm explicitly
  and route what matches neither to an exclusion you report, rather than letting a `FALSE` decide it.

### A computed explanation with no consumer is a bug that has already been diagnosed

- **Failure mode:** the follow-up estimator returned a `reason` field explaining which of two things had
  gone wrong ("nobody censored" vs "the curve never reaches 50%"). Nothing anywhere read it, and the label
  said "no censoring information" - which was not true, since the user had supplied a censoring variable
  and every value in it was understood.
- **Prevention rule:** grep every field a helper returns for a consumer. A field with none is either dead
  weight to delete or, as here, an answer the user needed and never saw.

## 2026-09-20 — `swimmerplot` group comparison: an effect size with no direction is not a result

### Determine an orientation empirically; do not reason about it

- **Failure mode:** the reported odds ratio named neither group. Fixing that meant knowing which way R's
  `fisher.test` points on a table of rows = groups, columns = (non-responder, responder). Rather than reason
  it out, I built a table with a known 8/10-vs-2/10 asymmetry and compared the returned estimate against both
  candidate hand-computed ratios. It is row 2 relative to row 1.
- **Prevention rule:** for any library function whose output has an orientation - odds ratios, differences,
  contrasts, reference levels - determine it with a deliberately asymmetric fixture before writing the label.
  A label that names the direction is worse than no label if the direction is wrong.

### A fixed orientation creates cases that the loose version hid

- **Failure mode:** forcing the outcome column to `factor(levels = c(FALSE, TRUE))` - necessary so the table
  always has a known shape - meant a cohort where every patient responded now produced a 2-column table with
  one empty column, passing the old `ncol >= 2` guard and running a meaningless test (p = 1, OR 0 or Inf).
  Previously `table()` returned one column and the guard rejected it by accident.
- **Prevention rule:** when you replace an implicit guard with an explicit shape, re-derive what the guard
  was actually excluding. Here the real condition is "both outcomes and both groups are represented", which
  now has its own predicate rather than being a side effect of how `table()` drops empty levels.

### Test assertions about strings break on improvements to those strings

- **Failure mode:** two existing tests matched `"OR = "` literally and failed the moment the label gained its
  direction, although the behaviour had strictly improved. A third failure was mine: I asserted a 1200-patient
  run and a 120-patient run produce identical labels, which is false and should be - the larger sample gives a
  tighter confidence interval.
- **Prevention rule:** assert the guarantee, not the rendering. Match the direction and the presence of an
  interval; compare point estimates across code paths, never whole formatted strings whose content legitimately
  depends on n. And when a reciprocal is checked against a 2-dp label, size the tolerance to the rounding
  (1/13.25 = 0.0755 prints as 0.08 - a 6% gap that means nothing).

## 2026-09-20 — `swimmerplot` response rates: count the denominators before fixing any of them

### Reconcile ALL the denominators, or you have only moved the inconsistency

- **Failure mode:** one results page reported response with five different denominators — per-category rates
  over the non-missing patients, ORR/DCR over the CR/PR/SD/PD subset, the Fisher test over a third cohort,
  "Study included N patients" over everyone, and a validation percentage over episode ROWS labelled
  "patients". The audit named three; an exhaustive site map found five.
- **Prevention rule:** before changing a denominator, enumerate every site that prints a count, a percentage
  or an N derived from the same concept — including the narrative sentences and the export. Fixing the three
  that print a *rate* would have left "Study included 12 patients ... ORR 33.3% (4/12)" beside a validation
  warning quoting a percentage of episodes. The cheap way to make a page auditable afterwards is to print
  `n/N` in each row label; then a reader reconciles it by addition instead of by trusting the software.

### Read the standard, do not recall it

- **Failure mode:** the previous pass had deliberately chosen the "evaluable" denominator and written a test
  to pin it. RECIST 1.1 section 4.9.1 says the opposite in as many words: conclusions "should not be based
  on a selected 'evaluable' subset", and NE is one of the five assigned outcomes rather than an exclusion.
- **Detection signal:** a reviewer fetched the guideline PDF and quoted the paragraph, rather than relying on
  recollection of common practice.
- **Prevention rule:** when a statistical default rests on a published standard, quote the standard verbatim
  in the code comment and in the test. A test that pins a deliberate-but-wrong choice is harder to overturn
  than no test, because the next engineer reads it as settled.

### Printed percentages do not have to add up, and should not be asked to

- **Failure mode:** after re-basing the rates, CR 16.7% + PR 16.7% = 33.4% sat beside an ORR of 33.3%. Each
  percentage is rounded independently; nothing is wrong, but a reader cannot tell that from the page.
- **Prevention rule:** never promise additivity of rounded percentages. Print the counts, and say in the note
  that the percentages round independently while the counts reconcile.

### A rank function cannot honour a time rule it was never given the times for

- **Failure mode:** best-overall-response took a bare vector of labels and picked the best rank, so an
  assessment recorded after progression won. Adding "stop at the first PD" required passing the episode
  times as well — without them the truncation would have depended on row order, which is the same class of
  defect in a new place.
- **Prevention rule:** when a rule is temporal ("up to progression", "the latest", "first after baseline"),
  the function implementing it must receive the ordering key as an argument. If it cannot, it is not
  implementing the rule, it is implementing row order.

## 2026-09-20 — `swimmerplot`: an untyped NA, and a convention read backwards

### `NA` is logical, and data.table will not mix it with your numbers

- **Failure mode:** a `by=` aggregation seeded a per-group value with bare `NA`. Every group whose source
  values were all missing returned logical; every other group returned double. data.table rejects that with
  "Column 6 of result for group 2 is type 'double' but expecting type 'logical'", the outer handler turned it
  into "Error in Swimmer Plot Analysis", and the user got an empty results pane. One blank cell in a
  1001-row dataset did it; at 999 rows the slow path ran and nothing happened.
- **Detection signal:** the audit's own reproduction, re-run this session. Note the end-to-end call did NOT
  throw — the error was caught and rendered as a notice — so a test that only asserts "no R error" passes
  while the analysis produces nothing. The test written here asserts the plot state EXISTS.
- **Prevention rule:** inside a data.table `j` expression, every sentinel must carry the column's type:
  `x[NA_integer_]`, `NA_character_`, `NA_real_` — never bare `NA`. The giveaway in this file was that the
  response sentinel was already `NA_character_` and never crashed, while its two neighbours were not.

### Never infer which value means "event" without saying so

- **Failure mode:** the censoring classifier sent every non-zero number to "event". A column coded 1/2 —
  `survival::Surv`'s own convention — therefore contained no censored patients at all, so the reverse
  Kaplan-Meier was abandoned, the median follow-up was computed from observed durations instead, and it came
  out about half the true value. Nothing was printed. Yes/No and TRUE/FALSE "ongoing" flags have the same
  hazard with the opposite polarity.
- **Detection signal:** comparing the module's median follow-up against `survival::survfit` on the same ten
  patients under both codings: 30 vs 15.
- **Prevention rule:** 0/1 is the only numeric coding that may be assumed silently. Recognise {1,2} as the
  survival convention explicitly, and DISCLOSE whichever reading was used — a follow-up figure that halves
  when the coding is misread is not something to leave to inference. Where the polarity genuinely cannot be
  known (an "Ongoing" flag), ask the user rather than guessing better.

## 2026-09-20 — `diagnosticmeta` deferred findings: a zero-length value is not an error

### `sprintf()` with a zero-length argument returns `character(0)` and takes the whole panel with it

- **Failure mode:** a new sentence in the Analysis Summary read `private$.pooled_spec_pi`, a private field
  that an earlier pass **in the same session** had deleted as write-only. R6 returns `NULL` for a field that
  is not there, `sprintf()` given a zero-length argument returns `character(0)` without warning, that value
  flowed into the panel's final `sprintf`, and `setContent(character(0))` wrote nothing. The Analysis Summary
  went from 3,783 characters to 0 with no error, no warning and no notice - the analysis looked like it had
  simply chosen not to render that panel.
- **Detection signal:** a verification script that measured the panel's character count, then a bisect of the
  working file against the previous saved copy. Nothing in the test suite caught it, because no test asserted
  the summary was non-empty.
- **Prevention rule:** deleting a write-only field is safe only until someone writes the reader. When a later
  change needs a value that was removed, restore the field rather than reaching for whatever is in scope —
  and guard every element a `sprintf` interpolates, not just the one the branch tests. The generalisable
  check: a panel whose content can vanish deserves a test that asserts its length, not only its wording.

### A source-scraping test pins syntax, so a legitimate refactor breaks it

- **Failure mode:** a test asserted the meta-regression error handler by regex-matching the exact
  `sprintf(.("%s meta-regression failed"), measure)` spelling. Splitting that title into two whole sentences
  for translation — a required i18n fix — broke the test although the behaviour was unchanged and improved.
- **Prevention rule:** when the only way to test a defensive path is to read the source, assert the CONTENT
  it must contain (the framing sentence, the newline strip), never the call shape. State in the comment that
  it is a source assertion and why the runtime path is unreachable.

### `format(x, big.mark = ",")` silently does nothing in this package

- **Failure mode:** a new note printed "1789 participants" instead of "1,789". The package imports jmvcore,
  whose `format()` masks `base::format()` and ignores `big.mark` — no error, just an unformatted number.
- **Detection signal:** the regression test written alongside the fix asserted the formatted string and failed.
- **Prevention rule:** always write `base::format()` for number formatting in this codebase. This is the
  second time the masking has bitten; the test that caught it existed only because the fix was written with
  its assertion at the same time.

### Fixing a finding can reopen one the same session closed

- **Observation, not a failure:** removing the write-only `.pooled_spec_pi` was correct when nothing read it,
  and restoring it was correct once the copy-ready summary needed both margins. The lesson is not "do not
  clean up" — it is that a cleanup and a feature landing in the same session interact, so re-run the full
  suite after each batch rather than at the end.

## 2026-09-20 — reviewing the fix pass: most of the new defects were in the fixes

Six review lenses over the audit-fix diff, each finding put to a skeptic. Nine survived; seven were
introduced by the fix pass itself. The lesson is not "review your work" - it is what kind of defect a
fix pass produces.

### A guard applied at one of two identical sites

- **Failure mode:** the aliased-slope crash (`cf[2, 3]` on a one-row coefficient matrix) was found, fixed
  and commented on the publication-bias test path. The funnel renderer refits the same model on the same
  data and was left indexing row 2 - and unlike the test path it has no `tryCatch`, so the whole plot died.
- **Prevention rule:** when a fix is "guard this indexing", grep for the *expression being guarded*
  (`summary(...)$coefficients`, the same `lm` call) across the file before declaring it fixed. A defect
  found on one path is a defect on every path that recomputes the same thing.

### Text written for the common case, applied by a guard built for the general one

- **Failure mode:** `estimable <- all(diag(Psi)[1:2] > 1e-4)` is correct for deciding whether a
  *correlation* is identifiable - it needs both components. The `else` text was written as if `all()` meant
  "both are zero", so a mixed fit (tau-squared 1.21 and 3.9e-18) printed both numbers and then said the
  studies were consistent with a single common pair.
- **Prevention rule:** when a boolean guard is an `all()` or an `any()`, read the else-branch prose against
  the *other* way the guard can be false. `all(x > k)` being FALSE does not mean `all(x <= k)`.

### A fix that changes which code paths are reachable changes which messages are reachable

- **Failure mode:** the HSROC convergence retry made the model converge where it previously stopped early.
  The converged fit legitimately returns theta > 1 on some data, which routes into an ERROR notice reading
  "the pooled test performs worse than chance. Check the TP/FP/FN/TN column assignment." That advice was
  always wrong, but it was nearly unreachable before and became routine after.
- **Separately:** moving the meta-regression df guard per-margin turned two `return()`s into `return(NULL)`s,
  so a note saying two models "were fitted" became reachable with zero rows in the table.
- **Prevention rule:** after a fix that makes a previously-failing path succeed (or a previously-aborting
  guard continue), enumerate the messages downstream of it and re-read each one. A message that was
  effectively dead is unreviewed text.

### Do not write documentation from the mental model that produced the code

- **Failure mode:** the audit pass added option help saying DerSimonian-Laird "is not offered" for the
  bivariate model. `mm` is passed verbatim to `mada::reitsma`, and mvmeta's `mm` **is** multivariate DL. The
  sentence came from knowing that `.metaforMethod()` maps `mm` to DL for the univariate tables, and stopped
  there. A second sentence in the same pass claimed the publication-bias path ignores the zero-cell setting,
  which a different verifier disproved by running it.
- **Prevention rule:** every sentence of option help is a claim about a call chain. Follow the option value
  to the function that consumes it, and read that function's documentation, before writing what it does.

### Citation drift: a reference attached to the sentence it sits near, not the claim it supports

- **Failure mode:** "a univariate I-squared does not describe the bivariate model (Zwinderman & Bossuyt
  2008)" - that paper is titled "We should not pool diagnostic likelihood ratios in systematic reviews" and
  is about likelihood ratios throughout.
- **Prevention rule:** when adding a bibliography entry for an in-text citation, read the abstract against
  the sentence it is attached to. The reference being real, correctly formatted and about the right field is
  not the same as it supporting the claim.

### A test that passes before and after the fix must say so in its own comment

- **Failure mode:** of the five tests written for these fixes, four fail on the pre-fix code and one does
  not - the panel-clearing defect is only reachable across runs inside jamovi, because each `run()` from R
  starts with a fresh results object. Left unlabelled, that test reads as a regression guard it is not.
- **Prevention rule:** run every new test against the pre-fix file, and write the outcome into the test's
  own comment - "NO-REGRESSION GUARD, not a fail-before test", with the reason.

## 2026-09-20 — `diagnosticmeta` deep audit: the defects were all in what the analysis said, not what it computed

### A note set under a condition, with its option absent from `clearWith`, goes stale

- **Failure mode:** `setNote("disabled", "Bivariate analysis disabled by user option")` was written to a hidden
  table when the analysis was switched off. jamovi keeps results between runs and `setNote` has no "unset", so
  reticking the box left that footnote under real pooled estimates - and saved it into the `.omv`. The enabled
  branch never touched that key, and `bivariate_analysis` was not in the item's `clearWith`.
- **Detection signal:** a delegated inventory of all 65 `setNote` calls, each classified conditional or
  unconditional and cross-referenced against its item's `clearWith` list. One of 65 was wrong.
- **Prevention rule:** for every `setNote` whose gate is an option, that option must be in the item's
  `clearWith`, or the else-branch must rewrite the same key. The same file already got this right for its
  `notices` item, which lists all six analysis toggles - so "the other list does it" is not evidence.

### Every result item gated by an option means "all options off" is a reachable state with no output

- **Failure mode:** unticking the one option that is on by default hid every result item; the instructions
  panel had already been hidden imperatively when the variables were assigned. A valid dataset showed a
  completely empty results pane with nothing to explain it.
- **Detection signal:** a coverage question asked of the message inventory - "what happens when nothing is
  switched on?" - rather than any test.
- **Prevention rule:** when every result item has a `visible:` gate, enumerate the all-off state and make sure
  something still speaks. An imperative `setVisible(FALSE)` on a welcome panel makes this worse, because the
  panel that would have explained the empty pane is exactly the one that was hidden.

### Verify a documentation sentence by running it, not by reading the code that inspired it

- **Failure mode:** the fix pass added a sentence to the `zero_cell_correction` help saying the setting "does
  not govern the publication-bias path: Deeks' test and the funnel plot apply their own correction of 0.5 to
  every study whenever any study has a zero cell". False. Those routines receive the data *after* the user's
  correction has been applied, so under `constant`/`zero_cells`/`reciprocal_n` no zero cell survives, the
  uniform step never fires and a verdict is always given. The sentence was true only of the default.
- **Detection signal:** an adversarial verifier re-derived the claim from the call chain and refused the
  edit; a four-way run over the four correction settings then showed verdicts differing exactly as it said.
- **Prevention rule:** a sentence about behaviour is a claim to be executed. Before writing "X ignores Y",
  run X under every value of Y and read the output. This applies hardest to text written from a code comment -
  the comment described the intent of one branch, not the reachable behaviour of the feature.

### Hidden output still costs: `visible:` hides a panel, it does not skip the work

- **Failure mode:** four `show_*` options appeared nowhere in the backend - they existed only as `.r.yaml`
  `visible:` expressions. The 31 KB of HTML behind them was built on every run and serialized into every saved
  `.omv`, ticked or not.
- **Detection signal:** a differential run over every option showed those four changing nothing in the results
  object, which looked like "non-effective option" until the panels turned out to be populated either way.
- **Prevention rule:** declarative `visible:` is the right way to control the pane, but the generator still
  needs its own guard. And the audit corollary: an option that changes nothing in a differential run is either
  dead or visibility-only - distinguish the two before reporting either.

### Deleting a helper is safe only once you have checked what its side effects were

- **Failure mode:** `.generateSummary()` looked like a pure HTML builder and was a natural thing to gate on
  `show_analysis_summary`. It also set a zero-cell disclosure note on the bivariate table, which is shown
  regardless - so gating it would have silently dropped a disclosure.
- **Detection signal:** grepping the function body for `self$results$` before gating the call, which found one
  `setNote` 58 lines above the `setContent`.
- **Prevention rule:** before gating or deleting a function, grep its body for every write to shared state -
  `self$results$`, `private$.` - not just its return value. Hoist the side effect first, then gate.

### `private$.checkpoint()` belongs outside every `tryCatch(error = )`

- **Failure mode:** the analysis had no checkpoints at all; 200 studies froze the UI for about four seconds.
  The obvious placement - inside each `if (option) { tryCatch({ fit }) }` - would have been worse than none,
  because the checkpoint restart is error-class and the handler would have swallowed it.
- **Prevention rule:** put the checkpoint before the guarded block, never inside it, and assert the placement
  in a test that reads the source (the line after each checkpoint must be blank or a comment).

## 2026-09-20 — `diagnosticmeta` release review: a correction that created the effect it tested for

### A continuity correction applied only where it is needed is a covariate

- **Failure mode:** Deeks' test regresses the log diagnostic odds ratio on 1/sqrt(effective sample size). Zero cells
  make that outcome infinite, so the code added 0.5 to the studies that had one. Those are the small, near-perfect
  studies - one end of the regression - so the correction shrank the outcome exactly where the predictor is largest.
  On null data, with no study ever discarded, the module claimed funnel asymmetry in 66.7% of meta-analyses against
  a nominal 5%.
- **Detection signal:** 400-run null simulations across a grid of true sensitivities, comparing three correction
  strategies. Correcting every study halved the error, but no strategy fixed it: at 80% zero-cell studies the
  uniform correction still rejected 42% of the time, dropping the affected studies rejected 15% at 39%.
- **Prevention rule:** a correction that touches only some rows is a covariate; check whether it is correlated with
  the analysis's own predictor. When simulation shows that no repair restores the nominal rate, withhold the verdict
  in that regime instead of shipping the number with a caveat. Report the threshold you measured, not one you
  assumed - here, at or under a quarter of studies corrected the test behaves, past 40% it does not.

### A wide interval is not evidence of heterogeneity

- **Failure mode:** the "substantial between-study heterogeneity" warning and the summary sentence fired whenever the
  prediction interval spanned more than 30 points. That interval is built from the between-study variance AND the
  uncertainty of the pooled mean, inflated by t on k-2 df; at k = 4, t = 4.30. Three identical studies, with Q = 0,
  I-squared = 0 and tau-squared = 0, were reported as "studies differ more than sampling error explains".
- **Detection signal:** an audit lens ran identical and homogeneous study sets through the real class and compared
  the module's claim with metafor's Q and I-squared on the same data.
- **Prevention rule:** trigger a heterogeneity claim on the estimated between-study variance, not on the width of
  anything. A useful gate is the share Psi/(Sig+Psi): it is near 0 when the width is small-k noise. And report a
  correlation between two variance components only when both are estimable - below about 1e-4 on the logit scale it
  is the ratio of two rounding residues, and it will happily read -0.54 where an independent fit gives +0.21.

### A convergence warning that is caught and then suppressed is a silent wrong answer

- **Failure mode:** `mada::phm()` only WARNS ("Reached maximum number of iterations!") when it exhausts its
  100-iteration budget. The handler caught that warning and refitted the same model with `suppressWarnings()` at the
  same limit, so the last iterate was presented as a fit: theta 0.056 / AUC 0.947 where the converged fit gives
  1.574 / 0.389.
- **Detection signal:** refitting the audit's example with l = 100, 1000, 5000 and 20000 and comparing.
- **Prevention rule:** never answer a warning by re-running the same call with warnings off. Either change what the
  warning is about (here, the iteration budget) or surface it. `withCallingHandlers` with a muffle restart lets you
  detect a specific warning without aborting the call - `tryCatch(warning=)` throws away the result you already had.

### A prior review's decision lives in a test; do not overturn it in passing

- **Failure mode:** fixing "the prediction region is tighter than the prediction interval" by switching the region's
  radius from chi-squared to F broke `test-diagnosticmeta-release-review.R`, which pins the region to mada's own
  `plot.reitsma(predict = TRUE)` construction - a parity decision an earlier review had made deliberately.
- **Detection signal:** the existing suite, immediately.
- **Prevention rule:** when a failing test encodes a deliberate choice rather than an accident, treat it as a
  constraint on the fix, not as a test to update. The contradiction was removable by disclosure (say the region is
  the joint version at the large-sample radius and the interval the conservative marginal one), which keeps parity.

## 2026-09-19 — `ihcheterogeneity` release review: the "error-free" level was not error-free

### A simulation that only tests the design's own assumption cannot refute it

- **Failure mode:** the proportional-bias check compared each region along the mean of the OTHER regions and let
  that slope make a row MATERIAL, on the assumption that the other regions share no error with either reading. The
  first design review simulated only nulls that satisfy that assumption. Regions from the same needle pass, block or
  staining run share a case-level deviation u that the whole section lacks; then cov(d, level) = var(u) and unbiased
  regions were called MATERIAL (with "calibrate with a slope" advice) in 13% of studies at n = 300 and 32% at n = 600.
  A sparse second region also shrank the check to 7 of 40 cases and turned a withheld verdict green.
- **Detection signal:** a red-team of the release-review plan added nulls that break the assumption (shared site
  effect, clipping at the scale limits) and asked for n beyond the usual sizes; the simulation lens and two skeptics
  per finding confirmed it through the real class.
- **Prevention rule:** for any statistic that is only valid under an untestable independence assumption, simulate at
  least one null that violates it and run to large n (an artefact grows in significance, not in size). With one
  reading per method, let such a slope only withhold a green verdict, never assert a defect.

### A skill's generic advice conflicted with this repo's version invariant

- **Failure mode:** following the release-review skill ("bump the analysis `version:` when it changes materially"),
  I set `jamovi/ihcheterogeneity.a.yaml` to 1.0.82. `test-oncopath-library-audit.R` failed: `_updateModules.R`
  writes the first three components of the package version into every analysis `version:`, and the test enforces it.
- **Detection signal:** running the OncoPath library-audit test with the analysis suites.
- **Prevention rule:** never hand-edit an analysis `version:` here; the package version (updater `new_version`)
  versions every shipped copy.

---

## 2026-09-19 — `ihcheterogeneity` proportional bias: my first design would have invented bias

### Regressing a difference on a level that shares an error with it builds in a slope

- **Failure mode:** the review found a region that compresses the scale (mean difference ~0) passing as
  "AGREEMENT THRESHOLDS MET". My fix regressed region minus reference on the REFERENCE, with OLS standard errors.
  A base-R simulation by an independent reviewer showed it would call unbiased regions MATERIAL in up to 99.9% of
  studies with a hotspot-like reference (artefact slope -s_ref^2 / var(ref)), and that OLS errors flagged a slope in
  33-48% of studies when the error grows with the level, as IHC error does.
- **Detection signal:** a design-review workflow with a simulation lens (null scenarios with realistic reference
  error and multiplicative error), BEFORE the code was written; a second adversarial review then found that a
  block-only slope still drove "calibrate with a slope" advice (a regression-to-the-mean artefact in 57-83% of runs).
- **Prevention rule:** for any Bland-Altman / method-comparison slope, the level must share no measurement error with
  either reading (here: the mean of the OTHER regions); where no such level exists, a slope may only block "ruled
  out", never support a claim. Use HC3 errors. Simulate the null with unequal and level-proportional error before
  shipping a new test statistic.

### A TODO comment broke the library-audit rule

- **Failure mode:** the review filed three inline `# TODO` comments in `R/ihcheterogeneity.b.R`, following the
  standing "file out-of-scope items as TODOs" habit. `test-oncopath-library-audit.R` requires that OncoPath analyses
  carry no TODO comments.
- **Detection signal:** running the OncoPath library-audit test beside the analysis's own suites.
- **Prevention rule:** for analyses shipped to OncoPath (and any module audited by the jamovi library reviewer),
  file follow-ups in `TODO.md`, not as inline TODOs; run `test-oncopath-library-audit.R` with the analysis suites.

---

## 2026-09-19 — function check of my own `ihcheterogeneity` fix: a new option left an old constant behind

### The margin I added did not reach the column that grades the same difference

- **Failure mode:** round 3 added `bias_margin` and made the verdict, table note and report sentences use it, but the
  per-row "Clinical Impact" column kept fixed 5% / 15% bands on the point estimate beside a 95% CI. At a margin of 10
  the column read "Moderate (5-15%)" for rows the rule had ruled out; at 2 it read "Minimal (<5%)" for an inconclusive
  row. The same round left the limits-of-agreement sentence saying "differ from the reference" in the inter-regional
  design (copy-ready text included), and the column title "Region - Reference" with no reference.
- **Detection signal:** `/function-checker` plus a runtime-contract checker that ran every option at NON-default
  values and read each row's text against the rule's own flags; adversarial verifiers rejected 3 of the checkers'
  patches (e.g. a 95% CI printed beside a zone the 90% CI decides) and supplied the corrected versions.
- **Prevention rule:** when an option replaces a constant, grep the file for the constant's literals ("5%", "15%",
  "reference") and route every consumer through the option in the same change; add one test at a non-default value
  that reads each consumer. Text that names the comparison ("reference", "other regions") must branch on the design
  the row actually used, like the label beside it does.

### A plot fix that only worked in the tests

- **Failure mode:** `theme(axis.text.x = element_text(angle = 45))` and `scale_fill_manual(...)` sat BEFORE `+ ggtheme`.
  jamovi's ggtheme is a list: a complete theme (resets earlier `theme()` and drops `vjust`) plus discrete fill/colour
  palette scales (replace the manual scale). In jamovi the labels overlapped horizontally and the colour-blind-safe
  fill, legend title and unused band vanished; tests passed because they rendered with `ggplot2::theme_grey()`.
- **Detection signal:** a verifier that rendered with `jmvcore:::getGlobalTheme("default", "jmv")$ggtheme` and read
  the resolved `axis.text.x` angle and the fill scale name.
- **Prevention rule:** theme tweaks and manual scales go AFTER `ggtheme` (rotated labels need `vjust = 1`); renderer
  tests use the jamovi global theme, not `theme_grey()`. 19 more sites in 11 other analyses have the old order.

## 2026-09-19 — `stagemigration` verdict; a tool reported "not installed" that was only off PATH

### A worse staging system was recommended for adoption

- **Failure mode:** `.assessSignificance()` called the C-index change "clinically significant" by `abs(delta)`, and
  took "statistically significant" from the nested LR test "new staging adds to the original", which is significant
  for a worse system that carries any extra factor. Simulated n=3000, C 0.728 (old) vs 0.696 (new): "RECOMMEND
  ADOPTION", Confidence: High. The null branch printed "DO NOT ADOPT", Confidence: High for n=120, p=0.849, and also
  whenever both tests failed (NA). The 2026-09-10 release review fixed the LR test itself and passed the verdict.
- **Detection signal:** two synthetic scenarios run end to end that checked the VERDICT row, not the statistics
  feeding it (one with a known worse new system, one small null cohort).
- **Prevention rule:** same lesson as the `ihcheterogeneity` entry below. A verdict is signed: never `abs()` a
  difference that decides "better". A non-significant result is "inconclusive", never a high-confidence "no", and
  a test that did not run must not fall into any verdict branch. Every verdict branch gets a scenario test, including
  one where the new method is truly worse. Filed as TODOs in `stagemigration.b.R`; not fixed yet.

### "codex is not installed" - it was, just not on Claude Code's PATH

- **Failure mode:** the `codex` MCP server failed with ENOENT and I told the user codex needed installing. It was in
  `~/.local/bin`, which (like `/opt/homebrew/bin` and `/usr/local/bin`) the VS Code-launched Claude Code process never
  had: its PATH was `/usr/bin:/bin:/usr/sbin:/sbin` plus plugin dirs, because `~/.zshrc`/`~/.zprofile` never ran.
  Separately, codex 0.155.1 removed `codex mcp-server` (the word is now read as a TUI prompt: "stdin is not a
  terminal"), so the configured server could not start even with the right path.
- **Detection signal:** the user's `where codex` in their own terminal.
- **Prevention rule:** ENOENT from an MCP server or plugin means "not on THIS process's PATH", not "not installed":
  check `echo $PATH` and `zsh -lic 'command -v X'` before saying a tool is missing. PATH is now set in `env.PATH` of
  `~/.claude/settings.json` (and this project's `.claude/settings.local.json`, which replaces it and keeps
  `.venv/bin` first). After a CLI upgrade, probe the configured subcommand, not only `--version`.

## 2026-09-18 — reviewing my own `ihcheterogeneity` rules: significance is not materiality

- **Failure mode:** my first fix judged a systematic difference "material" when its point estimate exceeded 5% and
  its p-value against ZERO was < 0.05, and "ruled out" only when the whole 95% CI fitted the margin. Simulated: a
  truly 3% (non-material) offset was vetoed in up to 35% of studies - more often at larger n - while an unbiased method
  almost never reached the green verdict at usual study sizes. Two further own choices failed the same way: grading
  the LOWEST of k per-region correlations (the minimum of k equally good regions falls as k grows, so sampling more
  cores worsened the verdict), and grading a single-region RMS error against the per-case CV threshold (different
  scales: "above your threshold" beside "no case above your threshold"). Each passed my own tests.
- **Detection signal:** a second independent review that SIMULATED verdict frequencies over a grid of n, k, noise and
  true bias instead of checking single examples.
- **Prevention rule:** a clinical decision rule must be judged by its operating characteristics, not by examples.
  Materiality and equivalence are questions about a MARGIN: equivalence = 90% CI inside it (TOST, Schuirmann 1987),
  materiality = an adjusted CI entirely beyond it, anything else is inconclusive and says so with the estimate. Never
  grade an order statistic (minimum/maximum) against a fixed threshold; grade the pooled estimate and flag a unit only
  when its CI excludes the threshold. Compare a quantity only with a threshold defined on the same scale.

## 2026-09-18 — JamoviTest could not be built: the updater emptied its manifest into a crash

- **Failure mode:** while no analysis was routed to JamoviTest, `prune_orphan_analyses()` removed every entry from
  its `jamovi/0000.yaml` and left a bare `analyses:` (YAML null). When waterfall and ihcheterogeneity were routed
  there, the jamovi compiler died with `TypeError: packageInfo.analyses is not iterable` after writing one `.h.R`;
  prepare() cannot repair a file it fails to read, so every later run failed the same way. `run_child()` treated
  the step as successful (its regex matched `^Error`, not `TypeError`), so the pipeline went on to a module with no
  NAMESPACE and the install failed. Separately, neither shipped analysis declared `@import jmvcore`, so the module
  had no jmvcore import and every `.()` would have been unresolved at run time.
- **Detection signal:** "cannot install test module"; reproduced by running prepare() on a copy of JamoviTest; the
  installed-namespace smoke check (`tools/submodule_smoke.R`) reported `UNRESOLVED . in 56 function(s)`.
- **Prevention rule:** never leave an empty YAML key where a consumer expects a list - write `[]`. A child-process
  step is failed by any `^\w*Error` line, not only `^Error`. Every analysis file declares the imports it needs
  (`@import jmvcore` for `.()`), instead of relying on another analysis in the same module to bring them in.

## 2026-09-18 — `ihcheterogeneity`: a bias veto that averaged the bias away, and a gate that sorted away C5

- **Failure mode:** (1) the "no material systematic bias" verdict tested only the MEAN of the regions against the
  reference, so an invasive front over-reading by 11% and a centre under-reading by 11% cancelled, and every panel said
  "no systematic bias"; an exact constant offset (p undefined) escaped the veto entirely. (2) The minimum-case gate
  counted rows, so a reference scored in 3 of 30 cases produced a full verdict with no small-sample notice. (3) The
  Turkish catalogue reordered `%s ... %s ... %.2f` without `%n$` markers, so the analysis failed on every Turkish run,
  and `tools/release_gate.py` could not see it: it compared SORTED conversion lists, which are equal for a reordering.
  (4) While fixing, a backslash-u escape for the greater-or-equal sign typed into an R string through the Write/Edit
  tools reached the file as the literal non-ASCII character, which R CMD check rejects.
- **Detection signal:** the OncoPath release check (I00/I01, I06-I08, C5) with independent recomputation per region;
  for the gate, running the corrected check on the pre-fix catalogue (old check: 0 of 5 flagged; new: 5 of 5). For
  (4), `grep -nP "[^\x00-\x7F]" R/<file>.b.R` after writing.
- **Prevention rule:** a veto must be evaluated on the unit a clinician substitutes (each region), not on an average
  that lets errors cancel; decide materiality on size (share of the reference mean) AND evidence (Holm-adjusted p, or an
  exact constant offset). Gate on the unit the statistic uses (cases with a reference and a region), and report that n
  everywhere. A format check must compare conversions IN ORDER (or by `%n$` argument), never as a multiset. After
  writing an R file with a tool, grep it for non-ASCII before parsing.

## 2026-09-18 — reviewing my own `waterfall` fix: three majors the fix introduced or missed

- **Failure mode:** the first fix passed 431/431 tests, yet an independent review found (1) exact-boundary progression
  missed ~40% of the time with raw input: `(60 - 50) / 50 * 100` via percent space gives 19.99999999999999, below the
  inclusive `>= 20`; (2) best response still counted scans after a documented progression; (3) a denominator of mine
  that included Unknown patients. A scripted block move also deleted an adjacent line (`n_supplied`).
- **Detection signal:** a six-reviewer workflow with adversarial verification of each issue, then a differential against
  an independently written base-R RECIST reference on random data (pre-fix 435/600, fixed 600/600).
- **Prevention rule:** compare every inclusive clinical threshold with a tolerance when the value is derived; own tests
  written by the implementer share the implementer's blind spots - check a fix against an independent reference on
  random data, and run that check on the unfixed code first. After a scripted block move, grep for every line that sat
  at the block's edges.

## 2026-09-18 — `waterfall`: a PD that could never happen, and an equivalence test that proved nothing

- **Failure mode:** with a time variable, best response was `slice_min(response)` over every row, including the
  time-0 baseline row at 0%. No patient's best response could exceed 0%, so a tumour that only grew was scored SD,
  PD never occurred, and the panel printed "DCR 100% - Excellent disease control". A separate >100-row processing
  path had its own copy of that logic plus group handling that duplicated a patient whose group changed between rows.
- **Detection signal:** the OncoPath release check (C1, C3): independent recomputation of best response by hand.
  Existing tests passed because (1) the baseline test covered the patient who should NOT be scored (baseline only ->
  Unknown), never the one who SHOULD be PD; (2) "large-data path agrees with the standard path" compared two copies
  that shared the bug, on data without a group variable.
- **Prevention rule:** an equivalence test between two implementations proves they agree, not that either is right;
  pin one to a hand computation, or delete the duplicate (done: one path, 18,000 rows in 0.22 s). For every category
  a classifier can emit, keep a test where that category is the expected answer. `df$col` on a tibble warns when
  `col` is absent ("Unknown or uninitialised column"); test `"col" %in% names(df)`.

## 2026-09-18 — OncoPath `/check-module`: two checks that could not fail

### A plot-warning harness that was blind to the warning

- **Failure mode:** to verify the `waterfall` spider-plot fix (`geom_line(size = 1)` →
  `linewidth`), the harness rendered with `print(r$spiderplot)` and captured warnings. The
  pre-fix build printed "no warnings" too: jmvcore's `print()` path swallows renderer
  conditions, so the check passed on the broken code. The first report had also stated the
  warning "lands in Analysis Notes", which was never observed.
- **Detection signal:** running the same harness on a build of the *pre-fix* file
  (`R CMD INSTALL` into a scratch library). Identical output before and after meant the check
  measured nothing.
- **Prevention rule:** before trusting a harness, run it on the unfixed code and see it fail.
  To observe a renderer, call it directly:
  `img$analysis$.__enclos_env__$private$.<renderFun>(img, ggtheme = ggplot2::theme_grey(), theme = list())`
  inside `withCallingHandlers()`, with `options(lifecycle_verbosity = "warning")` so
  once-per-session deprecations always fire.

### A `size` → `linewidth` sweep that only knew ggplot2's geom names

- **Failure mode:** the first sweep listed ggplot2 line geoms by name, fixed 5 sites, and
  missed `ggswim::geom_swim_arrow(size = 1.5)`. That layer draws on every swimmerplot with a
  censor variable and kept emitting the deprecation warning.
- **Detection signal:** the release-profile review (`S46`/`S47`); reproduced with the
  direct-renderer harness above.
- **Prevention rule:** decide per layer from the geom itself. Build the layer, then read
  `layer$geom$default_aes`: flag `size =` only where `linewidth` is an aesthetic and `size` is not.
  This covers extension packages (ggswim, ggrepel …) that no name list keeps up with.

### A release-review regression test that reported as a skip

- **Failure mode:** `test-ihcheterogeneity-release-review.R` "Levene's test … actually reports a
  result" filtered `tt$test` (the column is `test_type`) for "Levene" (the row became
  "Brown-Forsythe"), and put every expectation behind `if (nrow(lev) > 0)`. It could never fail;
  testthat counted it as an empty-test SKIP.
- **Detection signal:** a SKIP in a run where the skip's stated reason (psych missing) was false.
- **Prevention rule:** assert the row exists (`expect_equal(nrow(lev), 1)`) rather than guarding
  the assertions with `if`; treat every unexplained skip as a dead test.

## 2026-09-18 — OncoPath `devtools::document()` stopped on shared `utils.R`

- **Failure mode:** `✖ utils.R:82: @details has mismatched braces or quotes.` The `.fmt()` docs
  say "contains a `` `{` ``". The umbrella and the other four submodules run roxygen in markdown
  mode and render it as `\verb{\{}`. OncoPath's hand-maintained DESCRIPTION had no
  `Roxygen: list(markdown = TRUE)`, so the raw `{` reached the Rd, and every other backtick in
  OncoPath's docs rendered as literal text.
- **Detection signal:** `devtools::document()` in OncoPath only; the umbrella documented cleanly.
- **Prevention rule:** `apply_distribution_plan()` sets the `Roxygen` field on every submodule
  (asserted in `test-update-modules-plan.R`). Don't put a lone brace in roxygen prose, even in
  backticks; the `.fmt()` text now says "an opening brace".

## 2026-09-17 — library audit round 4 (OncoPath): our own remediation caused five of eight findings

### `waterfall` could not run at all in the shipped module

- **Failure mode:** round 2's cleanup put `magrittr` in OncoPath's `prune_imports`
  (`55a4e7186`); 114 `%>%` uses in `waterfall`/`swimmerplot` lost their import.
- **Detection signal:** the library reviewer (`2026-09-16 OncoPath` [CRITICAL]). Every local check
  passed: `~/.Rprofile` attaches magrittr, `load_all()` sees everything, `R CMD check` only NOTEs it.
- **Prevention rule:** names must resolve from the submodule's installed namespace; enforced by the
  bare-symbol guard and `Rscript --vanilla tools/submodule_smoke.R <sibling>`; guide §19.

### Every OncoPath install carried 7.3 MB of another module's translations

- **Failure mode:** round 2 answered "no catalogs" by copying the umbrella catalog through
  `i18n_files` (`99779adfe`); 31,237 of 32,761 msgids were unused (same in CPD and meddecide).
- **Detection signal:** the library reviewer (`2026-09-16 OncoPath` [MEDIUM]); no check existed.
- **Prevention rule:** `build_module()` runs `jmvtools::i18nUpdate()` before `prepare()`
  (keeps every used translation, drops the rest); `release_gate.py` `check_i18n_catalog_scope`
  (WARN until CPD/meddecide/jsurvival are regenerated); guide §9.

### Turkish output printed "Inf", doubled words, cut sentences short, or stopped with a format error

- **Failure mode:** the August i18n pass (`0551a2d57`) spliced band words into sentences
  (`ile ile`), compared `.("not estimable")` with English (always TRUE once translated: `Inf`
  printed, `NaN` crashed), kept `[[APPROX]]` after a space (jmvcore cuts ` [..]` when a string has
  no catalog entry), and wrote braced `\u{2265}` inside `.()` (never extracted, so never
  translated: 110 shipped sites). Separately `tr.po` rendered `100%%` as `%%%100` and `50%%` as
  `%%%50`, which `sprintf()` rejects — `diagnosticmeta` and jsurvival `singlearm`, Turkish only.
- **Detection signal:** the library reviewer (`2026-09-16 OncoPath` [LOW] padding/fragments and
  [INFO] TODOs); the rest by running the builders with the Turkish catalog and a `«…»`
  pseudo-catalog. English output and every existing test were clean.
- **Prevention rule:** whole `.()` sentences per band; branch on untranslated keys; no ` [` and no
  `\u{}` inside `.()`; translations keep every conversion. Enforced by `release_gate.py`
  `check_i18n_bracket` (FAIL), `check_i18n_braced_escape`, `check_i18n_po_formats`,
  `check_i18n_padding`, and the pseudo-translation test in `test-oncopath-library-audit.R`;
  guide §7, §9; `jamovi_i18n_guide.md` §5.6, §11.7. Guide §7 and five command checklists had
  taught the braced escape — corrected.

### Notice titles fell below 3:1 contrast in the dark theme

- **Failure mode:** severity-coloured titles on a translucent tint, under a round-2 comment
  claiming they were "saturated enough to read on both" themes: `#dc2626` 2.93:1 and `#2563eb`
  2.74:1 on a dark pane. The pattern was copied from `waterfall`, the documented reference
  implementation (19 renderers in the umbrella).
- **Detection signal:** the library reviewer (`2026-09-16 OncoPath` [INFO], suggesting native
  `type: Notice`, which still does not compile); contrast measured before replying.
- **Prevention rule:** notice titles `color: inherit`; `check_notice_title_colour` (WARN); guide §4.
  A comment asserting a measurable property must have been measured.

### A reviewer-suggested flag removal would have silently dropped a plot's annotation tracks

- **Failure mode:** the report listed `waterfallplot` among six state-only renderers; its helper
  `.annotationTrack()` reads `self$data`. `image$.render()` in tests nulls the data before the
  renderer runs, so it cannot show the difference.
- **Detection signal:** the helper trace in `release_gate.py`, confirmed on the engine path
  (`.createImage()` with a counting dataset source).
- **Prevention rule:** trace helpers before removing `requiresData`; test flagged images through
  `.createImage()`; guide §15, `jamovi_plots_guide.md`.

### `NEWS.md` one release behind in all five modules

- **Failure mode:** `_updateModules.R` rewrites `Version:` on every regeneration and never writes
  `NEWS.md`.
- **Detection signal:** the library reviewer (`2026-09-16 OncoPath` [LOW], meddecide [INFO]).
- **Prevention rule:** `release_gate.py` `check_news` (WARN); guide §1.

## 2026-09-16 — `_updateModules`: three hand-kept ways to ship a helper, and a build that could not fail

### A shared helper was claimed by one analysis's file name

- **Failure mode:** helpers reached submodules three ways that disagreed. A file-name regex
  `^<analysis>[-_].*\.R` treated any file starting with an analysis name as that analysis's
  companion. Beside it sat a hand-kept `r_files` list and a symbol generator. `survival` claimed
  `survival_utils.R`, which 15 analyses in three modules use, so re-routing `survival` would have
  deleted it. Four data-doc files were copied as "companions" into modules without their datasets.
  A pruned file came back on the next run because the copy step ran after the prune step.
- **Detection signal:** a read-only review of the updater before restructuring it, plus a routing
  and helper census of all 390 analyses.
- **Prevention rule:** the file name decides nothing. `_updateModules_plan.R` resolves which
  helper files an analysis needs from the symbols its code uses: calls, values, infix operators and
  `exists("f")`/`get0("f")` strings, followed transitively. Anything the updater manages but no
  longer plans is deleted, except an explicit hand-maintained allowlist. Names are for people:
  `<analysis>-<topic>.R` for one analysis, `utils-<topic>.R` for shared helpers.
  `test-zzz-analysis-file-naming.R` fails when a name disagrees with the actual callers.

### Build errors printed "All jamovi modules built" and exited 0

- **Failure mode:** each of the six copy-pasted build blocks wrapped `prepare()`, `document()`
  and the Imports sync in `tryCatch(..., error = warning)`. "completed successfully!" was printed
  before any build started. `jmvtools::prepare()` itself exits 0 on a YAML compile error. OncoPath
  shipped a `Collate:` naming 12 deleted files; roxygen never removes a stale Collate, and
  nothing else touched it.
- **Detection signal:** injecting failures into sandbox clones (APFS `cp -Rc`) of the sibling repos.
- **Prevention rule:** one pipeline for every module (plan -> apply -> build -> verify -> install).
  A plan error writes nothing. Build steps run in `Rscript --vanilla` children whose logs are
  scanned. A module that fails verification (Collate, `pkg::` declarations, `prune_imports`,
  bare-symbol resolution) is never installed. The summary is printed last and the exit status is 1
  on any failure. Tested by three injected failures: unresolved `str_detect`, a load-time
  `stop()`, and a broken `.u.yaml`.

### An empty test module stopped the whole run

- **Failure mode:** once all 59 T analyses moved to P, `TEST: true` failed planning with
  `R/.b.R does not exist`. The helper seeds were `paste0(analyses, ".b.R")`, and `paste0()` turns a
  zero-length vector into `".b.R"`. The zero-analysis unit test checked the deletions but never
  `plan$errors`. Two smaller problems in the same case: an empty module would still have gone to
  `prepare()`/install, and the allowlist pattern `-data\.R$` kept the stale legacy file
  `pcaloadingtest_data-data.R`.
- **Detection signal:** the user ran it; reproduced with `Rscript _updateModules.R --dry-run JamoviTest`.
- **Prevention rule:** use `paste0(..., recycle0 = TRUE)` over any vector that can be empty. A test
  for an edge case asserts `plan$errors` as well as the outcome. A module with no analyses is
  pruned (files and `0000.yaml` entries), reported as `EMPTY`, and never built. Allowlist patterns
  are anchored to the whole name (`^[A-Za-z0-9.]+-(package|data)\.R$`).

### "Test" meant both "under test" and "not ready"

- **Failure mode:** 59 analyses had sat on `...T` menu groups for weeks, so JamoviTest mixed work
  under active test with work that was simply unfinished. Four more used T groups that no rule
  matched, so they were silently dropped.
- **Detection signal:** the routing census; the user asked for four categories.
- **Prevention rule:** production `<Group>`, tests `<Group>T` (JamoviTest), pending `<Group>P`,
  drafts `<Group>D`. Routing is exact, and any other group is a plan error. The 59 moved to P.

---

## 2026-09-16 — library-audit tooling: checks that looked fine and were not

### A plain `Rscript` passed the OncoPath build that could not run `waterfall`

- **Failure mode:** `~/.Rprofile` runs `library(magrittr)` in every directory without its own
  `.Rprofile` — every sibling submodule repo. The umbrella's commented-out `.Rprofile` shadows it, so
  behaviour depended on the working directory: an installed-namespace scan of pre-fix OncoPath
  1.0.81 reported `UNRESOLVED %>%` from the umbrella and `PASS` from `/tmp`. Nothing checked the
  *installed* submodule at all, so the 2026-09-16 CRITICAL reached the reviewer.
- **Detection signal:** building the `library-audit` skill; positive control
  `git -C OncoPath archive 49e259a` run with and without `--vanilla`.
- **Prevention rule:** submodule checks run `Rscript --vanilla`. `tools/submodule_smoke.R` installs a
  sibling into a temp library, resolves every function called in every R6 method from the installed
  namespace, and refuses to run in a session with anything extra attached (exit 3). Its first run on the
  live OncoPath working tree failed to install — uncommitted state only, the committed build installs:
  a stale `Collate:` naming 12 missing `stagemigration*` files and 8 undeclared `NAMESPACE` imports.
  Nothing in `_updateModules.R` cleans `Collate:`.

### The release gate's citation check skipped any `refs:` list containing a comment

- **Failure mode:** `check_refs()` matched `refs:` items with a regex that stopped at the first
  non-item line, so a comment under `refs:` hid every key after it from the dangling-key FAIL.
  `decisioncurve.r.yaml` hid all 6 of its keys that way.
- **Detection signal:** fact-checking the library-audit skill's breadcrumb placement rules.
- **Prevention rule:** comment lines are allowed inside the list and keys are read only from item
  lines (umbrella: 413 → 417 cited, still 0 dangling; all five siblings 0 dangling). Breadcrumbs go
  above `refs:`, never inside it.

### `tools/annotate_audit.py` deleted every response in any report it touched

- **Failure mode:** `strip_old()` removed all `<!-- response:start -->` blocks in a file before writing
  the JSON's entries, so a hand-written response (the 2026-09-16 OncoPath CRITICAL) or a trailing
  block (four "UMBRELLA NAMESPACE REVERIFIED") vanished on the next run. `--check` was parsed and
  ignored, the date silently defaulted to 2026-08-20, CRITICAL was not a known severity, and the
  docstring and STATUS.md claimed it regenerated STATUS.md, which it never did.
- **Detection signal:** reading the script before reusing it for the new reports.
- **Prevention rule:** the script replaces only the findings named in the JSON; `--selftest` asserts a
  hand-written block survives, a no-op run is byte-identical and re-runs are idempotent; all 16 report
  files verified byte-identical on a no-op run.

### A "no-op" mirror into a sibling changed it

- **Failure mode:** verifying `tools/mirror_to_submodule.R` by mirroring files believed identical, one
  was `R/utils.R` — an `r_symbol_files` source, so the whole spec regenerated and carried a same-day
  umbrella change (`survival_utils.R` narrowed to `.medianFollowUp`) plus an umbrella test copy into
  the dirty OncoPath tree. No snapshot had been taken.
- **Detection signal:** a before/after fingerprint of `git diff` + `git status`; restored by trying
  HEAD/current combinations until the fingerprint matched.
- **Prevention rule:** the mirror script takes `git stash create` itself, prints `SNAPSHOT <sha>` first
  and `CHANGED since <sha>` last; restore unintended drift with
  `git restore --source=<sha> --worktree -- <path>` (not `checkout`, which also stages). `--regen`
  restores the `inst/i18n/*.json` catalogs that `jmvtools::prepare()` deletes.

---

## 2026-09-16 — survival_utils.R distribution: a code generator that changed the code it copied

### NA_real_ reached OncoPath as a logical NA

- **Failure mode:** `distribute_selected_r_symbols()` rebuilds selected helpers with
  `deparse(control = "keepInteger")`. Without `keepNA`, `NA_real_` and `NA_character_` come out as a
  plain `NA`, so OncoPath's `.medianFollowUp` returned logical CI bounds while the umbrella's were
  double. swimmerplot happened to read them only through `is.na()`, so nothing visible changed.
  Every generator error was also downgraded to `warning()`, which kept the old file and installed anyway.
- **Detection signal:** comparing each shipped definition with the umbrella one via
  `identical(deparse(x), deparse(y))` using the *default* control. It flagged a file regenerated
  minutes earlier, so the difference could not be staleness.
- **Prevention rule:** a generator that re-renders code must check that the parse tree round-trips
  and stop if it does not. Both are now in place, along with an `NA_real_`/`NA_character_` fixture in
  `test-update-modules-dependency-guard.R`, and R-file copy errors now stop the run.

### Same helper, different output per module

- **Failure mode:** `.fmtTimeLabel` called bare `format()`. Under `import(jmvcore)` (umbrella,
  OncoPath) that is `jmvcore::format`, which returns the number and ignores `nsmall`, giving "25".
  jsurvival imports only `.` from jmvcore and printed "25.0".
- **Detection signal:** reviewing the shipped copies module by module against each NAMESPACE.
- **Prevention rule:** shared helpers call `base::format` explicitly. Guarded in `test-median-followup.R`.

---

## 2026-09-16 — lassocox: an output column addressed by position instead of by row number

### Saved risk scores landed on the wrong patients whenever a jamovi filter was active

- **Failure mode:** `.savePlotData()` wrote the risk-score Output with `setValues(<vector>)` and no
  `setRowNums()`. jmvcore fills row numbers only for a data.frame, so none were sent, and jamovi's
  server (`analyses/analysis.py`) falls back to `row_nums = range(n_rows)` — value *i* goes to row
  *i*. jamovi hands an analysis only the rows that pass its filters, keeping their original row
  names, so every score shifted. With an `er_status` filter, 68 of 68 scores sat on the wrong row.
- **Detection signal:** `/check-function-full lassocox`, reading the Output write. The release pass
  an hour earlier had cleared the analysis, because testthat never filters rows: row names are
  always 1..n there, which is the one case where position and row number agree.
- **Prevention rule:** `setRowNums(rownames(self$data))` immediately before every Output
  `setValues()`. Guarded by `tests/testthat/test-lassocox-output-rows.R`, which passes
  `data[-(1:20), ]` and asserts the element's row numbers. Still unaudited elsewhere: cotest,
  dendrogram, lassologistic, retracted, sequentialtests, survivalfeaturerank.

### Four copies of a fallback panel, each with newlines inside a translatable string

- **Failure mode:** `.survivalPlot()` repeated the same 18-line grid-text block four times, two of
  them in branches that could not run, and each `.()` string carried `\n\n` and bullet characters
  that a translator cannot see are load-bearing.
- **Detection signal:** the i18n checklist item "no `\n` inside a `.()` string"; the release gate's
  padding check does not look for newlines.
- **Prevention rule:** one `private$.drawNotice(paragraphs)` helper joins the paragraphs, so each
  `.()` wraps a single complete sentence. A test asserts no `.()` in the file contains `\n`.

---

## 2026-09-15 — lassocox release check: a policy fixed in the shared coder, not in a sibling copy

### lassocox inferred the event from level order and numeric size

- **Failure mode:** With no Event level, lassocox took `sort(levels)[2]` for a factor
  ("Died"/"Survived" made *Survived* the event) and `max()` for numeric codings such as 1/2.
  With no Censored level it took `min()`, so a 1/2 outcome with event 1 stopped with "Event level
  and censored level must be different". The same day's multisurvival fix had already made
  `.defineEventIndicator()` refuse to guess, but lassocox keeps its own two-level coder.
- **Detection signal:** `/check-function lassocox --profile release`, while explaining why
  `censorLevel = NULL` changed no output; the `.a.yaml` description documented the guess as intended.
- **Prevention rule:** When an outcome-coding policy changes, grep every coder, not only the shared
  helper (`observed_levels[2]`, `max(observed`, `levels(x)[2]`). Only numeric 0/1 has a default; the
  censored level may default to the other observed value. Guarded by
  `tests/testthat/test-lassocox-event-coding.R`.

---

## 2026-09-15 — jamovi library audit round 3 (jsurvival): why written rules did not hold

### Guides taught `requiresData: true` as boilerplate

- **Failure mode:** `multisurvival` `plot_adj` / `survMetricsPlot` refit the Cox model from
  `self$data` in the renderer without `requiresData: true` → "Data contains no (complete) rows"
  on resize, `.omv` reopen and export (HIGH); 29 other images carried the flag for nothing.
  Every guide example showed the flag, and the plots guide table gave its default as `true`
  (jmvcore's is `FALSE`).
- **Detection signal:** Library reviewer; confirmed in jmvcore 2.7.38 source (`run()` nulls
  `private$.data`; `.createImage()` re-reads only for `requiresData`). Invisible to testthat
  because the R wrapper passes `data =` (`.dataProvided` defaults `TRUE`).
- **Prevention rule:** `tools/release_gate.py` `check_requires_data` traces each renderer through
  its `private$` helpers (FAIL for shipped analyses). Guide §15. When a rule says "renderers run
  without `.run()`", apply it to every renderer input, not only `image$state`.

### Templates taught the catch-all `tryCatch` around `reject()`

- **Failure mode:** `lassocox` `.run()` wrapped all validation in `tryCatch(error=)`, swallowing
  33 `jmvcore::reject()` messages and deleting `.init()` rows (MEDIUM). The same shape was in the
  `create-function` `.b.R` template and notices guide §8.
- **Detection signal:** Library reviewer.
- **Prevention rule:** Template and guide corrected; guide §16. Wrap only the third-party call;
  an uncoded `reject()` cannot be told apart from a library error by class.

### A noisy check and instance-level fixes let a known class recur

- **Failure mode:** 14 new `.()` strings with a leading space/punctuation after August's sites
  were fixed. The checklist grep `'\.\(" |\ "\)'` returned 200 hits on jsurvival (every
  `collapse = ", "`), so nobody could read it. `CollapseBox` Title Case (§12) had no check at all.
- **Detection signal:** Reviewer; the tightened regex finds all 14 (the report names 13 locations; the 14th is `survivalcont.b.R:1554`).
- **Prevention rule:** A rule ships with a machine check validated against the reviewer's list
  (`check_i18n_padding`, `check_collapsebox_titlecase`). A check with hundreds of hits is not a check.

### Generator counted commented-out refs as citations

- **Failure mode:** `_updateModules.R` `collect_used_refs()` matched `#   refs: ggstatsplot`, so the
  per-submodule trim kept a dead `00refs.yaml` entry.
- **Detection signal:** Reviewer flagged the key; `grep` found only a commented-out reference.
- **Prevention rule:** Skip comment lines in the extractor (fixed). Audit refs in the generated
  submodule, not only the umbrella.

### Reviewer's fix would have reintroduced a crash

- **Failure mode:** The report proposed `.()` around two `reject()`s in `.eventIndicator()`, a
  file-level helper — issue #122 ("object 'self' not found").
- **Detection signal:** File header comment + jmvcore source (`.()` = `eval.parent(self)`).
- **Prevention rule:** Verify the suggested fix, not only the problem. Guide §9 and the i18n guide
  now say so explicitly.

### Fix pass: a failed `prepare()` exited 0, and my YAML check could not see why

- **Failure mode:** Adding `url:` to the `dichotomizing` citation created a duplicate key — the
  umbrella entry already had a DOI url on the line just past a truncated `grep -A8`. PyYAML's
  `safe_load` accepted the file silently; jamovi's compiler rejected it, and
  `jmvtools::prepare()` printed the parse error but **exited 0**, so no `.h.R` was regenerated.
  The reviewer had seen an older submodule copy, not a missing url in the source.
- **Detection signal:** The prepare log tail showed a YAML error at `00refs.yaml:1597`, and
  `git diff --stat R/*.h.R` was empty although 29 `requiresData` lines had been removed.
- **Prevention rule:** Never trust `prepare()`'s exit status: after every run, check the log for
  errors **and** confirm the expected generated diff exists. Don't validate jamovi YAML with PyYAML
  alone (duplicate keys pass). Read a YAML block to its end, not through a fixed `-A` window, and
  compare the umbrella source with the submodule before "fixing" what a reviewer saw there.

## 2026-09-10 — stagemigration deep audit and repair

### Declared options "dead" by searching only the backend

- **Failure mode:** The dead-option scan read `.b.R` and helper files but not `.r.yaml`
  `visible:` expressions. `cureModelComparison`, `generateCureSummary` and
  `generateForestSummary` gate their tables purely through `visible:` and were reported dead
  (29 genuinely dead became "32"). An earlier session had likewise reported those three tables
  "never populated".
- **Detection signal:** Tracing each table to its populate function, then that function to a
  caller (lines 28468, 28556, 27469).
- **Prevention rule:** An option is wired if it appears in `.b.R`, any helper R file, or any
  `.r.yaml` `visible:` / `clearWith:` expression. An output is populated only once you have found
  both the populate function and a call to it.

### ugrep `$` anchor trap recurred despite being logged

- **Failure mode:** Four more false conclusions this session from `grep` patterns containing
  `$` (`self$results$x`, `self$options$x`), although the rule was already logged today in the
  survivalPower section.
- **Detection signal:** Python scans of the same code disagreed; a probe showed ugrep 7.8.4
  returns 0 for `grep 'self$results$foo'` and 1 with `-F`.
- **Prevention rule:** A logged rule is not a habit. Default to `grep -F` or Python for any
  pattern containing `$`, and treat a 0 from such a grep as unverified.

### Attributed each UI control the previous control's label

- **Failure mode:** Label extraction scanned a fixed line window around `name:` and took the
  first `label:`, which usually belonged to the control above. Reported `frailtyAdvancedInference`
  as labelled "[Experimental] Cure Models" and missed that the real mislabel was
  `optimizeForLargeDatasets` ("n>1000" for code gated at 10,000).
- **Detection signal:** The extracted label for `enableAccessibilityFeatures` matched a
  different option's `.a.yaml` description.
- **Prevention rule:** Parse `.u.yaml` controls by `- type:` list-item boundaries, never by a
  fixed line window.

### Audit recommended the Notice API that CLAUDE.md says breaks serialization

- **Failure mode:** The report's actionable fix used `jmvcore::Notice` + `results$insert()`,
  which `CLAUDE.md` documents as failing protobuf serialization.
- **Detection signal:** Re-reading `CLAUDE.md` before implementing.
- **Prevention rule:** Check `CLAUDE.md`'s known-issue notes before recommending an API
  pattern in a report, not only before writing code. Here: HTML notices per `R/waterfall.b.R`.

### Nearly deleted a results item that still had ten live writers

- **Failure mode:** Planned to delete the hidden `mydataview2` debug item after a
  `grep ... | head -6` showed only its obvious writer. Ten more writers (multi-state, competing
  risks, random forest, cure) were sending real user warnings into it; deletion would have
  crashed each with `NULL$setContent()` ("attempt to apply non-function").
- **Detection signal:** An untruncated reference listing before editing.
- **Prevention rule:** Never infer the full reference set from truncated output. Before deleting
  a schema item, enumerate every reference. A contract test now asserts every
  `self$results$<item>` in `stagemigration.b.R` exists in `.r.yaml`.

### Made an option functional without adding it to clearWith

- **Failure mode:** A previous session wired `confidenceLevel` into ~85 interval computations
  but left it out of `clearWith` on all 40 CI-bearing tables; 34 are `rows: 0` + `addRow` with no
  `deleteRows()`, so changing the level would accumulate stale rows.
- **Detection signal:** The `check-function-full` clearWith audit.
- **Prevention rule:** When an option starts driving an output, add it to that output's
  `clearWith` in the same change.

### Differential probes that could not show an effect

- **Failure mode:** Probed `showMigrationMatrix` at `TRUE` (its default) and `confidenceLevel`
  with no CI-bearing table enabled; both came back "NON-EFFECTIVE" although both work.
- **Detection signal:** The results contradicted earlier verified evidence.
- **Prevention rule:** Probe every option at a non-default value, with the output it drives
  enabled.

### Test asserted two p-values differ when both underflowed to zero

- **Failure mode:** A test meant to show Gray's test differs from the cause-specific log-rank
  used effects so strong that both p-values were 0, and `all.equal(0, 0)` is `TRUE`.
- **Detection signal:** The test failed against correct code.
- **Prevention rule:** Build the scenario so the two quantities are designed to diverge (equal
  cause-1 hazard, different competing hazard) and confirm it across seeds (40/40 and 36/40 here)
  before pinning one.

### Promoted internal messages to user-facing notices without auditing them

- **Failure mode:** Rerouting validation output from `warning()` to notices, I (a) merged the
  validator's informational bucket ("Event level used: 1", "Removed N incomplete cases") into the
  same WARNING notice as real data-quality warnings, putting a yellow banner on every clean run; and
  (b) surfaced `stagemigration_checkSampleSize()` text verbatim, including the MARGINAL message
  "25 events - adequate for comprehensive analysis", which states the opposite of the truth (25 is
  below the 100 recommended), and "NOTICE:"/"WARNING:" prefixes that contradicted each notice's
  own severity.
- **Detection signal:** A runtime check that printed every notice's type *and content*, not just
  titles.
- **Prevention rule:** Before making hidden text visible to users, read every message that can
  reach the new sink: check its wording against the condition that emits it, and keep separate
  buckets separate. Verify with rendered content, not titles or counts.

### A sibling-pattern test that only matched one syntactic form

- **Failure mode:** After fixing "p = <1e-04" wording, the regression test matched only
  `sprintf("... p = %s", format.pval(...))` on a single line, so it passed while
  `paste("p =", format.pval(x))` in the clinical-interpretation table still rendered
  "p = < 2.22e-16".
- **Detection signal:** A deliberate scan of every remaining `format.pval(` call.
- **Prevention rule:** When pinning "this defect class is gone", enumerate the call sites of the
  underlying function and test every construction form (sprintf, paste, multi-line), not only the
  one just fixed.


### A rename left one reference to the old name behind

- **Failure mode:** Fixing clinical NRI to apply ONE risk threshold to both systems, I replaced
  `old_threshold`/`new_threshold` with `risk_threshold` but left `threshold = old_threshold` in the
  return `list()`. The name is undefined there, the `tryCatch` handler returns NULL, and the
  "Clinical NRI (high-risk threshold)" row silently disappeared. On the bundled cohort the lost row
  is NRI 0.164 (95% CI 0.090-0.237, p = 1.3e-5).
- **Detection signal:** `/review-function` lifted every R6 method to a top-level function and ran
  `object_usage_linter` (blind inside `R6Class`). A runtime call caught
  "object 'old_threshold' not found" and returned a result once the name was defined.
- **Prevention rule:** After renaming a local, search the whole method for the old name. Any
  function whose error handler returns NULL needs a test that asserts a non-NULL result.

### Fixed a field's meaning on code paths that never run

- **Failure mode:** I removed `sqrt()` from two readers of timeROC's `inference$vect_sd_1` (already
  an SE) and missed the third, in `.populateROCAnalysis`. None of the three runs: with one requested
  time, timeROC returns slots for t = 0 and t, and the module reads `AUC[1]`, the NA t = 0 slot. Every
  time-dependent ROC therefore uses the pROC fallback, which drops patients censored before t.
- **Detection signal:** Printing a single-time timeROC object: `times: 0 26.25`, `AUC: NA 0.712`.
- **Prevention rule:** When correcting how a field is read, enumerate every reader (`grep -F`), and
  prove the path is reachable by running it and checking the value. A fix on dead code is not a fix.


### Deleted "unused" locals that formulas read by name

- **Failure mode:** Removing the 113 locals that `object_usage_linter` reported as assigned but unused,
  I deleted 8 that were read only through formula strings (`as.formula(paste("surv_obj ~", stage))`
  resolves `surv_obj` in the method frame). Every affected method (cross-validation, pseudo-R2, SHAP
  models, interaction detection, stage-specific C-index) would have failed inside a `tryCatch` that
  returns NULL, with no visible error.
- **Detection signal:** A follow-up scan of each method body for the removed names inside string
  literals, run before any further edit.
- **Prevention rule:** A linter's "unused" is a candidate list, not a verdict. Before deleting a local,
  search its method for the name inside quotes and NSE calls, and keep RHS calls with side effects,
  RNG use, or a meaningful error path.

- **Addendum (release review):** The string-literal guard added after the first catch missed locals used in
  UNQUOTED formulas (`survfit(migrated_surv ~ 1)`): codetools skips formula contents whether quoted or not.
  29 more assignments were deleted from Will Rogers, survival-comparison, frailty, cut-point and homogeneity
  methods, and were restored with a textual check (keep any local named anywhere else in its method). The
  runtime battery passed because it never ran those methods; the release review's numeric check of
  `.calculateWillRogersEffect` exposed it. Prevention: a cleanup that deletes code needs a runtime pass over
  every method it touched, not only the methods a battery happens to cover.

### Reported Fine-Gray as missing from a stale summary

- **Failure mode:** The `/review-function` report stated "no Fine-Gray model is fitted" and listed adding
  one as an action item. The claim came from an open-items list carried over a context compaction;
  `.performFineGrayAnalysis` already fits `cmprsk::crr`. Its real defects (crude CIF columns mapped by
  position, `model.matrix` dropping NA rows, positional coefficients) went unreported.
- **Detection signal:** Reading the competing-risks code before implementing the action item.
- **Prevention rule:** Re-verify every inherited "missing feature" claim against the current code before
  it goes into a report; a summary is a lead, not evidence.
### A label case sweep broke indented, hyphenated and proper-noun labels

- **Failure mode:** The sentence-case pass over `.u.yaml` treated the empty string before a label's
  leading spaces as its first word, so "  Clinical Threshold" became "  clinical threshold" and
  "  Show ROC Comparison Plot" kept its verb; hyphenated words kept a capital ("Copy-Ready"); the
  correction pass then produced "Kaplan-meier" and mixed-case `.a.yaml` titles ("Optimal cut-point
  Determination").
- **Detection signal:** Printing every old -> new label before running `prepare()`.
- **Prevention rule:** For bulk text rewrites, print the full mapping and read it before regenerating;
  handle leading whitespace, hyphenated words and a proper-noun list explicitly, and apply case rules
  only to text that is otherwise in the target style.

## 2026-09-10 — pathagreement audit and repair

### Hiding a failure concealed that a feature had never worked

- **Failure mode:** The clinical summary read results back with `kappaTable$getCell(...)`,
  which returns a jmvcore `Cell` R6 object, not the value. `as.numeric(<Cell>)` failed inside
  a `tryCatch`, the value became `NA`, and the panel was hidden with `setVisible(FALSE)`. The
  summary and its copy-ready report sentence had never been generated for any dataset.
- **Detection signal:** Replacing the silent hide with a visible "could not be generated"
  message, then a test asserting the summary text exists.
- **Prevention rule:** Use `table$getCell(...)$value` (or better, pass the computed values
  instead of reading results back). Never hide an output on failure: a visible message turns
  a permanent silent failure into a test failure.

### A swallowed error silently dropped every categorical rater characteristic

- **Failure mode:** The association test read `fisher.test()$statistic`, which does not exist
  for an r x c table. The effect size became `numeric(0)`, the interpretation threw
  "argument is of length zero", `tryCatch` returned `NULL`, and the characteristic row
  vanished. On the shipped META_ data only "Experience" was ever reported.
- **Detection signal:** A characteristic present in the data was missing from the table;
  calling the helper directly returned `NULL`.
- **Prevention rule:** A `tryCatch(..., error = function(e) NULL)` that feeds a table must be
  exercised by a test that asserts the row exists. Read the return value of a test function
  (`names(fisher.test(...))`) before indexing a field.

### A tidy-looking index labelled precise estimates "Unstable"

- **Failure mode:** Bootstrap "stability" was `|mean / SE|` with thresholds, so a kappa of
  -0.002 with SE 0.04 was called "Unstable (low variability)". The kappa it bootstrapped was
  also raters 1-2 only, under the label "kappa".
- **Detection signal:** Running the analysis on low-agreement data with many cases.
- **Prevention rule:** Report uncertainty as an interval, not a ratio that mixes size and
  precision. A statistic's label must state which raters it covers.

### Changed user-facing text without grepping the tests that assert it

- **Failure mode:** Rewording messages for translation broke two assertions in
  `test-pathagreement-refinements.R`, which had never run because it sourced the backend by an
  absolute `/Users/...` path.
- **Detection signal:** Running every `test-<fn>*.R` file, not only the ones known to work.
- **Prevention rule:** Before changing message text, `grep -rn` the old wording across
  `tests/`. Never source package files by absolute path in a test; bind internals with
  `getFromNamespace()`.

### Interpretation text claimed clinical suitability from a point estimate

- **Failure mode:** Kappa >= 0.8 was "suitable for all clinical applications including
  critical diagnoses", ignoring the confidence interval, prevalence and the consequence of
  disagreement. Three different kappa band schemes appeared in one analysis.
- **Detection signal:** Reading every interpretation string against the statistic it describes.
- **Prevention rule:** Generated interpretation describes the estimate with a cited convention
  and states what it cannot establish; it never certifies clinical use.

### An upstream package renamed its result rows and ICC went silently empty

- **Failure mode:** `.performICCAnalysis` indexed `psych::ICC(...)$results["ICC2", "ICC"]`.
  psych 2.x names the rows `Single_random_raters` and keeps `ICC2` in a `type` column, so
  every value was `NA` and the table read "Unable to calculate" with no error. Behind it,
  `as.factor()` re-sorted the categories alphabetically (ICC 0.44 instead of 0.70).
- **Detection signal:** Running the analysis on bundled ordinal data and reading the row.
- **Prevention rule:** Index library results by a documented field (`type`), never by a
  row name. A test must assert a finite value equal to the library's own output, so an
  upstream rename fails loudly.

### An invented sample-size formula

- **Failure mode:** Sample-size planning used `(z_a + z_b)^2 * k(1 - k) / precision^2`,
  divided by 3 "for 3 raters" and multiplied by 1.2 "for multiple testing". None of it has a
  derivation; it understated the required cases 1.6-8.5-fold against Rotondi & Donner.
- **Detection signal:** Comparing the default output with `kappaSize`, which the module
  already imported for three other analyses.
- **Prevention rule:** Planning and inferential formulas come from a cited method or an
  established package, with a test against that package. Search the module for an existing
  implementation before writing one.

### Tightening a threshold silently disabled a dependent option

- **Failure mode:** "Majority" used `ceiling(n/2)`, so 2 of 4 raters was a majority.
  Making it strict (`floor(n/2) + 1`) is correct, but tie-breaking lived inside the
  threshold branch, where a tie can no longer occur - the `tie_breaking` option would have
  stopped doing anything with no error.
- **Detection signal:** The existing `global_mode` regression test encoded the old
  semantics; tracing which branches can still be reached after the change.
- **Prevention rule:** When a threshold changes, list every option whose code runs inside
  that branch and re-establish where it applies. "Consensus achieved" must count only the
  outcome the label names, not placeholders such as `ARBITRATION_NEEDED`.

### Weighted agreement coefficients computed on an alphabetical category order

- **Failure mode:** Switched Gwet's AC2 and Krippendorff's alpha to `irrCAC` without passing
  `categ.labels`. irrCAC then sorts categories alphabetically, so Benign < Atypical <
  Malignant was weighted as Atypical < Benign < Malignant: ordinal alpha 0.595 instead of
  0.042, AC2 0.562 instead of 0.123. Shipped for one pass as a "correctness fix".
- **Detection signal:** A constructed data set with known one-step vs two-step
  disagreements, run with and without `categ.labels = levels`.
- **Prevention rule:** When adopting a library for a weighted/ordinal statistic, confirm
  how it orders categories before trusting it. Test on a scale whose alphabetical order
  differs from its clinical order.

### A library's "Krippendorff's alpha" was not Krippendorff's alpha

- **Failure mode:** Replaced a nonexistent `krippendorff.alpha()` call with
  `irrCAC::krippen.alpha.raw()` and shipped it as a fix. Its `"ordinal"` and `"linear"`
  weights are Gwet's schemes, not Krippendorff's frequency-based metric: ordinal .834 and
  interval .800 on Krippendorff's own worked example, whose published values are .815 and
  .849. Passing `categ.labels` (the previous lesson) fixed the ordering but not this.
- **Detection signal:** Three implementations disagreed in the third decimal on random
  data; Krippendorff's (2011) published example separated them (`irr::kripp.alpha` matched
  all four levels).
- **Prevention rule:** Validate an agreement coefficient against the method author's
  published worked example before shipping it, not against another library or the
  module's own arithmetic. Keep that example as a regression test.

### A differential harness produced false verdicts

- **Failure mode:** The option-by-option harness reported crashes and NO-EFFECTs that were
  its own bugs: `vars = V` captured the symbol name `"V"` (twice), options were toggled
  without their enabling option, and `sub("_.*", "", name)` turned `consensus_method` into
  `consensus`.
- **Detection signal:** Verdicts contradicted the code (`clusteringMethod` is read and
  passed to `hclust`; the reported error was "invalid 'row.names' length").
- **Prevention rule:** Call wrappers via `do.call(fn, list(...))` with values, test each
  option inside its enabling context, and never derive option names by string surgery.
  Confirm a NO-EFFECT by reading the code path before reporting it.

### A test suite that never ran looked green

- **Failure mode:** All 36 `test-pathagreement.R` tests skipped because
  `data(..., package = "ClinicoPath")` needs an installed build. Fabricated plots, a
  default-configuration crash and a phantom method all passed.
- **Detection signal:** Reading the skip reasons, not the summary line.
- **Prevention rule:** Treat an all-skip suite as a failure. Load fixtures from the source
  tree (`helper-pathagreement.R`).

### A placeholder that impersonated results

- **Failure mode:** Trend, bias and difficulty plots drew hardcoded vectors and `runif()`
  under authoritative titles, next to tables computed from the real data. A 7-rater
  "Minimal bias" table sat beside a 4-rater plot flagging "Moderate bias".
- **Detection signal:** Rendering the plot on data with a deliberately different shape.
- **Prevention rule:** Grep renderers for `runif(`, literal numeric vectors and
  "Placeholder". A plot's test must assert that the plotted data equals its table.

### A double-quoted grep for `$` matched nothing and produced a false claim

- **Failure mode:** `grep -n "options\$sft"` and `grep "private\$\.messages"` treated `$`
  as an end-of-line anchor, returned zero hits, and led to reporting live code as unused
  ("messages are never rendered").
- **Detection signal:** A later single-quoted search found the calls.
- **Prevention rule:** Single-quote grep patterns and write `$` as `[$]`. A zero-hit search
  is a claim that needs a second, differently-built search before it is reported.

## 2026-09-10 — survivalPower audit and repair

### A design adjustment was applied to one analysis type only

- **Failure mode:** Multi-arm shared-control, cluster design-effect and group-sequential
  adjustments were added to the *sample-size* path. Power, detectable effect and duration
  kept treating n as a plain two-arm fixed trial, and log-rank and non-inferiority ignored
  interim looks entirely: a 3-arm trial sized at 1059 for 80 percent reported 93.8 percent
  power, and a cluster trial sized at 2012 reported 99.9 percent. The detail tables
  recomputed their own numbers and disagreed with the headline.
- **Detection signal:** Round trip. Run the power analysis at the n the sample-size analysis
  returned; anything other than the target power is a bug.
- **Prevention rule:** When adding an adjustment, grep every analysis-type branch (sample
  size, power, effect, duration) and every test type; add a round-trip test per design.
  Detail tables must read the headline's numbers, never recompute them.

### An unexamined library default changed the design

- **Failure mode:** `gsDesign::gsSurv()` defaults to `test.type = 4`, a non-binding futility
  bound. The options exposed only efficacy spending and the table only efficacy bounds, yet
  the 3-look O'Brien-Fleming N was 618 instead of 588. Its own regression test used the same
  default as "ground truth", so it locked the error in.
- **Detection signal:** Comparing against `test.type = 1` while reviewing what the UI offers.
- **Prevention rule:** Pass every design-defining argument explicitly (test type, sidedness,
  spending functions). A test's reference call must not share the implementation's defaults.

### Diff tool reported only the first difference per table

- **Failure mode:** The golden-output diff printed the first differing row of each table, so a
  sensitivity table where all four rows changed looked like a one-row change. Separately, a diff
  that found only row-name changes printed nothing for 61 items, which looked like a silent failure.
- **Detection signal:** "Identical" rows 2-4 whose inputs had provably changed; "61 differing
  items" with no detail lines.
- **Prevention rule:** A verification diff must enumerate every difference (or print an explicit
  count per item) and state when differences are attribute-only (row names from rowKeys).

### Unanchored substring search selected the wrong YAML block

- **Failure mode:** `s.index("    - name: clinical_interpretation")` first matched a table
  *column* `          - name: clinical_interpretation`, because the 10-space line contains the
  4-space pattern.
- **Detection signal:** The script's own count assertion on the selected block failed before
  writing.
- **Prevention rule:** Anchor YAML item searches on a line start and exact indent
  (`\n    - name: X\n`). Assert on the selected segment before editing it.

### Sensitivity table compared two different formulas

- **Failure mode:** Scenarios used a 0.67 average-follow-up approximation without dropout; the
  base case came from the exact headline. The "change" mixed models, and for a longer control
  median the crude path gave a *smaller* N (554 vs 583) where the exact answer is larger (644).
- **Detection signal:** A zero-perturbation scenario should report no change; recomputing each
  scenario through the headline machinery disagreed.
- **Prevention rule:** Base case and scenarios must go through one function. Test invariance
  (unchanged input gives 0 percent) and that a scenario equals a full run at that value.

### A plot layer was silently dropped

- **Failure mode:** `ggplot(...) + geom() + if (cond) { plot <- plot + layer }` never adds the
  layer; the renderer still returned TRUE, so state and render tests passed.
- **Detection signal:** Counting `$layers` on the printed plot (2, expected 3).
- **Prevention rule:** Add conditional layers in a separate statement; build plots in a testable
  builder and assert the layer count.

### Test asserted a validation at the wrong entry point

- **Failure mode:** `expect_error(<fn>Options$new(number_of_arms = 2.5))` failed although the
  `type: Integer` fix works: `OptionInteger` validates in `check()`, which `run()` calls.
- **Detection signal:** Tracing construction, `check()`, and `run()` separately.
- **Prevention rule:** Test option validation through `run()` or `check()`, not construction.

### Overwrote an existing file after inferring it did not exist

- **Failure mode:** Concluded `jamovi/js/survivalPower.events.js` was missing from
  `ls jamovi/js | head`, which truncated the listing before `s`. Wrote a "new" file over
  a working handler, and reported the presets as dead when they were not.
- **Detection signal:** `git status --porcelain` showed ` M` (modified), not `??` (new).
- **Prevention rule:** Before creating a file, test the exact path
  (`test -e <path>` / `git ls-files <path>`). Never infer absence from a truncated
  listing (`head`, paged output). Before overwriting, look at the target.

### New statistical formula validated against the wrong reference

- **Failure mode:** Conditional power used the fixed-design drift `z_{a/2} + z_b`; a
  group-sequential design carries more information, so it understated CP by ~2.5 points.
  A first comparison against `gsDesign::gsCP` was invalid (it returns a design object,
  not a probability) and so proved nothing.
- **Detection signal:** Direct simulation of the B-value process disagreed (83.9% vs 86.4%).
- **Prevention rule:** Validate any new statistical quantity against a from-first-principles
  simulation, not against a library call whose return shape you have not confirmed, and
  never against the module's own arithmetic.

### Fixed one instance of a formatting bug, missed its siblings

- **Failure mode:** Corrected `round(alpha * 100)` ("2%" for 2.5%) in the report sentence
  but left the same expression in five other narrative sites.
- **Detection signal:** A regression test asserted on the whole interpretation panel,
  not only the sentence being fixed, and still found "2% significance".
- **Prevention rule:** After fixing a string/formatting defect, `grep` the pattern
  file-wide before declaring it fixed. Write the test against the rendered output, not
  the one call site.

### Same root cause patched at one caller while siblings stayed broken

- **Failure mode:** Six sites read `self$options$effect_size` raw instead of
  `.get_effect_hr()`; three copies of the effect-size solver had different brackets.
  Fixing one caller at a time left the plain-language summary inverting the conclusion.
- **Detection signal:** Comparing each narrative output against the value the analysis used.
- **Prevention rule:** When a derived value exists (`.get_effect_hr()`), grep for every
  raw read of its input. Consolidate duplicated solvers instead of patching each copy.

### `.u.yaml` `enable:` written with `==` inside an `||` chain

- **Failure mode:** Wrote `(test_type=="rmst_test" || effect_size_type=="rmst_difference")`.
  The client-side binding parser folds strictly left to right and does not list `==` as
  an operand form.
- **Detection signal:** Existing memory note on the `enable:` grammar.
- **Prevention rule:** Test List levels with the documented `name:level` form:
  `(test_type:rmst_test || effect_size_type:rmst_difference)`.

### Test inputs chosen outside the schema

- **Failure mode:** A test used `simulation_runs = 200` (schema `min: 1000`) and a
  pairwise reference computed at a different `allocation_ratio` than the case under test.
- **Detection signal:** Run error "simulation_runs must be between 1000 and 1e+05";
  a 942-vs-1032 mismatch.
- **Prevention rule:** Read the option's `min`/`max` in `.a.yaml` before choosing test
  inputs, and hold every parameter but the one under test fixed in a reference case.

### Wrongly concluded `private$.checkpoint()` did not exist

- **Failure mode:** Refused to add `private$.checkpoint()` to a 10,000-iteration Monte Carlo
  loop, reporting that it was absent from `jmvcore::Analysis` and unused in the module. Both
  claims were false: it is a `jmvcore::Analysis` private method called from 83 `.b.R` files,
  and `CLAUDE.md` says so explicitly. The evidence came from two searches that silently return
  nothing: `ls(Analysis$private_methods)` hides names starting with `.`, and
  `grep "private\$\.checkpoint()"` hands grep a `$` it reads as an end-of-line anchor.
- **Detection signal:** The user pointed to the project guidance; `grep -F` found 480+ calls.
- **Prevention rule:** When a search contradicts written project guidance, distrust the
  search. Search R accessors with `grep -F` (fixed string), and list R6 members with
  `names()`, never `ls()`. An empty result from either is not evidence of absence.
- **Placement rule it surfaced:** on restart, `.checkpoint()` raises an *error*-class
  condition, so any enclosing `tryCatch(error = ...)` swallows the restart. Re-raise it.
