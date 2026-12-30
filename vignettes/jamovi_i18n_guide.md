# The Complete Guide to Internationalization (i18n) in jamovi Development

This is the comprehensive guide to implementing internationalization and localization in jamovi module development. Internationalization enables your module to support multiple languages, making statistical analyses accessible to users worldwide. This guide covers everything from basic string marking to complete translation workflows.

## Table of Contents

1. [Introduction: Understanding jamovi i18n](#1-introduction-understanding-jamovi-i18n)
2. [The Translation Architecture](#2-the-translation-architecture)
3. [Marking Strings for Translation](#3-marking-strings-for-translation)
4. [Translation Workflow with jmvtools](#4-translation-workflow-with-jmvtools)
5. [Best Practices for Translatable Strings](#5-best-practices-for-translatable-strings)
6. [Working with .po and .pot Files](#6-working-with-po-and-pot-files)
7. [Advanced Translation Patterns](#7-advanced-translation-patterns)
8. [Clinical Terminology Guidelines](#8-clinical-terminology-guidelines)
9. [Integration with Weblate](#9-integration-with-weblate)
10. [Complete Examples](#10-complete-examples)
11. [Troubleshooting Common Issues](#11-troubleshooting-common-issues)
12. [References and Resources](#12-references-and-resources)

---

## 1. Introduction: Understanding jamovi i18n

### What is Internationalization (i18n)?

Internationalization (i18n) is the process of designing software so it can be adapted to various languages and regions without engineering changes. For jamovi modules, this means:

- **User-facing strings** can be translated into multiple languages
- **Statistical terminology** is presented in the user's preferred language
- **Clinical guidance** reaches healthcare professionals worldwide
- **Accessibility** is improved for non-English speaking researchers

### Why i18n Matters for jamovi Modules

**For Users:**
- Access to statistical analysis in their native language
- Reduced cognitive load when interpreting results
- Increased confidence in understanding methodology
- Better integration into local clinical workflows

**For Developers:**
- Broader user base and greater impact
- Contribution to global research accessibility
- Integration with jamovi's multilingual ecosystem
- Professional-grade software development practice

### The jamovi i18n System

jamovi stores translations in **gettext**-format catalogs (`.pot`/`.po`) but runs its **own** lookup at runtime. R does ship a rudimentary translation system, but it cannot change language "on the fly" within a running R process, so jamovi had to provide its own (official tutorial: https://dev.jamovi.org/tutorial/tuts0204-translation/).

```
Source code → String extraction → .pot template → .po translations → Runtime lookup
```

**Key Components:**
- **`.()` function** - Marks strings for translation in R code
- **jmvtools** - Extracts and manages translation catalogs
- **.pot files** - Portable Object Template (translation template)
- **.po files** - Portable Object (language-specific translations)
- **Weblate** - Web-based translation platform (optional)

### Quick Start: The 3-Step Process

1. **Mark strings for translation** using `.()` function
2. **Extract strings** using `jmvtools::i18nCreate()` and `i18nUpdate()`
3. **Translate** the generated .po files (manually or via Weblate)

---

## 2. The Translation Architecture

### How Translation Works at Runtime

```r
# In your .b.R file:
message <- .('Analysis completed successfully')

# At runtime:
# 1. jamovi checks user's language setting (e.g., 'tr' for Turkish)
# 2. Looks up translation in jamovi/i18n/tr.po
# 3. Returns translated string or falls back to original
```

### The `.()` Translation Function

**What it does** (two roles, per the jamovi tutorial):
1. **Development time** - tells the jamovi-compiler / jmvtools that the surrounded string needs translating, so it can be extracted into the catalog "database" of strings
2. **Runtime** - looks up the translated-string database for the present language and returns the match to the caller (falls back to the original text)

**Source:** `jmvcore` package

**Usage:**
```r
# NAMESPACE - lets you write the terse .('Too few samples')
# instead of jmvcore::.('Too few samples')
importFrom(jmvcore, .)

# Use in code
.('Your translatable string here')
```

A blanket `import(jmvcore)` in NAMESPACE (ClinicoPath's current setup) also exposes `.`. Add the import through roxygen (`#' @importFrom jmvcore .`) rather than editing NAMESPACE by hand.

### Automatic vs Manual Translation

**Automatically Translated (no `.()` needed):**
- Strings in `.a.yaml` (analysis options). A `type: File` option's `title:` is extracted like any other; its `extensions:` are not.
- Strings in `.r.yaml` (results definitions), including the static `content:` of a `type: Text` result (jamovi 28.3+): it is extracted and translated at run time. Text written with `setContent()` in `.b.R` still needs `.()` ([7.6](#76-markdown-in-text-results-jamovi-283)).
- Strings in `.u.yaml` (user interface)

**Require Manual Marking with `.()`:**
- Dynamic strings in `.b.R` (backend code)
- Error messages
- Warning messages
- Formatted output strings
- Conditional text

### File Structure

```
your-module/
├── jamovi/
│   ├── your-function.a.yaml    # Auto-extracted
│   ├── your-function.u.yaml    # Auto-extracted
│   ├── your-function.r.yaml    # Auto-extracted
│   └── i18n/
│       ├── catalog.pot         # Translation template
│       ├── en.po               # English (source)
│       ├── tr.po               # Turkish
│       ├── de.po               # German
│       └── ...                 # Other languages
└── R/
    └── your-function.b.R       # Manual `.()` wrapping
```

---

## 3. Marking Strings for Translation

### 3.1 Setting Up NAMESPACE

**First step:** Import the `.()` function

```r
# Add to NAMESPACE file
importFrom(jmvcore, .)
```

**Why:** Makes `.()` available without `jmvcore::` prefix

### 3.2 Basic String Wrapping

**Pattern:**
```r
.('Your translatable string')
```

**Examples:**
```r
# Simple messages
message <- .('Analysis completed successfully')
warning <- .('Some groups have zero counts')
error <- .('Please select at least one variable')

# Table titles
title <- .('Descriptive Statistics')

# Column headers
colTitle <- .('Mean Difference')

# Button labels
buttonLabel <- .('Calculate')
```

### 3.3 Error and Warning Messages

**From jamovi core (ancova.b.R):**
```r
singularErrorMessage <- .("Singular fit encountered; one or more predictor variables are a linear combination of other predictor variables.")

perfectFitErrorMessage <- .("Residual sum of squares and/or degrees of freedom are zero, indicating a perfect fit")
```

**Your implementation:**
```r
# Input validation
if (is.null(self$options$dep)) {
    stop(.("Dependent variable is required"))
}

# Data quality checks
if (any(is.na(data))) {
    warning(.("Missing values detected and removed"))
}

# Statistical warnings
if (n < 30) {
    warning(.("Sample size is small; results may be unreliable"))
}
```

### 3.4 Strings with Placeholders

**Pattern:** Use `{}` for dynamic values

**From jamovi core (ancova.b.R):**
```r
postHocTableTitle <- .('Post Hoc Comparisons - {term}')
```

**Format at runtime:**
```r
# Define translatable template
template <- .('Analysis of {n} observations in {k} groups')

# Fill in values
message <- jmvcore::format(template, list(n = nrow(data), k = nlevels(groups)))
```

**Why `{}`?**
- Translators can reorder placeholders for grammar
- Clear separation between structure and content
- Compatible with gettext standards

**Examples:**
```r
# Multiple placeholders
msg <- .('Found {n_missing} missing values in {var_name}')
msg <- jmvcore::format(msg, list(n_missing = sum(is.na(x)), var_name = 'age'))

# Numeric formatting
msg <- .('Concordance index: {c_index}')
msg <- jmvcore::format(msg, list(c_index = round(c_stat, 3)))

# Conditional content
if (pvalue < 0.05) {
    msg <- .('Significant difference detected (p = {p})')
} else {
    msg <- .('No significant difference (p = {p})')
}
msg <- jmvcore::format(msg, list(p = format.pval(pvalue)))
```

### 3.5 Table Elements

**Column titles and supertitles:**
```r
# From jamovi core (ancova.b.R)
table$addColumn(
    name = paste0(ph[i], '1'),
    title = ph[i],
    type = 'text',
    superTitle = .('Comparison'),  # Translated
    combineBelow = TRUE
)

# Your implementation
table$addColumn(
    name = 'mean_diff',              # Not translated (programmatic)
    title = .('Mean Difference'),    # Translated
    type = 'number',
    superTitle = .('Effect Size')    # Translated
)
```

**Row group labels:**
```r
# From jamovi core (ancova.b.R)
if (self$options$modelTest) {
    table$addRow(
        rowKey = '.',
        list(name = .('Overall model'))  # Translated
    )
    table$addFormat(rowKey = '.', col = 1, format = Cell.BEGIN_END_GROUP)
}

# Your implementation
table$addRow(rowKey = 'desc_stats', list(
    name = .('Descriptive Statistics')  # Translated
))
```

### 3.6 What NOT to Wrap

**Do NOT wrap:**
- Variable names (programmatic identifiers)
- Column/row keys
- Function names
- Object property names
- Numbers (unless part of text)

**Examples:**
```r
# CORRECT
table$addColumn(
    name = 'p_value',              # NOT wrapped - identifier
    title = .('P-value'),          # Wrapped - display text
    type = 'number'
)

# INCORRECT
table$addColumn(
    name = .('p_value'),           # Wrong! - breaks code
    title = .('P-value'),
    type = 'number'
)

# CORRECT - Variable selection
dep <- self$options$dep           # Variable name - not wrapped
if (is.null(dep)) {
    stop(.("Please select a dependent variable"))  # Message - wrapped
}

# INCORRECT
dep <- self$options$.('dep')      # Wrong! - breaks code
```

### 3.7 Strings Requiring `self` Context

**The `.()` function needs access to the analysis object** (the `self` in `self$results$...`). It finds it by **looking for a variable named `self` in the calling function's environment**.

**In R6 member functions (`.init()`, `.run()`, `private$.foo()`):** `self` is defined, so it works transparently.

**In auxiliary functions that are not members of the R6 class:** `self` is absent and the call fails at runtime with `object 'self' not found` (the root cause of ClinicoPath issue #122 in multisurvival). Pass `self` in explicitly, as a parameter literally named `self`. Official tutorial example:

```r
# BAD (will fail)
makeSSString <- function(sstype) {
    if (sstype == 1) {
        # Error: .() cannot find 'self'
        return(.('Type 1 Sum of Squares is not suitable for this data set'))
    }
    NULL
}

# R6 Class
.run = function() {
    message <- makeSSString(sstype)
}

# GOOD
makeSSString <- function(sstype, self) {
    if (sstype == 1) {
        # Success: 'self' is passed in explicitly
        return(.('Type 1 Sum of Squares is not suitable for this data set'))
    }
    NULL
}

# R6 Class
.run = function() {
    message <- makeSSString(sstype, self)
}
```

Because the failure only fires on the branch that reaches the helper, it is data-dependent and easy to miss in testing. Audit: every `.(` inside a top-level `function(` must have a `self` formal.

---

## 4. Translation Workflow with jmvtools

### 4.1 Initial Setup

Install jmvtools (and, for R-side tests, jmvcore) first: [Installing Current jmvtools and jmvcore](jamovi_module_patterns_guide.md#installing-current-jmvtools-and-jmvcore).

**Step 1: Add NAMESPACE import**
```r
# In NAMESPACE file
importFrom(jmvcore, .)
```

**Step 2: Wrap translatable strings**
```r
# In R/*.b.R files
message <- .('Your message here')
```

**Step 3: Create translation directory**
```bash
# Automatically created by jmvtools
# jamovi/i18n/
```

### 4.2 Creating the Base Catalog (POT template)

The official jmvtools commands (they forward to the jamovi-compiler as `jmc --i18n <pkg> --create <code>` / `--update [code]`):

```r
# In R console at module root
# 'catalog' (or 'c') is special-cased: writes jamovi/i18n/catalog.pot
# with the header "Language: c\n"
jmvtools::i18nCreate("catalog")

# English source catalog
jmvtools::i18nCreate("en")
```

**Creates:**
```
jamovi/i18n/catalog.pot
jamovi/i18n/en.po
```

**What happens:**
- Scans all `.a.yaml`, `.r.yaml`, `.u.yaml` files
- Extracts all `.()` wrapped strings from `.b.R` files
- Writes each string as a `msgid` with `#: R/<fn>.b.R` / `#: <fn>/options/<x>.title` source references

Only `catalog.pot` is recognised as the source catalog; any other `*.pot` in `jamovi/i18n/` is skipped with a "skipping unrecognized .pot file" message.

### 4.3 Creating Language-Specific Catalogs

**Create Turkish translation:**
```r
jmvtools::i18nCreate("tr")
```

**Create multiple languages:**
```r
jmvtools::i18nCreate("de")  # German
jmvtools::i18nCreate("fr")  # French
jmvtools::i18nCreate("es")  # Spanish
jmvtools::i18nCreate("pt")  # Portuguese
jmvtools::i18nCreate("ja")  # Japanese
jmvtools::i18nCreate("zh")  # Chinese
```

### 4.4 Updating Catalogs After Code Changes

```r
# No argument = update EVERY .po/.pot in jamovi/i18n/ (catalog.pot, en.po, tr.po, ...)
jmvtools::i18nUpdate()

# One catalog at a time
jmvtools::i18nUpdate("tr")

# Verbose compiler output when an entry looks wrong
jmvtools::i18nUpdate(debug = TRUE)
```

Verified in this repo (~1 minute): `i18nUpdate` adds new `msgid`s, **keeps existing `msgstr`**, and prunes entries whose source is gone. Because it rewrites every catalog, review the `git diff` of `jamovi/i18n/` before committing.

**Manual fallback** — only if `catalog.pot` is missing and `i18nCreate("catalog")` is unavailable:
```bash
cp jamovi/i18n/en.po jamovi/i18n/catalog.pot
# Edit the header so it reads exactly:  "Language: c\n"
```

### 4.5 Complete Workflow Example

```r
# 1. First time only
jmvtools::i18nCreate("catalog")
jmvtools::i18nCreate("en")
jmvtools::i18nCreate("tr")

# 2. Every time strings change (refreshes catalog.pot + en.po + tr.po)
jmvtools::i18nUpdate()

# 3. Translate tr.po (manually or via Weblate), then validate
#    (In terminal)  msgfmt -c -o /dev/null jamovi/i18n/tr.po

# 4. Test translations
# (Install module and change jamovi language setting)
```

---

## 5. Best Practices for Translatable Strings

**First, the text has to be inside `.()` at all.** Every earlier rule in this section is about the
shape of a marked string. A module can satisfy all of them and still show a Turkish user English
paragraphs, because explanation panels, summaries and section headings were written as plain
literals (2026-11-20 jsurvival [LOW]). `python3 tools/release_gate.py` lists the functions that
build four-word runs of English outside `.()` (`check_untranslated_prose`). In a file-level helper
called from analysis methods, jmvcore's `.()` cannot find `self`; shadow it with the caller's
translator, as `.callerTranslator(parent.frame())` does in `R/utils-eventindicator.R`. Each string
wrapped is a new msgid: write its translation in the same change. Review guide section 9, round 9.

For a sentence pasted together around values, wrapping each literal would hand the translator
fragments. Make it one template instead; `tools/i18n_wrap_templates.py` does this for `paste0()`,
`paste()`, `glue()` and the format string of `sprintf()`:

```r
# before
paste0("The median follow-up was ", med, " months.")
# after
.pasteT(.("The median follow-up was {med} months."), med = med)
```

- `.pasteT()` (`R/utils.R`) pastes the pieces of the translated template and the values with
  `paste0()` itself, so vectors, `NULL` and numbers behave as before and a translation may reorder
  or drop a placeholder. `.fmt()` prints an ellipsis for a `NULL` value, which is why a mechanical
  rewrite does not use it. Placeholder names are letters and digits only (no underscore).
- A string that holds ` [` followed later by `]` is cut by jmvcore's translator wherever it has no
  catalogue entry. Keep the sentence whole and pass the bracket as a value:
  `.pasteT(.("... {lb}95% CI: {low} to {high}]"), lb = "[", ...)`.
- Leading punctuation or spaces stay outside the string: `paste0(", ", .("taken from ..."))`.
- Never rewrite translated text with `sub()` or compare it with `==`: the English prefix is gone in
  every other language. Build each wording as its own template (datetimeconverter's timezone note).
- A value that is itself an English word (`"more"`, `"participants"`) needs its own `.()`.
- English that is not prose for the user (generated R code, identifiers the code compares, a
  fallback for callers with no translator) is marked `# i18n-exempt: <why>` inside the function;
  `check_untranslated_prose` reads that.
- **Short labels are invisible to that check.** It counts runs of four or more words, so a file can read 0
  and still show English in every panel: `"<br> Time basis: "` between two translated parts, a plot
  axis title, a table row label. `Rscript --vanilla tools/i18n_scan_literals.R R/<file>.R` lists every
  English literal outside `.()` from the parse tree; read the list and mark what must stay English
  (a code key, a label that is also written to the data sheet) with `# i18n-exempt:`
  (2026-11-23 jsurvival: such labels in all nine analyses on a tree the gate called clean).

Prove the rewrite before translating anything: run every analysis over a set of configurations
with the old and the new sources and compare all text a user reads (it must be identical), then
run the same set under a pseudo-translator and under the real catalogue. In jsurvival this caught
the bracket truncation, a `glue()` that was vectorised over table rows, and a branch the first
set of configurations never reached because an option name was misspelt (jamovi ignores an
unknown option name silently: check names against the options class).

For static HTML panels the rewrite is mechanical:

```sh
python3 tools/i18n_wrap_html_literals.py R/<analysis>.b.R --pairs pairs.json   # dry run; --write applies
Rscript --vanilla tools/i18n_wrap_html_literals_check.R pairs.json               # English output unchanged?
```

Block tags stay outside the string and inline tags inside it. Then, for the translations:

1. Run `jmvtools::i18nUpdate()` in the module whose `tr.po` is the source (the umbrella for a module
   with `i18n_files`, otherwise the sibling) and list the entries with an empty `msgstr`.
2. Take terms and option labels from the catalogue's existing translations before writing any.
3. Check each translation against its source mechanically: same inline tags, same numbers, same
   closing punctuation and edge whitespace, no `{}` or `%s` introduced, every entry covered.
4. `msgfmt -c`, `tools/i18n_rebuild_json.R <module>`, `tools/i18n_carry_translations.py`.
5. Run the analyses with the real `tr.json` and a translator that logs every lookup it returns
   unchanged. Strings that are the same in both languages by design (formulas, references,
   `HR = 2.0`) are the only ones allowed on that list.

Wrapping a literal exposes it to every check that reads `.()` strings: two British spellings in
jsurvival failed the spelling check the moment they were wrapped.

### 5.1 String Structure

**✅ DO:**
```r
# Complete sentences
.('Analysis completed successfully')

# Clear, standalone messages
.('Please select at least one predictor variable')

# Descriptive labels
.('Confidence Interval (95%)')
```

**❌ DON'T:**
```r
# Leading/trailing spaces: translators don't know why they are there and
# may trim them, breaking UI formatting
.(' Analysis completed ')  # Bad

# Fragmented sentences (translators can't reorder or agree the pieces)
paste(.('Analysis'), .('completed'))  # Bad

# Embedded formatting
paste0(.('Results for '), varname, .(' variable'))  # Bad
```

### 5.1b Library-review findings on `.()` usage

All five jamovi library audits raised fragmented translatable strings. Three
sub-cases the sections above don't cover explicitly:

#### A paragraph hard-wrapped across several `.()` calls

```r
# WRONG - one English paragraph split across seven .() calls. Each line break of
#         the ENGLISH layout is baked into the catalog; the translator sees four
#         disconnected fragments, none of which is a sentence, and the second
#         starts AND ends mid-clause. The leading indentation lives inside the
#         translatable string and is easy to drop.
.("  rules of thumb, not validated reference ranges, so they may not suit\n"),
.("  paediatric, ICU, oncology or athlete populations. Which checks run is\n"),
.("  decided by matching the variable NAME, so non-standard naming can skip a\n"),

# RIGHT - one complete paragraph; layout applied in R afterwards
note <- jmvcore::format(
    .("This component cost {points} points. Plausibility bounds are general-population rules of thumb, not validated reference ranges, so they may not suit paediatric, ICU, oncology or athlete populations. Which checks run is decided by matching the variable NAME, so non-standard naming can skip a check or apply the wrong one."),
    points = component_scores$clinical$penalty)
```

**No `\n` and no indentation inside a `.()` string.** Word order *and line length*
both differ across languages, so an English line break in the catalog cannot be
translated correctly even in principle.

#### `jmvcore::reject()` messages need wrapping too

56 of 77 `reject()` calls in `jsurvival` passed a bare string. Those are precisely
the strings a struggling user reads — the "you selected the wrong thing" messages
— and they stay English on a translated install.

```r
# WRONG
jmvcore::reject("Kaplan-Meier function allows maximum of 2 explanatory variables")

# RIGHT
jmvcore::reject(
    jmvcore::format(.("Unsupported date format: {format}"), format = format),
    code = "bad_date_format")
```

Note `reject()`'s second **positional** argument is `code=`, not a value to
interpolate. Pass `code = NULL` explicitly if you need a positional message.

#### Coverage should be even across the module

Two thoroughly translated analyses and two untranslated ones in the same menu
"reads as broken rather than as partial." If you internationalise, do the whole
module — or none of it. Translations are entirely optional and their absence is
not a defect; **partial** coverage is the thing that looks wrong.

#### `.()` needs `self` in the caller frame

`jmvcore`'s `.()` resolves the analysis from the calling frame. Calling it from a
top-level (non-method) helper throws `object 'self' not found` — and because it
only fires on the branch that reaches the helper, it is data-dependent and easy to
miss in testing. Keep `.()` inside R6 methods, or pass the already-translated
string in.

This applies to reviewer suggestions too. The 2026-09-15 library report proposed
wrapping the two `reject()` messages in `R/multisurvival.b.R` `.eventIndicator()` — a
file-level helper — with `.()`. Done literally, that reintroduces issue #122. Give the
helper a `self` argument passed from the calling method, or have the method raise the
translated `reject()`.

### 5.2 Avoid String Concatenation

**❌ Bad - Fragmented translation:**
```r
# Translators can't reorder words
if (std) {
    resids <- paste0(.('Standardized '), .('Residuals'))  # Bad!
} else {
    resids <- .('Residuals')
}
```

**✅ Good - Complete alternatives:**
```r
# Each case has complete translatable string
if (std) {
    resids <- .('Standardized Residuals')
} else {
    resids <- .('Residuals')
}
```

**❌ Bad - the jamovi tutorial's own "Avoid" example:**
```r
# A fragment with a trailing space assembled by format()
resids <- format(.('{}Residuals'), ifelse(std, .('Standardized '), ''))  # Bad!
```

**✅ Good - Placeholder pattern:**
```r
# Complete string with placeholder
if (std) {
    resids <- .('Standardized Residuals')
} else {
    resids <- .('Residuals')
}
```

**❌ Bad - `paste()` and single-word `ifelse()` splices (invisible to padding checks):**
```r
# No leading/trailing space inside .() because paste() supplies spaces —
# check_i18n_padding reads 0, yet translators still get broken fragments!
paste(.('Sample size:'), n_eff, .('weighted observations (from'), nrow(df), .('tabulated rows)'))
paste(.("Lollipop Chart:"), dep_var, .("by"), group_var)
density_interp <- ifelse(d > 0.5, .("highly"), ifelse(d > 0.2, .("moderately"), .("sparsely")))
sprintf(.("(%s connected)"), density_interp)
```

**✅ Good - Whole-sentence templates and whole-phrase branches:**
```r
jmvcore::format(
    .("Sample size: {n} weighted observations (from {rows} tabulated rows)"),
    n = n_eff, rows = nrow(df))
jmvcore::format(.("Lollipop Chart: {dep} by {group}"), dep = dep_var, group = group_var)
density_phrase <- if (d > 0.5) .("highly connected") else if (d > 0.2) .("moderately connected") else .("sparsely connected")
```

`tools/release_gate.py` `check_i18n_splices` (WARN, added 2026-12-05 after `jjstatsplot` 1.1.9)
catches `paste()`/`paste0()` splicing two `.()` literals around a non-literal expression,
single-word lowercase `.()` inside `ifelse()`, and `paste(.("..."), val, sprintf(.("...")))`.
When writing accented eponyms in `.R` files (e.g. `Cramér's V`), use the unbraced escape
`Cram\u00e9r's V` — never braced `\u{00e9}` inside `.()` (the extractor does not decode braced
escapes; `check_i18n_braced_escape`, `check_label_notation`).

### 5.3 Context and Clarity

**Provide enough context for translators:**

**❌ Ambiguous:**
```r
.('Mean')  # Mean what? Average? Unkind?
```

**✅ Clear:**
```r
.('Mean Value')
.('Arithmetic Mean')
.('Group Mean')
```

**Use complete phrases:**
```r
# Good - Complete thought
.('The model did not converge after 100 iterations')

# Bad - Fragmented
.('The model') + ' ' + .('did not converge') + ' ' + .('after') + ' ' + iterations
```

### 5.4 Numbers and Units

**✅ Translate text, keep numbers:**
```r
.('Sample size must be at least {n}')
# Turkish: "Örneklem büyüklüğü en az {n} olmalıdır"
# {n} stays as placeholder
```

**Units in context:**
```r
# Include units in translatable string
.('Time (months)')
.('Tumor size (cm)')
.('Weight (kg)')

# Not separate
# 'Time' + '(months)'  # Bad - can't reorder
```

### 5.5 Consistency in Terminology

**Use consistent terms across module:**
```r
# Pick one and stick with it
.('Confidence Interval')  # Not sometimes "CI", sometimes "Confidence Interval"

# Medical statistics
.('Hazard Ratio')
.('Odds Ratio')
.('Risk Ratio')

# Always use same phrasing
.('Analysis completed')  # Not sometimes "Analysis finished", "Analysis done"
```

### 5.6 Format Specifications

**Avoid hardcoded formats:**
```r
# Bad - US date format embedded
.('Analysis date: MM/DD/YYYY')

# Good - Generic or localized
.('Analysis date')  # Let locale handle format
```

**A translation must keep every `sprintf()` conversion of its msgid.** Turkish writes the
percent sign before the number, and a translator turned `"(sensitivity ≈ 100%%)."` into
`"(duyarlılık ≈ %%%100)."`. After `%%` that leaves `%100)`, and `sprintf()` stops with
*unrecognised format specification* — in Turkish only (2026-09-16: `diagnosticmeta`, jsurvival
`singlearm`). The correct form is `%%100`. A template formatted twice keeps `%%%%` in both
msgid and msgstr. The `check_i18n_po_formats` check in `tools/release_gate.py` compares
nonempty translations with source strings that contain recognized conversions or `%%`.

**Reordering the values needs numbered markers.** Turkish often puts the count first:
`"After %s adjustment across the %d variables, ..."` became `"%d değişken genelinde %s
düzeltmesinden sonra ..."`. `sprintf()` still hands the arguments over in English order, so the
`%d` receives a word and the call stops with *invalid format '%d'; use format %s for character
objects*. Write `"%2$d değişken genelinde %1$s düzeltmesinden sonra ..."` so each
conversion selects its argument. Two numbers can also trade places without an error. Use
distinct values and check which label each value follows.

In ClinicoPathDescriptives `19ee212`, seven of eight flags produced errors on specific paths.
The eighth template swapped power and alpha in isolation. Its key contained a literal
`\u{3B1}`, so the running analysis requested α and got English. Check lookup first, then
formatting, then the output of the requested branch. `check_i18n_po_formats` blocks
incompatible conversions, and a `{name}` in the translation that the msgid does not have (meddecide
`decision`, `{analysed}` for `{analyzed}`: never filled, so the braces were printed). The sibling's typed-argument test skips empty translations,
numbered English source templates and sources its sample arguments cannot format.

**Keep each `.()` literal on one line, or know that the line breaks are part of the msgid.**
A literal hard-wrapped in the source carries its newlines and indentation into the msgid, and
the translator receives them as text. `check_i18n_padding` (FAIL) reads whole literals across
both double and single quotes, unescapes `\n`/`\t` edge whitespace, and scans helper `R/*.R`
files as well as `R/*.b.R`, so a wrapped or escaped-whitespace literal fails like a padded one.

**Avoid `.("...")` examples inside R `#` comments.** `jamovi-compiler`'s extractor scans raw
source with regex and does not strip `#` comments, so a commented example such as
`# .("to")` (`R/benford.b.R:485`) is extracted into `catalog.pot` as a live msgid.

**Keep `catalog.pot`, `*.po`, and `inst/i18n/*.json` synchronized in both directions.**
`check_i18n_catalog_scope` (WARN) checks unused `catalog.pot` msgids, shipped `R/*.R` `.()`
literals missing from `catalog.pot`, and translation drift between `jamovi/i18n/<lang>.po`
and existing compiled `inst/i18n/<lang>.json` for languages other than English. It compares
nonempty entries. Check file presence and count empty translations separately with
`msgfmt -c --statistics -o /dev/null jamovi/i18n/tr.po`. Rebuild stale JSON with
`Rscript --vanilla tools/i18n_rebuild_json.R <sibling>`.

**Never compare a translated string with English.** `cls <- .("not estimable")` followed by
`if (cls != "not estimable")` is always TRUE once translated — in Turkish that printed
"LR+ = Inf" and stopped the summary on NaN. Branch on an untranslated key or on the number;
call `.()` only where the text is displayed.

**Write symbols as `\uXXXX`, never `\u{XXXX}`, inside `.()`.** The extractor decodes only the
four-digit form. A braced escape reaches the catalog literally and never matches at run time
(`check_i18n_braced_escape`, **FAIL** since 2026-12-17 across single/double quotes and
multi-line literals).

**Pseudo-translator test (`«…»`) in `testthat`.** Set `.package` in `with_mocked_bindings()` to
the analysis module, whose imports environment holds its copy of `jmvcore::.`. Use
`function(s, n = 1) paste0("\u00ab", s, "\u00bb")` as the mock. Assert one marker pair around the
complete sentence and check that the interpolated values survive. Run the same branch with the
real catalog when one ships. `check_i18n_splices` catches direct fragment calls across lines.
When a translated fragment is assigned to a variable and interpolated into another `.()` template
later (e.g. `checkdata.b.R:2209,:2252` nesting a `.()` reason inside `.("Not assessed - {reason}")`,
producing `«Not assessed - «…»»`), or split across two arguments of an HTML helper
(`dataquality.b.R:2123`, `li(.("…"), .("- may represent…"))`), only exercising the final text
under a pseudo-translator exposes it (both fixed 2026-12-17). Read each nested marker: an option
label or a `{title}: {detail}` pair is a legitimate fill; a word or phrase that takes a case ending in
its sentence ("Computed on the selected varying *numeric* variables") belongs in the template, with
its tags inside.

---

## 6. Working with .po and .pot Files

### 6.1 .po File Structure

**Basic .po file format:**
```po
# Translator comments
#: R/myfunction.b.R:45
msgid "Analysis completed successfully"
msgstr "Analiz başarıyla tamamlandı"

#: R/myfunction.b.R:67
msgid "Please select a variable"
msgstr "Lütfen bir değişken seçin"
```

**Components:**
- `#:` - Source location (file:line)
- `msgid` - Original English string
- `msgstr` - Translated string

### 6.2 .pot File (Template)

**Portable Object Template:**
```pot
# SOME DESCRIPTIVE TITLE.
# Copyright (C) YEAR THE PACKAGE'S COPYRIGHT HOLDER
# This file is distributed under the same license as the PACKAGE package.
# FIRST AUTHOR <EMAIL@ADDRESS>, YEAR.
#
msgid ""
msgstr ""
"Project-Id-Version: PACKAGE VERSION\n"
"Report-Msgid-Bugs-To: \n"
"POT-Creation-Date: 2026-01-31 16:00+0000\n"
"PO-Revision-Date: YEAR-MO-DA HO:MI+ZONE\n"
"Last-Translator: FULL NAME <EMAIL@ADDRESS>\n"
"Language-Team: LANGUAGE <LL@li.org>\n"
"Language: c\n"
"MIME-Version: 1.0\n"
"Content-Type: text/plain; charset=UTF-8\n"
"Content-Transfer-Encoding: 8bit\n"

#: R/myfunction.b.R:45
msgid "Analysis completed successfully"
msgstr ""

#: R/myfunction.b.R:67
msgid "Please select a variable"
msgstr ""
```

**Key difference:** `msgstr ""` (empty - template)

### 6.3 Editing .po Files

**Manual editing:**
```po
# Before (untranslated)
msgid "Confidence Interval"
msgstr ""

# After (translated to Turkish)
msgid "Confidence Interval"
msgstr "Güven Aralığı"
```

**Using translation tools:**
- **Poedit** - Desktop app (Windows/Mac/Linux)
- **Weblate** - Web-based (recommended for teams)
- **Lokalize** - KDE translation tool
- **Virtaal** - Simple desktop editor

### 6.4 Plural Forms

**English:**
```po
msgid "{n} observation"
msgid_plural "{n} observations"
msgstr[0] "{n} observation"
msgstr[1] "{n} observations"
```

**Turkish (different plural rules):**
```po
msgid "{n} observation"
msgid_plural "{n} observations"
msgstr[0] "{n} gözlem"
msgstr[1] "{n} gözlem"  # Turkish: same form for plural
```

### 6.5 Quality Checking .po Files

**Check for:**
- Missing translations (empty `msgstr`)
- Placeholder consistency (`{var}` in both msgid and msgstr)
- Encoding (must be UTF-8)
- Fuzzy entries (marked with `#, fuzzy` - need review; `i18nUpdate()` itself never writes them)
- Translations lost to a reworded string: `python3 tools/i18n_carry_translations.py <module>` (§11.4)

**Command line check:**
```bash
# Check for errors
msgfmt -c -v jamovi/i18n/tr.po

# Find untranslated strings
msgattrib --untranslated jamovi/i18n/tr.po

# Find fuzzy strings
msgattrib --only-fuzzy jamovi/i18n/tr.po
```

---

## 7. Advanced Translation Patterns

### 7.1 Context-Specific Translations

**Same English, different meanings:**
```r
# Statistical "mean"
.('Mean')  # μ, average

# Unkind "mean"
.('Mean behavior')
```

**Solution: Use context markers (gettext feature):**
```r
# In future jamovi versions (if supported)
# pgettext('statistics', 'Mean')  # Ortalama
# pgettext('behavior', 'Mean')    # Kötü niyetli
```

**Current workaround:**
```r
# Be more specific
.('Mean Value')          # Ortalama Değer
.('Arithmetic Mean')     # Aritmetik Ortalama
```

### 7.2 Conditional Messages

**Pattern:**
```r
# Define all alternatives as complete strings
if (method == 'parametric') {
    msg <- .('Using parametric t-test')
} else if (method == 'nonparametric') {
    msg <- .('Using non-parametric Mann-Whitney U test')
} else {
    msg <- .('Using robust rank-based test')
}
```

**Not:**
```r
# Don't fragment
msg <- .('Using') + ' ' + methodName + ' ' + .('test')  # Bad!
```

### 7.3 Dynamic Tables with Translation

**Column titles from options:**
```r
# Get user-selected variables
vars <- self$options$vars

for (var in vars) {
    table$addColumn(
        name = var,                    # Variable name (not translated)
        title = var,                   # Display as-is (user's variable)
        type = 'number',
        superTitle = .('Statistics')   # Translated header
    )
}
```

### 7.4 Formatted Statistical Results

**Pattern:**
```r
# Template with placeholders
template <- .('Chi-square test: χ² = {chi2}, df = {df}, p = {p}')

# Format at runtime
result <- jmvcore::format(template, list(
    chi2 = round(chisq$statistic, 2),
    df = chisq$parameter,
    p = format.pval(chisq$p.value, digits = 3)
))

# Turkish translation would be:
# "Ki-kare testi: χ² = {chi2}, sd = {df}, p = {p}"
# (Note: translator can reorder if needed)
```

### 7.5 HTML and Rich Text

**HTML in translatable strings:**
```r
# Keep HTML structure minimal
html <- .('<p>Analysis completed successfully.</p>')

# Better: Separate structure from content
content <- .('Analysis completed successfully.')
html <- paste0('<p>', content, '</p>')

# For complex HTML, use templates
template <- '
<div class="summary">
  <h3>{title}</h3>
  <p>{message}</p>
</div>
'
html <- jmvcore::format(template, list(
    title = .('Analysis Summary'),
    message = .('Results are shown below.')
))
```

For narrative text such as this summary, jamovi 28.11+ offers a `type: Text` result instead (module-wide `minApp: 28.11.0`): see [7.6](#76-markdown-in-text-results-jamovi-283).

### 7.6 Markdown in `Text` Results (jamovi 28.3+)

A `type: Text` result renders a Markdown subset ([r.yaml guide](jamovi_r_yaml_guide.md#text-jamovi-283)),
so its formatting markers sit inside the msgid:

```r
self$results$summary$setContent(jmvcore::format(
    .("**Lexicon:** {file} with {n} terms."),
    file = private$.mdEscape(self$options$lexicon$filename),
    n = nrow(lex)))
```

1. **Layout stays outside `.()`**, as in [5.1b](#51b-library-review-findings-on--usage): join
   paragraphs with `"\n\n"` and build list lines in R.
2. **Translators keep the markers.** `**`, `*` and backslash escapes must survive
   translation, paired and unchanged; review the `tr.po` diff. How a backslash escape appears in
   a `.po` file is unverified, so spot-check after `i18nUpdate()`.
3. **Escape only the user-supplied values.** Variable names, level labels and filenames go through
   [`.mdEscape()`](jamovi_b_R_guide.md#text-content-population-jamovi-283) as placeholder values.
   Never pass a translatable string to `.mdEscape()`: it would escape your own markers.
4. **No link after a space inside `.()`.** ` [text](url)` is the ` [..]` pattern of
   [11.7](#117-text-after---silently-disappears); pass the whole link as a placeholder value.
5. **No entities.** Text decodes none of `&mdash;`/`&#8212;`; write `\uXXXX` (never `\u{XXXX}`).

---

## 8. Clinical Terminology Guidelines

### 8.1 Turkish Medical Statistics Glossary

**Essential translations for ClinicoPath module:**

| English | Turkish | Abbreviation |
|---------|---------|--------------|
| Confidence Interval | Güven Aralığı | GA |
| P-value | p-değeri | p |
| Hazard Ratio | Tehlike Oranı | TO |
| Odds Ratio | Odds Oranı | OO |
| Risk Ratio | Risk Oranı | RO |
| Relative Risk | Göreceli Risk | GR |
| Area Under Curve | Eğri Altı Alan | EAA |
| Sensitivity | Duyarlılık | - |
| Specificity | Özgüllük | - |
| Positive Predictive Value | Pozitif Öngörü Değeri | PÖD |
| Negative Predictive Value | Negatif Öngörü Değeri | NÖD |
| Likelihood Ratio | Olabilirlik Oranı | OO |
| Effect Size | Etki Büyüklüğü | - |
| Standard Deviation | Standart Sapma | SS |
| Standard Error | Standart Hata | SH |
| Mean | Ortalama | - |
| Median | Ortanca | - |
| Interquartile Range | Çeyrekler Arası Aralık | ÇAA |
| False Discovery Rate | Yanlış Keşif Oranı | YKO |
| Type I Error | Tip I Hata | α |
| Type II Error | Tip II Hata | β |
| Power | Güç | - |
| Sample Size | Örneklem Büyüklüğü | n |
| Degrees of Freedom | Serbestlik Derecesi | sd |

### 8.2 Survival Analysis Terms

| English | Turkish |
|---------|---------|
| Overall Survival | Genel Sağkalım |
| Disease-Free Survival | Hastalıksız Sağkalım |
| Progression-Free Survival | İlerleme Mevcut Sağkalım |
| Censored | Sansürlü |
| Event | Olay |
| Time to Event | Olaya Kadar Geçen Süre |
| Kaplan-Meier Curve | Kaplan-Meier Eğrisi |
| Log-Rank Test | Log-Rank Testi |
| Cox Proportional Hazards | Cox Orantılı Tehlikeler |
| Competing Risks | Yarışan Riskler |
| Cumulative Incidence | Kümülatif İnsidans |

### 8.3 Pathology-Specific Terms

| English | Turkish |
|---------|---------|
| Tumor Grade | Tümör Derecesi |
| Tumor Stage | Tümör Evresi |
| Lymphovascular Invasion | Lenfovasküler İnvazyon |
| Perineural Invasion | Perinöral İnvazyon |
| Resection Margin | Rezeksiyon Sınırı |
| Lymph Node | Lenf Nodu |
| Metastasis | Metastaz |
| Mitotic Count | Mitoz Sayısı |
| Ki-67 Index | Ki-67 İndeksi |
| Immunohistochemistry | İmmünohistokimya |

### 8.4 Statistical Test Names

| English | Turkish |
|---------|---------|
| t-test | t-testi |
| Chi-square test | Ki-kare testi |
| Fisher's exact test | Fisher kesin testi |
| Mann-Whitney U test | Mann-Whitney U testi |
| Wilcoxon test | Wilcoxon testi |
| Kruskal-Wallis test | Kruskal-Wallis testi |
| ANOVA | Varyans Analizi (ANOVA) |
| Linear Regression | Doğrusal Regresyon |
| Logistic Regression | Lojistik Regresyon |
| Cox Regression | Cox Regresyonu |

### 8.5 Tone and Style Guidelines

**For clinical users (pathologists, oncologists):**

1. **Formal but accessible**
   - Use professional medical terminology
   - Avoid overly casual language
   - Be precise and unambiguous

2. **Consistency**
   - Use same term throughout module
   - Match terminology in Turkish medical literature
   - Align with Turkish pathology/oncology textbooks

3. **Abbreviations**
   - Introduce abbreviation after first full term
   - Example: "Güven Aralığı (GA)" then "GA"
   - Use internationally recognized symbols (p, χ², t, F)

4. **Numbers and formatting**
   - Use international number format (decimal point = ".")
   - Don't translate mathematical notation
   - Keep Greek letters (α, β, μ, σ, χ²)

**Examples:**

✅ Good:
```r
.('Güven Aralığı (GA) %95')
.('p-değeri < 0.05 olduğunda istatistiksel olarak anlamlıdır')
.('Tehlike Oranı (TO) = 1.5, GA 95%: 1.2-1.9')
```

❌ Too casual:
```r
.('GA %95')  # Too abbreviated for first use
.('p anlamlı')  # Too vague
.('TO yüksek')  # Imprecise
```

---

## 9. Integration with Weblate

**Official guidance (jamovi tutorial):** the jamovi library can take care of much of the catalog-hosting process; contact the jamovi team to have your module included in the community translation effort. The self-hosted Weblate route below is the older manual path.

### 9.1 What is Weblate?

**Weblate** is a web-based translation platform that integrates with GitHub:
- Translators work in web interface (no technical skills needed)
- Automatic .po file updates via pull requests
- Translation memory and suggestions
- Quality checks and validation
- Collaboration features

### 9.2 Setting Up Weblate for Your Module

**Step 1: Create i18n repository**
```bash
# Create separate repo for translations
# Example: ClinicoPath-i18n

mkdir ClinicoPath-i18n
cd ClinicoPath-i18n

# Add catalog.pot
cp ../ClinicoPath/jamovi/i18n/catalog.pot .

# Add README
cat > README.md << 'EOF'
# ClinicoPath Translation Files

This repository contains translation files for the ClinicoPath jamovi module.

## For Translators

Visit the Weblate project to contribute translations:
[Project URL will be added]

## Languages

- Turkish (tr)
- German (de)
- [Add your language]

## Resources

- [ClinicoPath module](https://github.com/sbalci/ClinicoPathJamoviModule)
- [Translation guide](link to guide)
EOF

# Initialize git
git init
git add .
git commit -m "Initial commit: catalog.pot"

# Create GitHub repo and push
gh repo create ClinicoPath-i18n --public
git remote add origin https://github.com/sbalci/ClinicoPath-i18n.git
git push -u origin main
```

**Step 2: Configure GitHub webhooks**
```
Repository Settings → Webhooks → Add webhook
Payload URL: https://hosted.weblate.org/hooks/github/
Content type: application/json
Secret: (leave empty)
Events: Just the push event
Active: ✓
```

**Step 3: Add Weblate collaborator**
```
Repository Settings → Collaborators
Add: weblate
```

**Step 4: Contact jamovi team**

Email jamovi developers to request Weblate project setup:
- Module name: ClinicoPath
- Repository: https://github.com/sbalci/ClinicoPath-i18n
- Maintainer: [your name/email]

### 9.3 Weblate Workflow

```
Developer                Weblate              Translators
─────────                ───────              ───────────
Code changes
    ↓
jmvtools::i18nUpdate()
    ↓
Update catalog.pot
    ↓
Push to GitHub ────────→ Auto-sync
                            ↓
                        Update source
                            ↓
                        Make available ──→ Translate
                            ↓                   ↓
                        Receive ←──────────── Submit
                            ↓
Pull request ←───────── Auto-create
    ↓
Review & merge
    ↓
Copy .po files
back to module
    ↓
Test & release
```

### 9.4 Manual .po File Synchronization

**If not using Weblate:**

```bash
# 1. Generate updated catalogs in main module
cd ClinicoPath
Rscript -e "jmvtools::i18nUpdate()"   # no argument = every catalog in jamovi/i18n/

# 2. Copy to i18n repo
cp jamovi/i18n/*.po ../ClinicoPath-i18n/
cp jamovi/i18n/catalog.pot ../ClinicoPath-i18n/

# 3. Commit and push
cd ../ClinicoPath-i18n
git add .
git commit -m "Update translation catalogs"
git push

# 4. Translators work on .po files

# 5. Pull updated translations
cd ../ClinicoPath-i18n
git pull

# 6. Copy back to module
cp *.po ../ClinicoPath/jamovi/i18n/

# 7. Build and test
cd ../ClinicoPath
jmvtools::prepare()
```

---

## 10. Complete Examples

### 10.1 Simple Function with i18n

**Original (English-only):**
```r
# R/mytest.b.R
mytestClass <- R6::R6Class(
    "mytestClass",
    inherit = mytestBase,
    private = list(
        .run = function() {
            # Validation
            if (is.null(self$options$dep)) {
                stop("Please select a dependent variable")
            }

            # Analysis
            result <- t.test(data[[dep]])

            # Populate results
            table <- self$results$ttest
            table$setRow(rowNo = 1, values = list(
                stat = result$statistic,
                df = result$parameter,
                p = result$p.value
            ))

            # Add note
            note <- "95% confidence interval shown"
            table$setNote('ci', note)
        }
    )
)
```

**With i18n:**
```r
# R/mytest.b.R
mytestClass <- R6::R6Class(
    "mytestClass",
    inherit = mytestBase,
    private = list(
        .run = function() {
            # Validation
            if (is.null(self$options$dep)) {
                stop(.("Please select a dependent variable"))
            }

            # Analysis
            result <- t.test(data[[dep]])

            # Populate results
            table <- self$results$ttest
            table$setRow(rowNo = 1, values = list(
                stat = result$statistic,
                df = result$parameter,
                p = result$p.value
            ))

            # Add note
            note <- .("95% confidence interval shown")
            table$setNote('ci', note)
        }
    )
)

# NAMESPACE
importFrom(jmvcore, .)

# Generate catalogs
# jmvtools::i18nCreate("tr")
# jmvtools::i18nUpdate("tr")

# jamovi/i18n/tr.po (excerpt)
# msgid "Please select a dependent variable"
# msgstr "Lütfen bir bağımlı değişken seçin"
#
# msgid "95% confidence interval shown"
# msgstr "%95 güven aralığı gösterilmiştir"
```

### 10.2 Complex Function with Placeholders

**Backend implementation:**
```r
# R/survival.b.R
survivalClass <- R6::R6Class(
    "survivalClass",
    inherit = survivalBase,
    private = list(
        .run = function() {
            # Get data
            data <- self$data
            time <- self$options$time
            event <- self$options$event

            # Validation with informative messages
            if (is.null(time) || is.null(event)) {
                stop(.("Both time and event variables are required"))
            }

            n_events <- sum(data[[event]])
            n_censored <- nrow(data) - n_events

            if (n_events < 10) {
                template <- .("Warning: Only {n} events observed. At least 10 recommended.")
                msg <- jmvcore::format(template, list(n = n_events))
                warning(msg)
            }

            # Fit model
            fit <- survival::survfit(
                Surv(data[[time]], data[[event]]) ~ 1
            )

            # Summary message
            template <- .("Analysis of {total} observations: {events} events, {censored} censored")
            summary <- jmvcore::format(template, list(
                total = nrow(data),
                events = n_events,
                censored = n_censored
            ))

            # Populate summary table
            summaryTable <- self$results$summary
            summaryTable$setRow(rowNo = 1, values = list(
                n = nrow(data),
                events = n_events,
                censored = n_censored,
                median = summary(fit)$table['median']
            ))

            # Add note
            note_template <- .("Median survival time with {ci}% confidence interval")
            note <- jmvcore::format(note_template, list(
                ci = self$options$ciWidth
            ))
            summaryTable$setNote('median', note)
        }
    )
)
```

**Turkish translation (jamovi/i18n/tr.po):**
```po
msgid "Both time and event variables are required"
msgstr "Hem zaman hem de olay değişkenleri gereklidir"

msgid "Warning: Only {n} events observed. At least 10 recommended."
msgstr "Uyarı: Sadece {n} olay gözlendi. En az 10 önerilir."

msgid "Analysis of {total} observations: {events} events, {censored} censored"
msgstr "{total} gözlemin analizi: {events} olay, {censored} sansürlü"

msgid "Median survival time with {ci}% confidence interval"
msgstr "Medyan sağkalım süresi %{ci} güven aralığı ile"
```

### 10.3 Full Module i18n Workflow

**1. Prepare code:**
```r
# NAMESPACE
importFrom(jmvcore, .)

# R/crosstable.b.R - wrap all user-visible strings
private$.run = function() {
    # Validation
    if (is.null(self$options$rows) || is.null(self$options$cols)) {
        stop(.("Please select both row and column variables"))
    }

    # Check sample size
    if (nrow(self$data) < 20) {
        warning(.("Small sample size: chi-square test may be unreliable"))
    }

    # Perform test
    result <- chisq.test(table(data[[rows]], data[[cols]]))

    # Check expected frequencies
    if (any(result$expected < 5)) {
        msg <- .("Warning: Some expected frequencies < 5. Consider Fisher's exact test.")
        # Store warning
    }

    # Populate table with translated note
    note <- .("Pearson's chi-square test with continuity correction")
    self$results$chitest$setNote('method', note)
}
```

**2. Generate catalogs (first time):**
```r
# In R console
jmvtools::i18nCreate("catalog")   # catalog.pot template
jmvtools::i18nCreate("en")
jmvtools::i18nCreate("tr")
jmvtools::i18nCreate("de")
```

**3. Translate .po files:**
```po
# jamovi/i18n/tr.po
msgid "Please select both row and column variables"
msgstr "Lütfen hem satır hem de sütun değişkenlerini seçin"

msgid "Small sample size: chi-square test may be unreliable"
msgstr "Küçük örneklem büyüklüğü: ki-kare testi güvenilir olmayabilir"

msgid "Warning: Some expected frequencies < 5. Consider Fisher's exact test."
msgstr "Uyarı: Bazı beklenen frekanslar < 5. Fisher kesin testini değerlendirin."

msgid "Pearson's chi-square test with continuity correction"
msgstr "Süreklilik düzeltmeli Pearson ki-kare testi"
```

**4. Refresh every catalog after later code changes:**
```r
jmvtools::i18nUpdate()   # catalog.pot + en.po + tr.po + de.po
```

**5. Test:**
```r
# Build module
jmvtools::prepare()
jmvtools::install()

# Change jamovi language to Turkish
# Open module and verify translations
```

---

## 11. Troubleshooting Common Issues

### 11.1 Strings Not Being Extracted

**Symptom:** `.()` wrapped strings don't appear in .po file

**Causes & Solutions:**

**1. NAMESPACE not updated**
```r
# Check NAMESPACE contains:
importFrom(jmvcore, .)

# If missing, add it and run:
jmvtools::prepare()
```

**2. Forgot to update catalog**
```r
# After adding new strings (no argument = all catalogs):
jmvtools::i18nUpdate()
```

**3. String syntax error**
```r
# Bad - missing quotes
.("Message')  # Syntax error!

# Good
.("Message")
```

### 11.2 Translations Not Showing at Runtime

**Symptom:** jamovi still shows English despite translated .po file

**Causes & Solutions:**

**1. Module not rebuilt**
```r
# After editing .po files:
jmvtools::prepare()
jmvtools::install()
# Restart jamovi
```

**2. Language setting**
```
# Check jamovi language setting:
# Settings → General → Language
```

**3. .po file errors**
```bash
# Validate .po file
msgfmt -c jamovi/i18n/tr.po

# Check for:
# - Empty msgstr
# - Encoding issues (must be UTF-8)
# - Fuzzy entries (#, fuzzy)
```

**4. Placeholder mismatch**
```po
# Bad - placeholder missing
msgid "Found {n} errors"
msgstr "Hata bulundu"  # Missing {n}!

# Good
msgid "Found {n} errors"
msgstr "{n} hata bulundu"
```

### 11.3 `self` Scope Issues

**Symptom:** Error: "object 'self' not found" in `.()` call

**Cause:** Utility function doesn't have access to `self`

**Solution:**
```r
# Pass self as parameter
myUtility <- function(data, self) {
    msg <- .("Processing data...")
    # ...
}

# Call with self
private$.run = function() {
    myUtility(self$data, self)
}
```

### 11.4 A Reworded String Loses Its Translation

**Symptom:** after a label or sentence is reworded, Turkish users see it in English.

**Cause:** `jmvtools::i18nUpdate()` has no fuzzy matching. A changed `msgid` arrives with
`msgstr ""`, and the old entry is dropped (or kept as an obsolete `#~` block). Nothing in `en.po`, the
build or the tests shows it, because English falls back to the msgid. Changing "Youden Index" to
"Youden's index", or "cut-point" to "cutoff", is enough.

**Solution.** After `i18nUpdate()`, compare the catalog with the revision immediately
before the wording changed. Use `HEAD` only if it still has the old strings.

```bash
python3 tools/i18n_carry_translations.py <module> [--base REV]           # list
python3 tools/i18n_carry_translations.py <module> [--base REV] --write   # restore
Rscript --vanilla tools/i18n_rebuild_json.R <module>
msgfmt -c -o /dev/null <module>/jamovi/i18n/tr.po
```

- **CARRY**: the new wording differs only in case, spelling (British/American, cut-off/cutoff) or
  quote marks from a translated entry. `--write` copies the old Turkish, editing only that `msgstr`.
- **REVIEW** lists new empty entries without a translated match at the base. This can include
  entirely new text. Confirm the intended meaning before writing the translation.
- **OBSOLETE**: a live `msgid` also survives as a `#~` entry (a label renamed back to an earlier
  wording). `msgfmt -c` rejects that as a duplicate definition; delete the `#~` block. A later
  `i18nUpdate()` does not bring it back.

Run it on the **umbrella** catalog as well as the module's. For meddecide, ClinicoPathDescriptives
and OncoPath, `_updateModules.R` copies the umbrella's `jamovi/i18n/tr.po` over the module's
(`i18n_files` in `_updateModules_config.yaml`). A translation written only in the module is
overwritten at the next regeneration. `python3 tools/release_gate.py --root ../<Module>` names each
one (`check_i18n_umbrella_sync`, WARN); add it to the umbrella `tr.po` before regenerating.

REVIEW skips keys already present at `--base`, even if they are empty. On 2026-12-19
ClinicoPathDescriptives `78ac10f` had four REVIEW entries from `1a27eb2` and 754 from
`63bfdcb`. The earlier base reveals two adjusted summaries and two missing-rate sentences
that the later comparison cannot see. It also flags four `venn` warning bullets. Both comparisons report zero CARRY.

Match on the catalog's text, not on the R source. An R literal holds `—` where the `.po` holds
"—", so a script that reads old strings out of `.b.R` misses those entries. That is how four
translations went missing in a 250-label pass, until the tool found them (meddecide, 2026-10-26).

#### Checking translated output in the sibling

Run this example with `Rscript --vanilla` from `ClinicoPathDescriptives`. It uses the
checkout's compiled Turkish catalog through the jmvcore 2.7.38 translator. The first two
checks exercise the Bonferroni summary with one difference and with none. Then a translated
control establishes the language before six selections vary the missingness rate and number
of excluded columns. `TRUE` indicates visible English fallback in the named output.

```r
suppressMessages(devtools::load_all(".", quiet = TRUE))
ns <- asNamespace("ClinicoPathDescriptives")
stopifnot(normalizePath(getNamespaceInfo(ns, "path")) == normalizePath("."))
tr <- getFromNamespace("Translator", "jmvcore")$new(jsonlite::read_json("inst/i18n/tr.json"))
render <- function(cls, opts, data, panel) {
  opts$.__enclos_env__$private$.translator <- tr
  a <- cls$new(options = opts, data = data)
  a$init()
  a$run()
  item <- a$results[[panel]]
  stopifnot(isTRUE(item$visible), nzchar(item$content))
  item$content
}

d <- data.frame(g = factor(rep(c("A", "B"), each = 20)), y = rep(1:20, 2))
for (x in list(1:40, rep(20:1, 2))) {
  opts <- ns$crosstableOptions$new(vars = c("x", "y"), group = "g", sty = "gtsummary",
                                  showSummary = TRUE, p_adjust = "bonferroni")
  txt <- render(ns$crosstableClass, opts, data.frame(d, x = x), "summary")
  stopifnot(grepl("Bonferroni", txt, fixed = TRUE))
  print(grepl("After Bonferroni adjustment", txt, fixed = TRUE))
}

d <- data.frame(g = factor(rep(c("a", "b"), 10)),
                h = factor(c(rep(c("x", "y"), 8), rep(NA, 4))),
                e = factor(rep(NA_character_, 20)), f = factor(rep(NA_character_, 20)))
report <- function(vars) {
  render(ns$reportcatClass, ns$reportcatOptions$new(vars = vars), d, "clinicalSummary")
}
stopifnot(grepl("Seçilen değişkenlerin hiçbirinde", report("g"), fixed = TRUE))
for (keep in list("g", "h", c("g", "h"))) {
  for (drop in list("e", c("e", "f"))) {
    txt <- report(c(keep, drop))
    stopifnot(grepl("Veri Tamlığı", txt, fixed = TRUE))
    print(c(exclusion = grepl("100.0% missing", txt, fixed = TRUE),
            rate = grepl("Missing values: |Missing values range from ", txt)))
  }
}
```

At `78ac10f` both adjusted summaries and all six exclusion messages fell back to English.
Four selections also displayed the English missing-rate sentence. These are **eight distinct
empty translations** across two analyses.

Check graphics separately. In `venn`, select five binary factors covering all 32 combinations,
set each true level to `Pos` and explicitly enable `show_ggvenn`. The automatic choice for five
sets would bypass the warning. With the same translator, call
`a$.createImage(".plotGgvenn", a$results$plotGgvenn)` on a graphics device and inspect
`ggplot2::ggplot_build(ggplot2::last_plot())$data[[1]]$label`. At `78ac10f` the heading and
count were Turkish, but all four advice bullets were English.

After translation, require false for each fallback check and verify the translated counts,
rates, adjustment method and four bullets. Compare the
[round 4 evidence](jamovi_library_review_guide.md#descriptives-verification-on-2026-12-19).

### 11.5 Special Characters Not Displaying

**Symptom:** Turkish characters (ğ, ü, ş, ı, ö, ç) show as �

**Cause:** Encoding issue

**Solution:**
```po
# Ensure .po file header has:
"Content-Type: text/plain; charset=UTF-8\n"

# Save file as UTF-8 in editor
```

### 11.6 Plurals Not Working

**Symptom:** Plural forms always show singular

**Current limitation:** jamovi may not fully support gettext plurals

**Workaround:**
```r
# Instead of automatic plurals, use conditionals
if (n == 1) {
    msg <- .("1 observation")
} else {
    template <- .("{n} observations")
    msg <- jmvcore::format(template, list(n = n))
}
```

### 11.7 Text After ` [` Silently Disappears

**Symptom:** a `.()` string such as `.("Rate: {rate} [95% CI: {lo}-{hi}]")` renders without the bracketed part, even in English, and `i18nUpdate` writes it as `msgctxt "95% CI: ..."` + a shortened `msgid`.

**Cause:** the compiler and jmvcore treat a trailing ` [context]` as the translator context (msgctxt) and strip it from the displayed text.

**Solution:** never end a `.()` string with `]`; put confidence intervals in parentheses. Gate: `grep -nE '\.\("[^"]*\]"\)' R/*.b.R` must return nothing.

**Not only at the end.** jmvcore's run-time regex `"(.*) \\[(.*)\\]"` is not anchored: when a string has no catalog entry, any ` [` followed later by `]` cuts the text at the space. `"(specificity [[APPROX]] 100% or model unstable)."` displayed as `"(specificity"` in every language without a catalog (2026-09-16 OncoPath). The compiler's extraction regex *is* end-anchored, so the catalog looks fine and only the screen is wrong. Write `≈` as `\u2248` and a CI as `95% CI %s to %s`. `python3 tools/release_gate.py` `check_i18n_bracket` FAILs on any shipped `.()` string containing ` [..]`; to test every literal at once, `identical(jmvcore::Options$new()$translate(s), s)` (that Options object has no catalog).

The same cut hits a Markdown link `[text](url)` inside a `.()` string destined for a `type: Text` result when a space precedes `[`: keep links in a placeholder ([7.6](#76-markdown-in-text-results-jamovi-283) rule 4).

### 11.7b A Module Ships Another Module's Catalog

**Symptom:** `jamovi/i18n/*.po` and `inst/i18n/*.json` are megabytes, full of msgids for analyses the module does not have (2026-09-16 OncoPath: 31,690 msgids, 7.3 MB json, 1,499 used).

**Cause:** `_updateModules.R` copies the umbrella catalog into each module listed under `i18n_files`.

**Solution:** `jmvtools::i18nUpdate()` in the module re-extracts its own strings, keeps the translation of every string still used and deletes the rest; `build_module()` now runs it before `prepare()`. `inst/i18n/*.json` is written only by `jmvtools::install()` (or `--build`), never by `prepare()`. `check_i18n_catalog_scope` reports catalog msgids no module source uses.

### 11.8 Fill Scripts Skip Long Entries

**Symptom:** a script that fills `msgstr` by matching `msgid "..."` on one line leaves every long notice untranslated.

**Cause:** msgids longer than ~76 characters are written as `msgid ""` followed by quoted continuation lines.

**Solution:** parse the catalog as blank-line-separated blocks, join the quoted pieces before matching, and write long `msgstr` values the same way. Validate with `msgfmt -c -o /dev/null jamovi/i18n/tr.po`.

---

## 12. References and Resources

### Official Documentation

**jamovi Developer Hub:**
- i18n API: https://dev.jamovi.org/api_i18n.html
- jmvtools documentation: https://dev.jamovi.org/api_jmvtools.html

**gettext Resources:**
- GNU gettext manual: https://www.gnu.org/software/gettext/manual/
- .po file format: https://www.gnu.org/software/gettext/manual/html_node/PO-Files.html

### Translation Tools

**Poedit** (Desktop)
- Website: https://poedit.net/
- Free version available
- Windows, Mac, Linux

**Weblate** (Web-based)
- Website: https://weblate.org/
- Hosted service: https://hosted.weblate.org/
- GitHub integration

**Lokalize** (KDE)
- Website: https://apps.kde.org/lokalize/
- Linux

**Command Line Tools:**
```bash
# Install gettext utilities
# Ubuntu/Debian:
sudo apt-get install gettext

# macOS (Homebrew):
brew install gettext

# Commands:
msgfmt    # Compile .po to .mo
msgmerge  # Merge translations
msgattrib # Filter messages
xgettext  # Extract strings (jmvtools does this)
```

### ClinicoPath Module Examples

**See these functions for i18n patterns:**
- `R/crosstable.b.R` - Basic i18n
- `R/survival.b.R` - Complex messages with placeholders
- `R/decisioncurve.b.R` - Clinical terminology

**Translation files:**
- `jamovi/i18n/tr.po` - Turkish translations
- `jamovi/i18n/catalog.pot` - Translation template

### Turkish Medical Terminology

**Resources:**
- Türk Patoloji Derneği terminoloji kılavuzu
- Turkish medical dictionaries
- SNOMED CT Turkish edition

**Key principles:**
- Match terminology in Turkish pathology textbooks
- Align with Turkish medical education standards
- Consult with Turkish-speaking pathologists

### Community Support

**jamovi Forum:**
- https://forum.jamovi.org/
- "Developers" category for technical questions

**GitHub Issues:**
- jamovi core: https://github.com/jamovi/jamovi/issues
- jmvtools: https://github.com/jamovi/jmvtools/issues

**ClinicoPath Module:**
- GitHub: https://github.com/sbalci/ClinicoPathJamoviModule
- Issues: https://github.com/sbalci/ClinicoPathJamoviModule/issues

---

## Appendix A: Quick Reference Card

### Essential Commands

```r
# Setup
importFrom(jmvcore, .)  # In NAMESPACE

# Create catalogs (first time)
jmvtools::i18nCreate("catalog")   # catalog.pot
jmvtools::i18nCreate("en")
jmvtools::i18nCreate("tr")

# Update every catalog after code changes
jmvtools::i18nUpdate()

# Rebuild module
jmvtools::prepare()
jmvtools::install()
```

### Essential Patterns

```r
# Simple string
.("Your message")

# With placeholder
template <- .("Found {n} errors")
msg <- jmvcore::format(template, list(n = count))

# Conditional
if (condition) {
    msg <- .("Option A message")
} else {
    msg <- .("Option B message")
}

# With self in utility
myFunc <- function(data, self) {
    .("Translatable message")
}
```

### File Checklist

- [ ] `importFrom(jmvcore, .)` in NAMESPACE
- [ ] All user-visible strings wrapped with `.()`
- [ ] No leading/trailing spaces in strings
- [ ] Complete phrases, not fragments
- [ ] Placeholders use `{name}` format
- [ ] `Text` results: layout, list markers and links outside `.()`; user values markdown-escaped ([7.6](#76-markdown-in-text-results-jamovi-283))
- [ ] Catalogs generated (en.po, tr.po)
- [ ] Translations complete (no empty msgstr)
- [ ] Module rebuilt with `jmvtools::prepare()`
- [ ] Tested in jamovi with language switched

---

## Appendix B: Medical Statistics Glossary (Extended)

### Diagnostic Accuracy

| English | Turkish | Notes |
|---------|---------|-------|
| True Positive | Gerçek Pozitif | TP |
| True Negative | Gerçek Negatif | TN |
| False Positive | Yanlış Pozitif | FP |
| False Negative | Yanlış Negatif | FN |
| Accuracy | Doğruluk | (TP+TN)/(TP+TN+FP+FN) |
| Precision | Kesinlik | TP/(TP+FP) |
| Recall | Duyarlılık | Same as Sensitivity |
| F1 Score | F1 Skoru | Harmonic mean |
| ROC Curve | ROC Eğrisi | Receiver Operating Characteristic |
| Youden Index | Youden İndeksi | Sensitivity + Specificity - 1 |
| Diagnostic Odds Ratio | Tanısal Odds Oranı | DOR |
| Number Needed to Diagnose | Tanı İçin Gerekli Sayı | NND |

### Regression Models

| English | Turkish |
|---------|---------|
| Coefficient | Katsayı |
| Intercept | Kesme Noktası |
| Slope | Eğim |
| Residual | Artık |
| R-squared | R-kare |
| Adjusted R-squared | Düzeltilmiş R-kare |
| Multicollinearity | Çoklu Bağlantı |
| Heteroscedasticity | Değişen Varyans |
| Autocorrelation | Otokorelasyon |

### Effect Sizes

| English | Turkish |
|---------|---------|
| Cohen's d | Cohen d |
| Hedges' g | Hedges g |
| Glass's delta | Glass delta |
| Eta-squared | Eta-kare |
| Omega-squared | Omega-kare |
| Partial eta-squared | Kısmi eta-kare |
| Correlation coefficient | Korelasyon katsayısı |
| Cramér's V | Cramér V |
| Phi coefficient | Phi katsayısı |

---

**Guide Version:** 1.0
**Last Updated:** 2026-01-31
**For jamovi version:** 2.0+
**Author:** ClinicoPath Development Team

---

This guide is part of the ClinicoPath jamovi module documentation suite. For other guides, see `vignettes/README_GUIDES.md`.
