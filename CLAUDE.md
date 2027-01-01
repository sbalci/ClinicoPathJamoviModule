# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Package Overview

ClinicoPath is a comprehensive jamovi module for clinicopathological research analysis. It provides statistical analysis tools specifically designed for pathology and clinical research, including survival analysis, decision analysis, descriptive statistics, and specialized plots. The project serves as an umbrella package that coordinates multiple sub-modules distributed across separate repositories.

## Core Architecture

### Jamovi Module Structure

This is a jamovi R module with a specific 4-file architecture pattern that must be followed for all analyses:

- **`.b.R` files**: Backend implementation classes (e.g., `crosstable.b.R`, `survival.b.R`, `decisiongraph.b.R`)
- **`.a.yaml` files**: Analysis definitions with options/parameters (e.g., `crosstable.a.yaml`)
- **`.u.yaml` files**: User interface definitions (e.g., `crosstable.u.yaml`)
- **`.r.yaml` files**: Results/output definitions (e.g., `crosstable.r.yaml`)
- **`.h.R` files**: Auto-generated header files (compiled from .yaml files)

### Key Backend Pattern

All analysis classes inherit from auto-generated base classes and use R6 class system:

```r
crosstableClass <- R6::R6Class(
    "crosstableClass", 
    inherit = crosstableBase,  # Auto-generated from .yaml files
    private = list(
        .init = function() { ... },
        .run = function() { ... }
    )
)
```

### Main Functional Areas

1. **ClinicoPath Descriptives**: Summary statistics, Table One, cross tables, data checking
2. **ClinicoPath Survival**: Survival analysis, Cox regression, Kaplan-Meier, competing risks
3. **meddecide**: Medical decision analysis, ROC curves, sensitivity/specificity, diagnostic tests, decision trees with Markov chain modeling
4. **JJStatsPlot**: Statistical plots using ggstatsplot wrappers
5. **Patient Follow-Up Plots**: Swimmer plots, waterfall plots, treatment response visualization

### Advanced Decision Analysis Architecture

The `decisiongraph` module supports both traditional decision trees and advanced Markov chain models:

**Decision Trees**: One-time decisions with immediate outcomes

- Acute medical conditions (surgery vs. conservative treatment)
- Emergency decisions with clear cost/utility trade-offs
- Point-in-time cost-effectiveness analysis

**Markov Chain Models**: Long-term disease progression modeling

- Chronic disease management with multiple health states
- Transition probability matrices for state changes over time
- Cohort trace analysis with discounted cost-effectiveness calculations
- Multi-cycle analysis for lifetime economic evaluations

The module automatically handles different analysis types based on `treeType` option (`simple`, `costeffectiveness`, `markov`).

## Namespace and Package Configuration

### Package Namespace Analysis

Current Situation: ✅ The configuration is actually CORRECT

Your package namespace is properly configured as ClinicoPath. Here's the evidence:

✅ Correct Configuration:

1. DESCRIPTION file (line 2): Package: ClinicoPath
2. jamovi 0000.yaml (line 3): name: ClinicoPath
3. jamovi 0000.yaml (line 18): ns: ClinicoPath (namespace)
4. NAMESPACE file: Contains proper exports with ClinicoPath functions
5. All function exports: Use ClinicoPath namespace consistently

📁 Repository vs Package Name:

- Repository/Folder: ClinicoPathJamoviModule
- Package Name: ClinicoPath ✅

This is completely normal and acceptable. Many R packages have descriptive repository names that differ from the package name.

🔍 Why "ClinicoPathJamoviModule" Sometimes Appears:

Installation scenarios where this occurs:

1. Local Development Installation:
   devtools::install()  # Uses folder name if in root directory
2. GitHub Installation with Full Repo Name:
   devtools::install_github("user/ClinicoPathJamoviModule")
3. Manual Installation from Source: Using folder name

✅ Correct Installation Methods:

To ensure "ClinicoPath" namespace is used:

1. From CRAN (future):
   install.packages("ClinicoPath")
2. From GitHub with Package Name:
   devtools::install_github("user/ClinicoPathJamoviModule",
   subdir = ".",
   build_vignettes = FALSE)
3. Development Installation:

# From package root directory

devtools::install(pkg = ".", quick = TRUE)

🚀 Recommendations:

Your current setup is correct! However, to avoid confusion:

1. Documentation: Always refer to the package as "ClinicoPath" in:

- README files
- Documentation
- Installation instructions
- User guides

2. Installation Instructions: Provide clear installation commands:

# Correct installation

devtools::install_github("sbalci/ClinicoPathJamoviModule")
library(ClinicoPath)  # Always loads as ClinicoPath
3. Repository Description: Update GitHub repository description to clarify:
"ClinicoPath R Package - Analysis for Clinicopathological Research"

📋 Summary:

- ✅ Package namespace is correctly configured as "ClinicoPath"
- ✅ All jamovi analyses use ns: ClinicoPath
- 📁 Repository name ClinicoPathJamoviModule is just the container name
- 🎯 Users should always library(ClinicoPath) regardless of installation method

The confusion comes from folder/repository naming vs package naming, which is a common and acceptable practice in R package development.

## Reference Materials and Learning Resources

### jmvbaseR Example Module

**Location:** `/Users/serdarbalci/Documents/GitHub/jmvbaseR`

This is an official jamovi example module designed for teaching R syntax. It demonstrates:
- Clean 4-file architecture patterns
- Formula building (`.formula()` and `.ff()` methods)
- Syntax generation (`.asSource()` and `.sourcifyOption()` methods)
- Preformatted R output display
- Model terms handling with `jmvcore::composeTerms()`

**Available Analyses:**
1. One Sample T-Test (`ttestones`)
2. Independent Samples T-Test (`ttestis`)
3. Paired Samples T-Test (`ttestps`)
4. ANOVA (`anova`)
5. Correlation (`correlation`)
6. Linear Regression (`regression`)

**Note:** This module uses `jmvcore::Preformatted` for all outputs (shows raw R console output) rather than structured tables. It's excellent for learning basic patterns but ClinicoPath uses more sophisticated result presentation.

### Development Guides

Comprehensive guides are available in `vignettes/`:

1. **`jamovi_module_patterns_guide.md`** - NEW comprehensive guide covering:
   - Module structure and 4-file architecture
   - Data handling patterns (jmvcore functions)
   - State management for plots (serialization solutions)
   - Formula building patterns
   - Syntax generation (asSource methods)
   - Output patterns (Preformatted, Tables, Plots, HTML, Text)
   - jamovi 28.3 features (File option, Text result, vector images), `minApp` gating, and installing current jmvtools/jmvcore
   - Best practices and common pitfalls
   - Reference examples from jmvbaseR

2. **Other guides** (use when relevant):
   - `*_guide.md` files for specific feature implementations

### Quick Reference: Key Patterns

**State Management for Plots:**
```r
# Include visual options in state to trigger updates. `data` is the small
# plot-ready frame - never a fitted model or the cleaned dataset (state is saved in the .omv)
plotState <- list(
    data = plotData,
    plot_title = self$options$plot_title,
    color_palette = self$options$color_palette
)
image$setState(plotState)
```

**`requiresData` on an Image:** `true` only if the renderer, or a `private$` helper it calls, reads `self$data`. jmvcore nulls the data after `.run()`, so a missing flag errors on resize / `.omv` reopen / export (invisible to testthat, which passes `data =`), and a surplus flag re-reads the dataset for nothing. `python3 tools/release_gate.py` traces it.

**Never wrap `jmvcore::reject()` in a catch-all `tryCatch`:** `reject()` is a plain `simpleError`, so the handler swallows validation and bypasses jamovi's error state. Wrap only the third-party call. Details: `vignettes/jamovi_library_review_guide.md` §15–18.

**Data Frame Serialization Fix:**
```r
# Convert to base data.frame before setState() to avoid protobuf issues
plotData <- private$.ensureDataFrame(plotData)
```

**Formula Building:**
```r
# Use jmvcore helpers for safe variable names
lhs <- jmvcore::composeTerm(self$options$dep)
rhs <- jmvcore::composeTerms(modelTerms)
formula <- paste0(lhs, ' ~ ', paste(rhs, collapse=' + '))
```

## Development Memories

### Vignette Management System

The project now uses a sophisticated domain-based vignette copying system in updateModules:

**Domain-Based Vignette Distribution**:

- Vignettes are automatically copied to modules based on domain prefixes in filenames
- Domain patterns: `clinicopath-descriptives-*`, `jjstatsplot-*`, `meddecide-*`, `jsurvival-*`, `general-*`
- Configuration: `updateModules_config.yaml` > `vignette_domains` section
- Special files and exclude patterns are handled via configuration

**Domain-to-Module Mapping**:

```yaml
domain_mapping:
  clinicopath-descriptives: ["ClinicoPathDescriptives"]
  jjstatsplot: ["jjstatsplot"]
  meddecide: ["meddecide"] 
  jsurvival: ["jsurvival"]
  general: ["jjstatsplot", "meddecide", "jsurvival", "ClinicoPathDescriptives"]
```

**Key Features**:

- Automatic discovery of all vignette files (.qmd, .Rmd, .md)
- Pattern-based exclusion of legacy/temp files
- Special file handling for cross-module content
- Statistical reporting of copy operations
- Backward compatibility with manual vignette lists

**When Creating New Vignettes**:

- Use domain prefixes in filenames: `{domain}-{number}-{description}.{ext}`
- For comprehensive guides: `{domain}-{number}-{function}-comprehensive.qmd`
- For legacy versions: `{domain}-{number}-{description}-legacy.Rmd`
- General content goes to all modules: `general-{number}-{topic}.Rmd`

**Configuration Control**:

- `use_domain_based: true` - Enable automatic domain-based copying
- `use_manual_lists: false` - Disable manual vignette file lists
- `include_general: true` - Copy general domain to all modules
- `overwrite_existing: true` - Overwrite existing vignette files

This replaces the previous manual approach where vignette files had to be individually listed in each module's configuration.

### Other Development Notes

- When generating new example data and vignettes add them to appropriate place in updateModules configuration
- Use gemini CLI for large codebase analysis. See instructions here: @CLAUDE-GEMINI.md

## Development Memories

### Using Guide Files

**IMPORTANT:** When working on jamovi module development, implementing features, or troubleshooting issues, **always consult the relevant guide files** in the `vignettes/` directory:

#### Guide Index

**`vignettes/README_GUIDES.md`** - Complete guide index with descriptions and use cases for all 11 available guides.

#### Primary Guides

1. **`vignettes/jamovi_module_patterns_guide.md`** - **START HERE** - Comprehensive jamovi development guide
   - **Use when:** Creating new analyses, debugging state management, implementing plots, building formulas
   - **Contains:** Module structure, 4-file architecture, data handling, state management, formula building, output patterns, best practices
   - **Based on:** jmvbaseR official example + ClinicoPath production code

2. **File-specific guides** (`.a.yaml`, `.b.R`, `.r.yaml`, `.u.yaml`)
   - `jamovi_a_yaml_guide.md` - Analysis definitions (options)
   - `jamovi_b_R_guide.md` - Backend implementation (R6 classes)
   - `jamovi_r_yaml_guide.md` - Results definitions (outputs)
   - `jamovi_u_yaml_guide.md` - User interface definitions

3. **Feature-specific guides**
   - `jamovi_tables_guide.md` - Table output
   - `jamovi_plots_guide.md` - Plot/image output
   - `jamovi_notices_guide.md` - User notices (ERROR/WARNING/INFO)
   - `jamovi_formula_guide.md` - Statistical formulas
   - `jamovi_js_guide.md` - Custom JavaScript
   - `jamovi_actions_guide.md` - UI actions & events

#### When to Use Guides

✅ **Before** implementing a new jamovi analysis → Read `jamovi_module_patterns_guide.md`
✅ **When** encountering state serialization errors → Check State Management section
✅ **When** building statistical models → Reference Formula Building patterns
✅ **When** plots don't update with option changes → Check State Management
✅ **When** variables have special characters/spaces → Reference Data Handling patterns
✅ **When** implementing syntax generation → Check Syntax Generation section

#### How to Use

```bash
# List all available guides
ls vignettes/*_guide.md

# Read a specific guide
cat vignettes/jamovi_module_patterns_guide.md
```

**Note:** These guides are based on analysis of official jamovi examples (jmvbaseR) and production ClinicoPath implementations. They contain validated patterns and solutions to common problems.

### Documentation Structure

#### Submodule Documentation Links
All submodule documentation is hosted on their respective websites following a consistent pattern:
- Base URL: `https://www.serdarbalci.com/{module-name}/`
- Articles/Vignettes: `https://www.serdarbalci.com/{module-name}/articles/{document-name}.html`

The four main submodules and their documentation sites:
1. **ClinicoPathDescriptives**: https://www.serdarbalci.com/ClinicoPathDescriptives/
2. **jjstatsplot**: https://www.serdarbalci.com/jjstatsplot/
3. **jsurvival**: https://www.serdarbalci.com/jsurvival/
4. **meddecide**: https://www.serdarbalci.com/meddecide/

When updating documentation links in README.Rmd, ensure they point to these submodule-specific sites rather than the main ClinicoPathJamoviModule documentation.

### File Update Instructions

- Update NEWS.md when there is version change
- When updating NEWS.md use the current version from DESCRIPTION file
- After adding, renaming, or changing the `description:` of anything in `.claude/commands/` or
  `.claude/skills/`, run `python3 .claude/scripts/build_playbook_index.py`. It regenerates
  `.claude/PLAYBOOKS.md` and `.agents/skills/jamovi-playbooks/SKILL.md`, which are how other
  agents on this machine (Codex, Gemini CLI, Cursor, Copilot, …) discover these playbooks. Both
  are generated and both are gitignored, because they index `.claude/skills/` which is itself
  local-only — edit the source playbook, never the index. `--check` exits non-zero when stale.
  Committed agents read `.claude/commands/` directly via `AGENTS.md` / `GEMINI.md`.

### Module Update Command

- `Rscript _updateModules.R --dry-run` first (prints the plan, the per-module diff and the summary; writes
  nothing), then `Rscript _updateModules.R [--no-install] [module ...]`. Exit status 1 when any module failed.
- Pipeline: `_updateModules_plan.R` decides what ships (pure); `_updateModules_utils.R` applies, builds
  (prepare/document in `Rscript --vanilla` children, logs scanned), verifies (Collate, `pkg::` declarations,
  `prune_imports`, bare-symbol resolution) and installs. A failing module stops before install.
- **`prune_imports` is checked, not obeyed.** It is the only way to REMOVE a stale Import (the
  NAMESPACE->DESCRIPTION sync only ever adds), so it is a standing delete order — and a wrong one ships
  broken code: pruning `magrittr` from OncoPath left `waterfall` unable to run at all (2026-09-16).
  `prune_conflicts()` now re-derives every entry at PLAN time against the files that module will ship
  (`pkg::`, `library`/`require`, `@import`/`@importFrom`, and `requireNamespace`-guarded use — jamovi
  installs Imports and never Suggests, so a guarded package still counts; a `pkg::` call in a formals
  default counts too, fixed 2026-09-22). A clash is a plan error, so `--dry-run` catches it and nothing
  is written. **Never reimplement it as a grep:** it parses, so comments are not uses — over all umbrella
  `R/` a grep hits 15 of the 17 entries, and even scoped to shipped files `robustbase` and `psych` hit
  comment lines only. **When it fires, delete the config entry** — do not
  remove the import tag or the call to satisfy it. It cannot see a bare symbol with no tag anywhere
  (the `magrittr` shape names no package); `verify_module()`'s bare-symbol check owns that class, but it
  runs after apply/prepare/document and is skipped entirely under `modes$extended: false`.
- **A fix made only in a module stops the run.** `module_edits()` (`_updateModules_plan.R`) compares each file the
  run would replace or delete with every version committed here and with what the updater last wrote
  (`_updateModules_written.tsv`, git-ignored). An edit found in neither is a plan error, so `--dry-run` shows it and
  nothing is written. Copy the edit into the umbrella; use `--overwrite=<module>/<path>` only to drop it. Files kept by
  the module (`NEWS.md`, `DESCRIPTION`, `R/zzz_imports.R`, vignettes, its own audit test) are not compared.
- **menuGroup categories** (suffix on the production group): `Survival` production -> jsurvival;
  `SurvivalT` tests -> JamoviTest; `SurvivalP` pending (written, not release-ready) -> umbrella only;
  `SurvivalD` drafts -> umbrella only. Any other group is a plan error.
- **A parked analysis makes every instrument lie, and nothing may be derived from what a module
  holds today.** While an analysis carries a `T`/`P`/`D` suffix the updater deletes its files from
  the sibling, so the gate reports its packages as unused Imports and any test reading
  `R/<name>.b.R` by path errors with `cannot open the connection` - a clean module reads as broken.
  Do NOT add a `prune_imports` entry or delete an `@importFrom` tag on that evidence: `prune_imports`
  is a standing delete order and the analysis will not run when it returns (meddecide/`agreement`,
  2026-09-23; `prune_conflicts()` caught it at plan time, on the way back). Check
  `grep -l 'menuGroup: <module>[TPD]' jamovi/*.a.yaml` before believing an Imports or test reading,
  and `python3 tools/promotion_screen.py --no-git` for the existing collisions (0 shipped, 54 parked).
  Decide "unused" with the parser, never a line-at-a-time grep - `psych::` appears 7 times in
  `agreement.b.R` and every one is a comment or a string. Review guide section 29.
- **Helper files are not listed anywhere.** A helper ships wherever a shipped analysis uses what it defines
  (resolved from the code, including `exists("f")`/`get0("f")`). Name R/ files for their owner:
  `<analysis>-<topic>.R` (one analysis), `utils.R` / `utils-<topic>.R` (two or more), `data-<topic>.R`
  (dataset docs, never shipped). `tests/testthat/test-zzz-analysis-file-naming.R` fails when a name
  disagrees with the actual callers or a top-level name is defined twice. No `@include`/`Collate`.
- Files the updater manages but no longer plans are deleted (R/, jamovi yaml/js, data/*.rda). Never
  touched: `R/zzz_imports.R`, `R/data.R`, `R/*-package.R`, `R/*-data.R`, `R/data-*.R`, `jamovi/i18n`,
  `data/*.csv|omv`. `.omv` example analyses are made and saved in the submodule and never copied from
  the umbrella; the plan only warns when a 0000.yaml `datasets:` entry has no file in `data/`.

### JamoviTest Routing for Dev/Test Slash Commands

When running any of these slash commands on a target `FUNC_NAME`, append a `T` suffix to the `menuGroup:` line in `jamovi/FUNC_NAME.a.yaml` (idempotent — skip if already T-suffixed; `SurvivalP` becomes `SurvivalPT`, `SurvivalD` becomes `SurvivalDT` — every `...T` routes to JamoviTest). This routes the function to the parallel **JamoviTest** module so it can be exercised in isolation while under modification, instead of staying live in the production menu.

Commands that trigger this: `/check-function`, `/check-function-full`, `/review-function`, `/fix-function`, `/generate-test-data`, `/update-refs`, `/document-function`, `/jamovify-function ... --apply` (only `--apply`, not dry-run), `/security-audit-function`. Touch only `menuGroup` — leave `menuSubgroup` alone. The user moves it back manually after testing.

### Development Memory

- `.Rd` and `.h.R` files are autogenerated. make changes on `.b.R` and yaml files
- Tests use their tree's `DESCRIPTION` Package. Umbrella tests may use `ClinicoPath`; submodule tests must resolve their own package. Portable preambles read the local `DESCRIPTION` when present, otherwise use `testthat::testing_package()` for installed checks, and reject missing context. Retrieve objects with `get(..., envir = asNamespace(package), inherits = FALSE)`. Installed-package candidate lists and inherited/global fallbacks can select another module. Check sibling tests with `Rscript --vanilla tools/check_test_namespaces.R ../<module>` and wrong-namespace sentinel regressions in both source and installed-check layouts.

### Notices: the `insert()` index, not the Notice

**CORRECTED 2026-09-22 — this section used to say the opposite, and the old claim was wrong.**
`jmvcore::Notice` serializes fine. It holds no unserializable function references, and jamovi's own
`jmv` uses it in shipping analyses (`conttables.b.R`, `linReg`, `descriptives`, `setAnalysisNotice`).

**The real defect is `jmvcore::Group$insert()`, which has no bounds check.** For any index above
`length(results$items)` it evaluates `.items[index:length(.items)]`; R's `:` counts DOWN, so the
results tree is padded with `NULL`s and the next traversal calls `NULL$asProtoBuf()` — which is
exactly `attempt to apply non-function`, arriving through the serialization path. Measured on
jmvcore 2.7.38 against a real analysis: 21 items, `insert(999,)` → 1978 items / 1955 `NULL`s;
`insert(22,)` → 1 `NULL`. **A `jmvcore::Html` at 999 fails identically** — the element type is
irrelevant. It also fails for `insert(1, ...)` into an *empty* group (`1:0` is `c(1, 0)`).

**There is no append index.** Use `self$results$add(notice)` for the bottom, `insert(1, notice)` for
the top of a non-empty group, and `Array$setHeader(notice)` for an Array (Arrays have no `insert`).
Call `notice$setContent(...)`: the constructor's `content=` leaves `.stale = TRUE`, which makes
`results$isFilled()` FALSE and stops the analysis reaching `complete`.

**Why the HTML `.addNotice()` helpers stay anyway.** They are not a workaround for a serialization
bug — that bug never existed. They stay because of a separate, standing user decision: notice
content renders as escaped plain text and takes no newlines, and the project wants richer
multi-line panels. Do not migrate them on the strength of this correction alone; the rendering
side was never measured. Gate: `check_sentinel_insert` (FAIL, 0 hits everywhere today).
Full account, with the experiment and the 2025-12 history: `vignettes/jamovi_library_review_guide.md`
§ 13, and `vignettes/jamovi_notices_guide.md`.

**All five modules use native notices (user decisions: meddecide 2026-12-19, OncoPath 2026-12-30, jsurvival
2027-01-01; the gate reads native in every shipped analysis that gives messages).** They raise errors, warnings and notes as
`jmvcore::Notice` banners through `.renderNativeNotices(self, <entries>)` (`R/utils-native-notices.R`),
and none declares a `notices` Html or Preformatted item in its `.r.yaml`. The paragraph above is about
unshipped analyses only: never add an Html notices panel to a shipped one. Rules that came
out of the conversion:
- An entry is `list(type, title, content[, refs])` and renders as one line, "title: content". When
  the title is itself a sentence ("Sparse categories."), pass one `content` string and no `title`.
- Text that needs a bold figure or several paragraphs is not a notice. It stays in an Html panel that
  is not a notice channel (the kappaSize calculators' `methodology`). If such a panel's name or
  title says warning, error, notice or message, the gate counts it as a second channel; a panel
  kept on purpose gets `# notice-panel: <item name> <why>` in its `.r.yaml`.
- Before removing a results item, grep the backend for `$<name>` **and** `"<name>"`, and every `.()`
  sentence for the panel's title ("see the Important Information panel").
- `python3 tools/release_gate.py --root ../<module>` prints `notice channels (shipped)`, the
  presentation each module uses today. Read it before choosing one; a module must not mix them.

### Context Limit Management

- If there are errors similar to following, use Gemini CLI with the `-p` flag to analyze large codebases or multiple files that exceed the context limits of Claude. details are in @CLAUDE-GEMINI.md  
  - "Context low" or "Context window exceeded" or "Error: File content (40897 tokens) exceeds maximum allowed tokens (25000). Please use offset and limit parameters to read specific portions of the file, or use the GrepTool to search for specific content."
- in .u.yaml Label is not allowed to have the additional property "visible"
- in .u.yaml description is not allowed
- in .a.yaml type: Level is not allowed to have default (verified: 163/163 Level options in this module carry none). Because it can never have a default, a Level is ALWAYS a required argument of the generated R wrapper. Which types do/don't take a `default:`, and which accept NULL, is tabulated in `.claude/skills/release-review-function/SKILL.md`. `type: File` (jamovi 28.3+) takes no `default:` either, but the compiler gives its wrapper argument `= NULL` (unset = `NULL`, or `list()` with `multiple: true`).
- official jamovi documentation is here './development-documentations-dev.jamovi.org-master' (an old snapshot: its options reference covers only Data, Bool, Integer, Number, List, Variable, Variables — silence there about a newer type is not permission). Exceptions: `api_option-file.md` and `api_text.md` were vendored from upstream on 2026-09-19 (the jamovi 28.3 `File` option and `Text` result), and `tuts0110-module-datasets.md`, `tuts0111-distributing-modules.md` and `submit.md` on 2026-10-08 (library requirements, the `datasets:` contract, side-loading, the submission form at <https://dev.jamovi.org/submit>, and the update flow; `tuts0107` is superseded). The live docs are at <https://dev.jamovi.org>. Submitting or updating a module: `vignettes/jamovi_library_review_guide.md` §30. A listed module updates only when the jamovi team is told (email/Slack), weekly on Mondays; a push alone publishes nothing.
- README.md is overwritten. make changes in README.Rmd
- errors or warnings with jmvtools::prepare() means that the module cannot function in jamovi. there should be no errors.
- private$.checkpoint() is internal jamovi function we do not define it
- jmvtools::check() does not evaluate functions. it checks the presence of jamovi program. To evaluate functions use jmvtools::prepare and devtools::document()
- **ALWAYS consult guides** under `vignettes/` folder when generating codes and features:
  - Primary: `vignettes/jamovi_module_patterns_guide.md` (comprehensive jamovi development guide)
  - Specific features: `vignettes/*_guide.md` (targeted implementation guides)
  - See "Using Guide Files" section above for when and how to use these guides
- The notices feature does not allow new lines for the time being. So we need to update the implementation. For the
  time being we need to have both previous html and the new notices features to be present at the same time.
  Exception: the shipped analyses of all five modules are native-only (see "Notices: the `insert()` index, not the Notice").
- `table$setNote(key, note)` (table footnotes) DOES allow a small subset of HTML tags: `i`, `em` (italic), `b`,
  `strong` (bold), `sub` (subscript), `sup` (superscript). (jamovi intended Markdown but settled on an HTML allow-list
  because modules were already using HTML.) For a paragraph break use TWO newlines (`"...\n\n..."`); a single `\n` is
  collapsed like HTML whitespace. No other HTML is honored. This is distinct from `jmvcore::Notice` content (which
  should avoid HTML). Source: jamovi dev Slack (Damian Dropmann / jonathon). See
  `vignettes/jamovi_tables_guide.md` → "Formatting Notes (Limited HTML)" and `vignettes/jamovi_notices_guide.md`.
  A third renderer, the `type: Text` result (jamovi 28.3+), takes Markdown; `vignettes/jamovi_notices_guide.md` →
  "Which Text Renderer? Notice, setNote, Html or Text" compares all of them.
- you are an expert R-package and jamovi developer. you are an expert in biostatistics working with pathologists and clinicians.
critically evaluate functions. is it mathematically and statistically accurate? is it ready to be used by clinicians and pathologists? is it ready for release?
- The error "attempt to apply non-function" during serialization comes from `self$results$insert(N, ...)` with
  `N` greater than the number of results items — `jmvcore::Group$insert()` has no bounds check and pads the tree
  with `NULL`s. It is NOT about `jmvcore::Notice`, which serializes correctly; an `Html` element at the same index
  fails the same way. Use `$add()` to append. (Corrected 2026-09-22; the earlier wording here blamed Notice.)
- jmvtools::check() only locates jamovi program bin file location. it does not check anything regarding module structure or code.
- jmvtools DESCRIPTION dependencies: a package may now be listed in BOTH `Imports` and `Remotes`. The current jmvtools suppresses the CRAN-mirror download of an import when that package also appears in `Remotes`, installing it only from the remote (previously it tried CRAN first then the remote — redundant, or a failure when the package isn't on CRAN). Intended design: `Imports` *declares* the dependency, `Remotes` says *where to find* it. There's no functional install difference today if a dependency is only in `Remotes`, but list every real run-time dependency in `Imports` anyway (the reviewer "claudia" encourages it); add a `Remotes:` entry only for packages not on CRAN. See `vignettes/jamovi_module_patterns_guide.md` → "DESCRIPTION: Dependencies".
- A submodule resolves names ONLY from its own namespace: its `R/` definitions, the always-attached base packages (`base`/`stats`/`utils`/`graphics`/`grDevices`/`methods`/`datasets`), and whatever its `NAMESPACE` imports. A **bare symbol** — `%>%` above all, and any other infix operator — needs `#' @importFrom magrittr %>%` in that module's `R/zzz_imports.R` **and** the package in `Imports:`. `Imports:` alone puts nothing in scope. `devtools::load_all()` and any interactive `library(dplyr)` hide the failure, and `R CMD check` reports only a NOTE ("no visible global function definition"), so it reaches the user as `could not find function "%>%"`. Found by the 2026-09-16 OncoPath audit: `waterfall` could not run at all. Two generator traps caused it — a `prune_imports` entry in `_updateModules_config.yaml` strips the package from the generated `DESCRIPTION`, and the since-retired `r_symbol_files` copied *named symbols*, so a roxygen-only re-export block never travelled (helpers now ship as whole files). Guarded by the bare-symbol test in `_updateModules_test_dependency_guard.R` and by `Rscript --vanilla tools/submodule_smoke.R <sibling repo>` (installed namespace). Always `--vanilla`: `~/.Rprofile` attaches magrittr in every sibling repo (the umbrella's own `.Rprofile` shadows it), so a plain `Rscript` passes there. See `vignettes/jamovi_library_review_guide.md` §19; audit work: the `library-audit` skill.
- **jamovi 28.3 features: `File` option, `Text` result, Image `mode: vector`** (jamovi 28.3 / jmvtools 28.3.1, 2026-09-18). Full reference and install steps: `vignettes/jamovi_module_patterns_guide.md` → "jamovi 28.3 Features (File, Text, Vector Images)". Install: `install.packages("jmvtools", repos = "https://repo.jamovi.org")` plus the jamovi app ≥ 28.3; for R-side dev/tests, `remotes::install_github("jamovi/jamovi", subdir = "jmvcore")` (jamovi bundles its own jmvcore at runtime; revert with `install.packages("jmvcore")`). Traps:
  1. CRAN jmvcore and the jamovi/GitHub build are **both labelled 2.7.38**, and only the latter has `OptionFile`/`Text`. With the CRAN build, load_all, tests and R CMD check fail with `'OptionFile' is not an exported object`. Test for the class, not the version: `exists("OptionFile", envir = asNamespace("jmvcore"), inherits = FALSE)`. Tests carry that as `skip_if_not()`.
  2. File and Text need `minApp: 28.3.0` in `jamovi/0000.yaml`. That is **module-wide** and locks jamovi ≤ 28.2 users out of the whole submodule, so ask before raising it. The updater never touches minApp, and `python3 tools/release_gate.py [--root ../<sibling>]` fails a module that uses them without it.
  3. `extensions:` only filters the file browser; R does not enforce it. Validate the file in `.b.R`, and never `source`/`eval`/`readRDS` it.
  4. Text is Markdown (marked, GFM). `*`, `_`, `[..](..)` and bare URLs in user strings get formatted, so escape them with `.mdEscape` from `vignettes/jamovi_b_R_guide.md`. HTML entities are not decoded.
  5. `mode: vector` (SVG) is only for bounded-mark plots, never scatter/QQ/jitter.
- **Column `format:` tokens are comma-separated and EXACT-matched** — valid set is `zto`, `pvalue`, `pc`, `log10`, nothing else. `dp:N` and `sf:N` compile but jamovi ignores them (decimals are the user's setting; corrected 2026-12-31, this line used to list them). A percentage is an unrounded proportion with `format: pc`, no "%" in the title. jmvcore does `strsplit(format, ",", fixed = TRUE)` then `"zto" %in% .`, and the jamovi client does `I.split(",")` then `w.includes("zto")`. So `format: zto:4` is ONE token spelled `zto:4`, `zto` is never seen, and the formatting is dropped in silence — no error, no warning. Same for `zto3`, `zto;pvalue`, `zto(3)`, `zto,p:.3`, and the invented `currency`/`proportion`/`percent`. This cost 519 columns before anyone noticed, because the tables guide named the tokens and never the separator. Grammar and rewrite table: `vignettes/jamovi_tables_guide.md` → "The token grammar"; rule: review guide §21; gates: `check_column_formats`, `check_inert_formats`, `check_percent_titles`.
- **An estimate, its interval and its p-value are columns** — one `number` column each, unrounded from the model, never `1.45 (1.10-1.92, p=0.009)` in a text cell. Declare every column in the `.r.yaml` with a real name; columns that the options decide are added in `.init()`; `columns: []` filled in `.run()` blocks a release. Counts go in an `integer` column of their own. Review guide §32; gates: `check_combined_cells`, `check_undeclared_columns`, `check_number_lines`.
- **A displayed statistic is computed, never defaulted** — no literal SE (`se <- 0.1`), no `rnorm()` point estimate, no `# Placeholder` reaching a shown column. When the quantity is genuinely unavailable, pass `NULL` for the se/ci/p cells (jamovi renders an empty cell) and say why once in a `setNote()`; gate a whole column with `visible: (useBootstrap)`. A fabricated CI is invisible — it looks exactly like a real one. Review guide §20; gate: `check_fabricated_stats`. The `D`/`P`/`T` menuGroup convention is NOT containment on its own: a one-line rename promotes everything the analysis carries (§24).
- **A user's column name is not a regex** — `Age (years)`, `A+B`, `Grade 2/3` are ordinary column names; `sub(paste0("^", name), "", x)` reads `(` as a group and `+` as a quantifier, so the strip fails or removes the wrong text and silently corrupts a results label. Use `.stripPrefix(x, prefix)` (`R/utils.R`), `startsWith()`, or `fixed = TRUE`; `jmvcore::composeTerm()` when building a model term. Review guide §22.
- **Plot colours: offer jamovi's global palette** — `jmvcore::colorPalette(n, theme$palette)`; `theme` is already a parameter of every render function (765 of ours take it and none used it). Add a "jamovi (follow global)" choice to each palette option so a document's plots can agree across modules; a named palette the user picks is a legitimate override. Remember `ggtheme` REPLACES earlier `theme()`/`scale_*_manual()`, so apply scales then `ggtheme`. Review guide §23.
- **Promotion is a release** — the shipped surface is clean because the audits swept it; the 331 `D`/`P`/`T` analyses have never been swept and carry the debt (513 malformed formats, 190 private-cache renderers, 47 heavy state payloads, 37 fabricated-statistic methods). `python3 tools/release_gate.py` FAILs on a shipped hit and prints the rest as `promotion debt`. Before moving any analysis out of a `D`/`P`/`T` group, run the gate and clear its hits. Review guide §24.




Always use available 'skills' when possible. Keep the output organized. 
Use these skills to update text and analysis in the project: 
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


## Multi-Model Orchestration Protocol

When a bug fix, feature request, or complex task comes in, follow this workflow:

### Step 1 — Codex: Analyze & Plan
Call the Codex MCP tool and request:
- Root cause analysis of the issue
- A step-by-step solution plan
- List of affected files
- Potential risks and edge cases

### Step 2 — Claude: Implement
Take the plan from Codex and implement it yourself. Run tests after completing each step.

### Step 3 — Fallback: Delegate to Codex
If you fail to resolve a step after 2 attempts, delegate that specific step to Codex via MCP.

### Step 4 — Verify
Validate the final result by running build and test commands.
