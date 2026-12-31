# Self-check for the release_gate.py rules taken from dev.jamovi.org (Distributing Modules,
# Module Datasets; added 2026-10-08): builds a throwaway module that breaks each rule once and
# asserts the gate notices. Run: python3 tools/test_release_gate.py
import os, sys, subprocess, tempfile, importlib.util

GATE = os.path.join(os.path.dirname(os.path.abspath(__file__)), 'release_gate.py')


def write(root, path, text=''):
    p = os.path.join(root, path)
    os.makedirs(os.path.dirname(p), exist_ok=True)
    open(p, 'w').write(text)


with tempfile.TemporaryDirectory() as m:
    subprocess.run(['git', 'init', '-q', m], check=True)
    write(m, 'DESCRIPTION', 'Package: fake\nLicense: AGPL-3\n')
    write(m, 'build/R4.6.0-x/badpkg/DESCRIPTION', 'License: AGPL-3 | file LICENSE\n')
    write(m, 'build/R4.6.0-x/agplonlypkg/DESCRIPTION', 'License: AGPL-3\n')
    write(m, 'build/R4.6.0-x/okpkg/DESCRIPTION', 'License: GPL-2\n')
    osl_header = 'Open Software License v. 3.0 (OSL-3.0)\n'
    write(m, 'build/R4.6.0-x/fileoslpkg/DESCRIPTION', 'License: AGPL-3 | file LICENSE\n')
    write(m, 'build/R4.6.0-x/fileoslpkg/LICENSE', osl_header)
    write(m, 'build/R4.6.0-x/namedoslpkg/DESCRIPTION', 'License: AGPL-3 |\n    OSL-3.0\n')
    write(m, 'build/R4.6.0-x/additionaltermspkg/DESCRIPTION', 'License: AGPL-3 + file LICENSE\n')
    write(m, 'build/R4.6.0-x/additionaltermspkg/LICENSE', osl_header)
    write(m, 'build/R4.6.0-x/unverifiedpkg/DESCRIPTION', 'License: AGPL-3 | file LICENCE\n')
    write(m, 'build/R4.6.0-x/unverifiedpkg/LICENCE', 'Open Software License 2.1\n')
    write(m, 'dist/out.zip', 'x')
    for f in ('a.omv', 'b.omv', 'c.xlsx'):
        write(m, 'data/' + f)
    write(m, 'jamovi/0000.yaml', 'name: fake\ndatasets:\n'
          '  - {name: A, path: a.omv, description: first}\n'
          '  - {name: A, path: b.omv, description: second}\n'
          '  - {name: C, path: c.xlsx, description: third}\n'
          '  - {path: a.omv}\n')

    sys.argv = ['release_gate.py', '--root', m]
    spec = importlib.util.spec_from_file_location('release_gate', GATE)
    rg = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(rg)
    rg.check_license(); rg.check_artifacts(); rg.check_dataset_descriptions()
    fails, warns = '\n'.join(rg.FAIL), '\n'.join(rg.WARN)

    assert 'does not accept AGPL-3' in fails, fails                   # module's own licence
    assert 'badpkg' in warns and 'agplonlypkg' in warns and 'okpkg' not in warns, warns
    assert 'additionaltermspkg' in warns and 'unverifiedpkg' in warns, warns
    assert 'fileoslpkg' not in warns and 'namedoslpkg' not in warns, warns
    assert 'dist/out.zip' in fails, fails                             # dist/ is a build artifact
    assert "name 'A' used twice" in fails, fails                      # dataset name is unique
    assert 'c.xlsx is not .omv or .csv' in fails, fails               # dataset format
    assert 'lacks name/description' in fails, fails                   # required dataset fields
    rg.FAIL.clear()
    rg.WARN.clear()
    write(m, 'DESCRIPTION', 'Package: fake\nLicense: AGPL-3 | file LICENCE\n')
    write(m, 'LICENCE', osl_header)
    rg.check_license()
    assert not rg.FAIL, rg.FAIL                                       # alternative in module metadata
    assert not any(w.startswith('License is ') for w in rg.WARN), rg.WARN
    print('OK: dev.jamovi.org distribution rules all fire')

# Round 8 (2026-10-23 meddecide) checks: one analysis breaks each rule, a second is the clean twin.
with tempfile.TemporaryDirectory() as m:
    write(m, 'jamovi/bad.a.yaml', '''name: bad
menuGroup: fake
options:
  - name: refNegative
    type: String
  # level-as-string: one label shared by several reader columns; the backend lists the levels
  - name: readersPositive
    type: String
  - name: range
    type: String
    default: '0.8,1.0'
  # number-list: open-ended
  - name: cutoffs
    type: String
    default: '1,2,3'
  - name: showGuidance
    type: Bool
    default: true
  - name: plotTheme
    type: List
    options: [a, b]
  - name: lookTheme
    type: List
    options:
      - name: jamovi
      - name: classic
    default: jamovi
''')
    write(m, 'jamovi/bad.u.yaml', '''children:
  - type: CollapseBox
    label: Options
    children:
      - type: VariableSupplier
        children: []
  - type: VariableSupplier
    children: []
  - type: ComboBox
    name: method
    options: [a, b]
  - type: Label
    label: Plot Style
  - type: Label
    label: 'Explain the warning'
  - type: TargetLayoutBox
    label: Patient identifier
  - type: TargetLayoutBox
    label: Outcome Variable (Optional)
''')
    write(m, 'jamovi/bad.r.yaml', '''items:
  - name: instructions
    type: Html
  - name: someHeading
    type: Preformatted
  - name: filled
    type: Preformatted
''')
    write(m, 'R/bad.b.R', '''badClass <- R6::R6Class("badClass", private = list(
    .run = function() {
        on.exit(for (x in items) x$setVisible(FALSE))
        self$results$text$setContent("")
        jmvcore::reject("bad")
    },
    .normal = function() {
        self$results$text$setContent("")
        return()
        jmvcore::reject("never")
    },
    .grid = function() { paste0("<table>", x, "</table>") },
    .populateInstructions = function() { "<table>help</table>" },
    .fill = function() {
        self$results$filled$setContent("x")
        tbl$setNote("error", "failed")
        tbl$setNote("error", NULL)
        tbl$setRow(rowKey = "k", values = list(value = format(k0, digits = 3)))
        x <- .("Fleiss kappa")
        y <- .("Standardization exists to equalise the contribution; the optimism correction")
    }
    # avoids the jmvcore::Notice serialization error
    #
    #
    #
    # NOTE (corrected): jmvcore::Notice serializes fine
))
''')
    sys.argv = ['release_gate.py', '--root', m]
    spec = importlib.util.spec_from_file_location('release_gate', GATE)
    rg = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(rg)
    for fn in (rg.check_html_tables, rg.check_error_presentation, rg.check_variables_first,
               rg.check_level_as_string, rg.check_number_list_strings, rg.check_default_guidance,
               rg.check_empty_preformatted, rg.check_setnote_errors, rg.check_uyaml_structure,
               rg.check_plot_theme_option, rg.check_label_notation, rg.check_text_number_cells,
               rg.check_notice_myths, rg.check_collapsebox_titlecase, rg.check_label_case):
        fn()
    warns = '\n'.join(rg.WARN)
    assert 'bad::.grid (1)' in warns and '.populateInstructions' not in warns, warns  # help is exempt by name
    assert 'bad::.run on.exit hides' in warns and 'bad::.run blanks before reject()' in warns, warns
    assert '.normal' not in warns, warns                              # clearing before a normal return is right
    assert 'supplier(s) in a CollapseBox' in warns and 'CollapseBox before the variables' in warns, warns
    assert 'bad::refNegative' in warns and 'bad::readersPositive' not in warns, warns  # judged, with a reason
    assert 'bad::range' in warns and 'bad::cutoffs' not in warns, warns  # open-ended list waived by comment
    assert 'showGuidance default true' in warns and 'instructions always shown' in warns, warns
    assert 'bad::someHeading' in warns and 'bad::filled' not in warns, warns
    assert '1 shipped setNote' in warns, warns                        # setNote("error", NULL) is a clear
    assert 'method options:' in warns and '"Plot Style"' in warns, warns
    assert 'bad::plotTheme' in warns and 'bad::lookTheme' not in warns, warns  # follows jamovi by default
    assert 'bad.u.yaml:15' in warns and 'bad.b.R:' in warns, warns    # "Explain ..." label; bare eponym
    assert '1 shipped comments repeat' in warns, warns                # the corrected comment is not a hit
    assert 'bad: Patient identifier' in warns and 'Outcome Variable' not in warns, warns  # variable boxes too
    fails = '\n'.join(rg.FAIL)
    assert '1 shipped cells receive R-formatted numbers' in fails, fails
    assert 'equalis' in fails and 'optimis' not in fails, fails        # "optimism" is not British

print('round-8 checks: ok')

# visible: jmvcore evaluates only `^\([$A-Za-z]`; `((`, `(!` and `( x` are always visible.
with tempfile.TemporaryDirectory() as m:
    write(m, 'jamovi/v.r.yaml', '''items:
  - name: a
    visible: ((x || y) && z)
  - name: b
    visible: (!x)
  - name: c
    visible: ( x)
  - name: d
    visible: (z && (x || y))
  - name: e
    visible: ($x)
''')
    sys.argv = ['release_gate.py', '--root', m]
    spec = importlib.util.spec_from_file_location('release_gate', GATE)
    rg = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(rg)
    rg.check_visible_bang()
    warns = '\n'.join(rg.WARN)
    assert 'v.r.yaml:3' in warns and 'v.r.yaml:5' in warns and 'v.r.yaml:7' in warns, warns
    assert 'v.r.yaml:9' not in warns and 'v.r.yaml:11' not in warns, warns
print('visible-expression check: ok')

# setState payload: a heavy object as the VALUE of an innocent key (library-audit 2026-09-15
# jsurvival [LOW], oddsratio plot_nomogram `list(data = mydata, ...)`) was invisible to the key-side pattern.
os.chdir(os.path.dirname(os.path.dirname(GATE)))   # the earlier blocks left a deleted temp dir as cwd
sys.argv = ['release_gate.py']
spec = importlib.util.spec_from_file_location('release_gate', GATE)
rg = importlib.util.module_from_spec(spec)
spec.loader.exec_module(rg)
heavy = lambda payload: sorted({m.group(1) for m in rg._HEAVY.finditer(payload)} |
                               {m.group(1) for m in rg._HEAVY_VALUE.finditer(payload)})
assert heavy('list(data = mydata, dependent = dv)') == ['mydata'], heavy('list(data = mydata, dependent = dv)')
assert heavy('list(fit = cox_fit)') == ['cox_fit', 'fit'] or 'fit' in heavy('list(fit = cox_fit)')
assert heavy('list(nom = private$.nom_object)') == [], heavy('list(nom = private$.nom_object)')
assert heavy('list(data = plotData, fitted = fitted_vals)') == [], heavy('list(data = plotData, fitted = fitted_vals)')
assert heavy('list(n = nrow(mydata), ok = x == model)') == [], heavy('list(n = nrow(mydata), ok = x == model)')
print('setState value-side payload check: ok')

# Round 9 (library-audit 2026-11-20 jsurvival): the gate read 0 for a HIGH and three LOWs. Each
# blind spot below is one the reviewer's list exposed.
with tempfile.TemporaryDirectory() as m:
    write(m, 'jamovi/bad.a.yaml', 'name: bad\nmenuGroup: Survival\noptions: []\n')
    write(m, 'jamovi/bad.r.yaml', 'items:\n  - name: plot\n    type: Image\n    renderFun: .plot\n    requiresData: true\n'
          '  - name: plotRows\n    type: Image\n    renderFun: .plotRows\n    requiresData: true\n')
    write(m, 'R/utils-bad.R', '.describeThing <- function(res) {\n'
          '    paste0("<table><tr><td>Event</td><td>", res$n, "</td></tr></table>")\n}\n')
    write(m, 'R/bad.b.R', r'''badClass <- R6::R6Class("badClass", private = list(
    .run = function() {
        self$results$info$setContent(.describeThing(res))
        plotData <- list(cleanData = cleanData, title = title)
        image$setState(plotData)
        labels <- list(title = title, n = nrow(mydata))
        other$setState(labels)
        jmvcore::reject("Unknown survival type: ", kind)
        jmvcore::reject("Variable '{}' not found", code = NULL, name)
        jmvcore::reject(.("One translated sentence that needs no value at all"))
    },
    .formatScoreGuide = function(n) {
        paste0("<table><tr><th>", .("Metric"), "</th><td>", n, "</td></tr></table>")
    },
    .populateInstructions = function() {
        paste0("<table><tr><td>", .("Choose a variable to begin the analysis"), "</td></tr></table>")
    },
    .cox = function(zph) {
        # rendered as HTML to avoid Notice protobuf issues
        self$results$ph$setContent(paste(utils::capture.output(print(zph)), collapse = "\n"))
    },
    .explain = function() {
        paste0("<p>", "The median time is the first time survival drops below one half", "</p>",
               "<p>", "A wide interval means the estimate is not precise at all", "</p>",
               "<p>", "Read the numbers at risk before trusting the tail", "</p>")
    },
    .codeText = function() {
        # i18n-exempt: generated R code, not prose
        paste0("# Refit this development analysis using upstream packages here",
               "# Supply the same data frame named data to the function",
               "# This code does not validate the model or anything else")
    },
    .translated = function() {
        paste0(.("The median time is the first time survival drops below one half"),
               .("A wide interval means the estimate is not precise at all"),
               .("Read the numbers at risk before trusting the tail"))
    },
    .plot = function(image, ...) {
        state <- image$state
        labelled <- private$.getData()
        TRUE
    },
    .switched = function() {
        third$setState(if (isTRUE(shown[[name]])) plotData else NULL)
        # state-payload: a Kaplan-Meier curve is drawn from rows; measured
        fourth$setState(if (on) plotData else NULL)
    },
    .plotRows = function(image, ...) {
        # render-route: data - the state is a flag
        flag <- image$state
        rows <- private$.cleandata()
        TRUE
    }
))
''')
    sys.argv = ['release_gate.py', '--root', m]
    spec = importlib.util.spec_from_file_location('release_gate', GATE)
    rg = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(rg)
    for fn in (rg.check_html_tables, rg.check_state_payload, rg.check_notice_myths,
               rg.check_untranslated_prose, rg.check_reject_positional, rg.check_render_state_and_data):
        fn()
    warns = '\n'.join(rg.WARN)
    assert 'bad::.formatScoreGuide (1)' in warns, warns               # a help-like NAME does not exempt a data cell
    assert '.populateInstructions' not in warns, warns                # cells that splice .() only are help
    assert 'bad::.cox (printed)' in warns, warns                      # a printed object pushed into a result
    assert 'utils-bad.R::.describeThing (1)' in warns, warns          # a file-level helper a shipped analysis calls
    assert 'bad.b.R:5 (plotData <- list(cleanData))' in '\n'.join(rg.FAIL) and 'bad.b.R:7' not in warns, warns   # FAIL since 2026-12-06
    assert 'bad.b.R:19' in warns, warns                               # "Notice protobuf issues"
    assert 'bad::.explain (3)' in warns and '.translated' not in warns and '.codeText' not in warns, warns
    fails = '\n'.join(rg.FAIL)                                        # blocking since 2026-11-22
    assert 'bad.b.R:8' in fails and 'bad.b.R:9' not in fails and 'bad.b.R:10' not in fails, fails
    assert 'bad::.plot' in warns, warns                               # reads $state and loads the dataset
    assert fails.count('plotData <- list(cleanData)') == 2, fails     # the same payload behind `if (...) else NULL`
    assert 'bad::.plotRows' not in warns, warns                       # a declared data route with a rowless state
print('round-9 checks: ok')

# library-audit 2026-09-16 ClinicoPathDescriptives [LOW] (dataquality): the dataset was wrapped,
# `list(data = as.data.frame(analysis_data), ...)`, and the value-side pattern wanted a bare name.
with tempfile.TemporaryDirectory() as m:
    write(m, 'jamovi/bad.a.yaml', 'name: bad\nmenuGroup: Exploration\noptions: []\n')
    write(m, 'jamovi/bad.r.yaml', 'items:\n  - name: a\n    type: Image\n    renderFun: .plotA\n    requiresData: true\n')
    write(m, 'R/bad.b.R', '''badClass <- R6::R6Class("badClass", private = list(
    .plotA = function(image, ...) {
        if (is.null(image$state)) return(FALSE)
        TRUE
    },
    .run = function() {
        plotData <- list(
            data = as.data.frame(analysis_data),
            threshold = 5
        )
        self$results$a$setState(plotData)
        named <- list(vars = names(analysis_data), threshold = 5)
        self$results$b$setState(named)
    }
))
''')
    sys.argv = ['release_gate.py', '--root', m]
    spec = importlib.util.spec_from_file_location('release_gate', GATE)
    rg = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(rg)
    rg.check_state_payload()
    rg.check_requires_data()
    warns = '\n'.join(rg.WARN)
    fails = '\n'.join(rg.FAIL)                                        # indirect payloads block since 2026-12-06
    assert 'bad.b.R:11 (plotData <- list(analysis_data))' in fails, fails
    assert 'bad.b.R:13' not in fails, fails                           # names(analysis_data) is not the rows
    assert 'draw only from image$state' in '\n'.join(rg.FAIL) and 'bad:a' in '\n'.join(rg.FAIL), rg.FAIL   # surplus blocks
print('wrapped-dataset state payload check: ok')

# Round 4 jjstatsplot (library-audit 2026-09-16 jjstatsplot) checks:
# - 00refs.yaml missing author/year/title (FAIL); entry with no url (FAIL since 2026-12-06)
# - dead Remotes: entry not in Imports/Suggests/Depends (WARN)
# - dotted option names in .a.yaml (FAIL after the five-module shipped count reached zero)
# - raw-data / ggplot object setState (setState(plot), setState(as.data.frame(data)), setState(state_df))
# - counter-variable sequential addRow(rowKey = row_num) in .run()
# - comma-first R6 method definition (`, .plot2 = function(`) still traced by check_requires_data
with tempfile.TemporaryDirectory() as m:
    write(m, 'DESCRIPTION', 'Package: fake\nImports:\n    waffle\nRemotes:\n'
          '    gastonstat/arcdiagram@7be212cd632f182d332eaae088cd6f1db55d5848,\n'
          '    ClinicoPath/waffle@f5150355d99521417cb406156b5ee0c626fe94a8\n')
    write(m, 'jamovi/00refs.yaml', '''refs:
  ggdist:
    type: software
    author: ""
    year: ""
    title: "ggdist: R package"
    url: https://CRAN.R-project.org/package=ggdist
  waffle:
    type: software
    author: "Bob Rudis"
    year: 2024
    title: "waffle"
    url: https://github.com/ClinicoPath/waffle
  nolink:
    type: article
    author: "Royston, P."
    year: 2006
    title: "An article with a DOI and no url"
''')
    write(m, 'jamovi/bad.a.yaml', '''name: bad
menuGroup: JJStatsPlot
options:
  - name: test.value
    type: Number
    default: 0
  - name: testValue
    type: Number
    default: 0
''')
    write(m, 'jamovi/bad.r.yaml', '''items:
  - name: corr
    type: Table
    columns: []
  - name: found
    type: Table
    columns: []
  - name: plot
    type: Image
    renderFun: .plot
  - name: plot2
    type: Image
    renderFun: .plot2
    requiresData: true
refs:
  - ggdist
  - waffle
''')
    write(m, 'R/bad.b.R', '''badClass <- R6::R6Class("badClass", private = list(
    .init = function() {
        self$results$corr$setVisible(FALSE)
    },
    .run = function() {
        self$results$plot$setState(plot)
        self$results$plot$setState(as.data.frame(data))
        self$results$plot$setState(state_df)
        table <- self$results$corr
        row_num <- 1
        table$addRow(rowKey = row_num, values = list(measure = .("Pearson")))
        row_num <- row_num + 1
        table$addRow(rowKey = row_num, values = list(measure = .("R-squared")))
        row_num <- row_num + 1
        table$addRow(rowKey = row_num, values = list(measure = .("Slope")))
        # findings: each row exists only when the data produce it, so the set is not fixed
        found <- self$results$found
        k <- 1
        if (any(is.na(x))) {
            found$addRow(rowKey = k, values = list(pattern = .("Missing data")))
            k <- k + 1
        }
        for (issue in issues) {
            found$addRow(rowKey = k, values = list(pattern = .("Categorical issue")))
            k <- k + 1
        }
        if (n_unique == 1) {
            found$addRow(rowKey = k, values = list(pattern = .("Constant value")))
            k <- k + 1
        }
    }
    , .plot = function(image, ...) {
        TRUE
    }
    , .plot2 = function(image, ...) {
        d <- self$data
        TRUE
    }
))
''')
    sys.argv = ['release_gate.py', '--root', m]
    spec = importlib.util.spec_from_file_location('release_gate', GATE)
    rg = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(rg)
    for fn in (rg.check_refs, rg.check_dead_remotes, rg.check_dotted_options,
               rg.check_state_payload, rg.check_init_row_structure, rg.check_requires_data):
        fn()
    fails, warns = '\n'.join(rg.FAIL), '\n'.join(rg.WARN)
    assert 'ggdist (author/year)' in fails and 'waffle' not in fails, fails
    assert 'have no url: nolink' in fails, fails                      # missing url blocks (2026-12-06)
    assert 'arcdiagram' in warns and 'waffle' not in warns, warns
    assert 'bad::test.value' in fails and 'bad::testValue' not in fails, fails
    assert 'setState(plot)' in fails and 'setState(as.data.frame(data))' in fails and 'setState(state_df)' in fails, fails   # FAIL since 2026-12-06
    assert 'bad::corr (3 counter rows)' in warns, warns
    assert 'bad::found' not in warns, warns                           # conditional rows are findings (2026-12-18)
    assert 'bad:plot2' not in warns + fails, warns + fails            # comma-first .plot2 reads self$data -> NOT surplus
print('round-4 jjstatsplot checks: ok')

# A dotted option is a release blocker only when its analysis ships. Keep D/P/T analyses
# visible as promotion debt, while camelCase/snake_case options remain clean.
with tempfile.TemporaryDirectory() as m:
    for name, group in (('prod', 'JJStatsPlot'), ('draft', 'JJStatsPlotD'),
                        ('pending', 'JJStatsPlotP'), ('testing', 'JJStatsPlotT')):
        write(m, 'jamovi/%s.a.yaml' % name, '''name: %s
menuGroup: %s
options:
  - name: conf.level
    type: Number
  - name: confLevel
    type: Number
  - name: conf_level
    type: Number
''' % (name, group))
    sys.argv = ['release_gate.py', '--root', m]
    spec = importlib.util.spec_from_file_location('release_gate', GATE)
    rg = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(rg)
    rg.check_dotted_options()
    fails = '\n'.join(rg.FAIL)
    assert 'prod::conf.level' in fails, fails
    assert all(name + '::conf.level' not in fails for name in ('draft', 'pending', 'testing')), fails
    assert 'confLevel' not in fails and 'conf_level' not in fails, fails
    assert rg.UNSHIPPED['dotted_options'] == 3, rg.UNSHIPPED
    assert not rg.WARN, rg.WARN
print('dotted-options release/promotion rule: ok')

# check-module 2026-11-27 jjstatsplot: a handler that re-raises (stop(e)) or rejects again does not
# swallow a reject(); only the handler that carries on is listed.
with tempfile.TemporaryDirectory() as m:
    write(m, 'jamovi/rj.a.yaml', 'name: rj\nmenuGroup: fake\noptions: []\n')
    write(m, 'R/rj.b.R', '''rjClass <- R6::R6Class("rjClass", private = list(
    .check = function() {
        jmvcore::reject("bad input")
    },
    .run = function() {
        tryCatch(private$.check(), error = function(e) {
            private$.note <- conditionMessage(e)
            NULL
        })
    },
    .run2 = function() {
        tryCatch(private$.check(), error = function(err) {
            private$.cache <- NULL
            stop(err)
        })
    },
    .run3 = function() {
        tryCatch(private$.check(), error = function(e) jmvcore::reject(conditionMessage(e)))
    }
))
''')
    sys.argv = ['release_gate.py', '--root', m]
    spec = importlib.util.spec_from_file_location('release_gate', GATE)
    rg = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(rg)
    rg.check_reject_swallowed()
    out = '\n'.join(rg.FAIL + rg.WARN)
    assert 'rj.b.R:6 .run (.check)' in out, out                       # swallowing handler listed
    assert '.run2' not in out and '.run3' not in out, out             # re-raising handlers are not
print('reject_swallowed re-raise rule: ok')

# check-module 2026-11-28 multisurvival: a per-run cache wrapper rejects only on its first call. When
# the analysis also calls it outside every tryCatch, calls inside a handler return the cache.
with tempfile.TemporaryDirectory() as m:
    write(m, 'jamovi/cw.a.yaml', 'name: cw\nmenuGroup: fake\noptions: []\n')
    write(m, 'R/cw.b.R', '''cwClass <- R6::R6Class("cwClass", private = list(
    .clean_impl = function() {
        jmvcore::reject("no rows")
    },
    .clean = function() {
        if (!private$.done) {
            private$.cache <- private$.clean_impl()
            private$.done <- TRUE
        }
        private$.cache
    },
    .other_impl = function() {
        jmvcore::reject("bad")
    },
    .other = function() {
        if (!private$.odone) {
            private$.ocache <- private$.other_impl()
            private$.odone <- TRUE
        }
        private$.ocache
    },
    .run = function() {
        d <- private$.clean()
        tryCatch(private$.clean(), error = function(e) NULL)
        tryCatch(private$.other(), error = function(e) NULL)
    }
))
''')
    sys.argv = ['release_gate.py', '--root', m]
    spec = importlib.util.spec_from_file_location('release_gate', GATE)
    rg = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(rg)
    rg.check_reject_swallowed()
    out = '\n'.join(rg.FAIL + rg.WARN)
    assert '(.clean)' not in out, out                                 # cached, called unguarded: not listed
    assert '(.other)' in out, out                                     # cached, only ever guarded: listed
print('reject_swallowed cache-wrapper rule: ok')

# Round 10 (library-audit 2026-12-05 jjstatsplot 1.1.9): six new/upgraded checks covering
# menuIcons + duplicate inst/jamovi/icon.svg, mixed/dual notice channels & bare English severity
# prefixes, multi-line/custom-formatter text-number cells (skipping type: number columns),
# paste()/ifelse-word .() splices, inherited .a.yaml Title Case controls, and R package names /
# theme_* / unaccented Cramer's V (exempting ggstatsplot).
with tempfile.TemporaryDirectory() as m:
    write(m, 'jamovi/icon.svg', '<svg viewBox="0 0 74 44"></svg>\n')
    write(m, 'inst/jamovi/icon.svg', '<svg viewBox="0 0 74 44"></svg>\n')
    write(m, 'jamovi/0000.yaml', 'name: fake\nversion: 1.1.9\n')
    write(m, 'jamovi/bad.a.yaml', '''name: bad
menuGroup: JJStatsPlot
options:
  - name: alpha
    title: Point Transparency
    type: Number
    default: 0.5
  - name: goodOpt
    title: Point size
    type: Number
    default: 2
  - name: ggpubrPalette
    title: ggpubr color palette
    type: List
    options:
      - title: Default (theme_minimal)
        name: minimal
      - title: ggstatsplot theme
        name: ggstatsplot
    default: minimal
''')
    write(m, 'jamovi/bad.u.yaml', '''compilerMode: tame
children:
  - type: CollapseBox
    label: Publication-Ready Plots (ggpubr)
    children:
      - type: TextBox
        name: alpha
      - type: TextBox
        name: goodOpt
      - type: ComboBox
        name: ggpubrPalette
''')
    write(m, 'jamovi/bad.r.yaml', '''items:
  - name: notices
    type: Preformatted
  - name: warnings
    type: Html
    visible: false
  - name: summary
    type: Table
    columns:
      - name: statistic
        type: text
      - name: value
        type: text
  - name: numericTbl
    type: Table
    columns:
      - name: metric
        type: text
      - name: value
        type: number
  - name: tests
    type: Table
    columns:
      - name: cramers_v
        title: "Cramer's V"
        type: number
''')
    write(m, 'R/bad.b.R', r'''badClass <- R6::R6Class("badClass", private = list(
    .renderNotices = function() {
        prefix <- switch(notice$type, ERROR = "ERROR: ", WARNING = "WARNING: ", "")
        self$results$notices$setContent(prefix)
        self$results$warnings$setContent("<div>warn</div>")
    },
    .run = function() {
        table <- self$results$summary
        table$setRow(rowKey = "mean", values = list(
            value = private$.fmtNum(x_mean)))
        table$setRow(rowKey = "sd", values = list(
            value = base::format(x_sd, digits = 3)))
        self$results$numericTbl$setRow(rowKey = "mean", values = list(
            value = round(x_mean, 4)))
        s1 <- paste(.('Sample size:'), n_eff, .('weighted observations (from'), nrow(df), .('tabulated rows)'))
        s2 <- paste(.("Lollipop Chart:"), dep_var, .("by"), group_var)
        s3 <- ifelse(d > 0.5, .("highly"), .("sparsely"))
        s4 <- paste(.("<li><strong>Density:</strong>"), round(d, 4), sprintf(.("(%s connected)"), s3), "</li>")
        ok_html <- paste0("<strong>", .("Clinical Application:"), "</strong> ", .("Compare proportions."))
        note <- "<p>Bayesian approach computes posterior Cramer's V.</p>"
        note_ok <- "<p>Posterior Cram\u00e9r's V.</p>"
    }
))
''')
    # Second analysis using native Notice so single-module tree mixes channels
    write(m, 'jamovi/nat.a.yaml', 'name: nat\nmenuGroup: JJStatsPlot\noptions: []\n')
    write(m, 'jamovi/nat.r.yaml', 'items: []\n')
    write(m, 'R/nat.b.R', '''natClass <- R6::R6Class("natClass", private = list(
    .run = function() {
        n <- jmvcore::Notice$new(self$options, name = "ok", type = jmvcore::NoticeType$INFO)
        self$results$insert(1, n)
    }
))
''')
    # Parked draft should count as promotion debt, not shipped warning
    write(m, 'jamovi/draft.a.yaml', '''name: draft
menuGroup: JJStatsPlotD
options:
  - name: x
    title: Title Case Control
    type: Number
''')
    write(m, 'jamovi/draft.u.yaml', '''compilerMode: tame
children:
  - type: TextBox
    name: x
''')
    sys.argv = ['release_gate.py', '--root', m]
    spec = importlib.util.spec_from_file_location('release_gate', GATE)
    rg = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(rg)
    for fn in (rg.check_menu_icons, rg.check_notice_channels, rg.check_text_number_cells,
               rg.check_i18n_splices, rg.check_control_sentencecase, rg.check_label_notation):
        fn()
    warns = '\n'.join(rg.WARN)
    fails = '\n'.join(rg.FAIL)
    assert 'no menuIcons: mapping' in warns and 'duplicate icon in inst/jamovi/icon.svg' in warns, warns
    assert '1 shipped analyses write notices to two separate channels (standardise on one): bad' in warns, warns
    assert '2 shipped notice severity prefixes bypass .()' in warns, warns
    assert 'module mixes 3 notice presentations' in warns, warns
    assert '2 shipped cells receive R-formatted numbers: bad:9, bad:11' in fails, fails  # promoted to FAIL; skips numericTbl round()
    assert 'bad.b.R:15' in warns and 'bad.b.R:16' in warns and 'bad.b.R:17' in warns and 'bad.b.R:18' in warns, warns
    assert 'bad.b.R:19' not in warns, warns                           # bold label + full sentence is not a splice
    assert 'bad (1)' in warns and 'draft' not in warns, warns         # inherited .a.yaml Title Case; draft is debt
    assert rg.UNSHIPPED['control_sentencecase'] == 1, rg.UNSHIPPED
    assert 'bad.a.yaml:13' in warns and 'bad.a.yaml:16' in warns, warns  # ggpubr + theme_minimal
    assert 'bad.a.yaml:18' not in warns, warns                        # ggstatsplot theme is exempt
    assert 'bad.u.yaml:4' in warns, warns                             # CollapseBox (ggpubr)
    assert 'bad.r.yaml:25' in warns and 'bad.b.R:20' in warns, warns  # Cramer's V in YAML and R string
    assert 'bad.b.R:21' not in warns, warns                           # accented Cram\u00e9r's V is clean
    # An empty map, a draft-only key, and a different registered asset leave icon.svg unused.
    rg.WARN.clear()
    os.remove(os.path.join(m, 'inst/jamovi/icon.svg'))
    write(m, 'jamovi/figure.svg', '<svg/>\n')
    for mapping in ('menuIcons: {}\n', 'menuIcons:\n  JJStatsPlotD: icon.svg\n',
                    'menuIcons:\n  JJStatsPlot: figure.svg\n'):
        write(m, 'jamovi/0000.yaml', mapping)
        rg.check_menu_icons()
        assert any('no shipped menuGroup references jamovi/icon.svg' in w for w in rg.WARN), rg.WARN
        rg.WARN.clear()

    # A correctly mapped ribbon icon and an unrelated SVG asset may coexist.
    write(m, 'jamovi/0000.yaml', 'name: fake\nversion: 1.1.9\nminApp: 28.0.0\nmenuIcons:\n  JJStatsPlot: icon.svg\n')
    rg.check_menu_icons()
    assert not rg.WARN, rg.WARN
    os.remove(os.path.join(m, 'jamovi/icon.svg'))
    write(m, 'jamovi/0000.yaml', 'name: fake\n')
    rg.check_menu_icons()
    assert not rg.WARN, rg.WARN
    # Round-10 post-implement refinements: .renderNativeNotices(), easyalluvial/RColorBrewer, minApp float & ggforce floor
    write(m, 'jamovi/nat.a.yaml', 'name: nat\nmenuGroup: JJStatsPlot\noptions:\n  - name: p\n    type: List\n    options:\n      - title: RColorBrewer Set1\n        name: set1\n      - title: easyalluvial (simplified flow)\n        name: t2\n')
    write(m, 'R/nat.b.R', 'natClass <- R6::R6Class("natClass", private = list(.run = function() .renderNativeNotices(self, list())))\n')
    rg.WARN.clear(); rg.FAIL.clear()
    rg.check_label_notation()
    w_pkg = '\n'.join(rg.WARN)
    assert 'nat.a.yaml:7' in w_pkg and 'nat.a.yaml:9' in w_pkg, w_pkg
    rg.WARN.clear(); rg.FAIL.clear()
    os.remove(os.path.join(m, 'jamovi/bad.a.yaml'))
    os.remove(os.path.join(m, 'jamovi/bad.r.yaml'))
    os.remove(os.path.join(m, 'R/bad.b.R'))
    rg.check_notice_channels()
    assert not rg.WARN, rg.WARN  # single native channel via .renderNativeNotices()
    # minApp float trap (unquoted 28.0) and ggforce >= 0.5.0 under 2.7.27
    write(m, 'DESCRIPTION', 'Package: fake\nVersion: 1.1.9\nImports: ggforce (>= 0.5.0)\n')
    write(m, 'jamovi/0000.yaml', 'name: fake\nversion: 1.1.9\nminApp: 28.0\n')
    rg.FAIL.clear()
    rg.check_min_app()
    assert any('3-part semver string' in f for f in rg.FAIL), rg.FAIL
    write(m, 'jamovi/0000.yaml', 'name: fake\nversion: 1.1.9\nminApp: 2.7.27\n')
    rg.FAIL.clear()
    rg.check_min_app()
    assert any('ggforce (>= 0.5.0)' in f for f in rg.FAIL), rg.FAIL
    write(m, 'jamovi/0000.yaml', 'name: fake\nversion: 1.1.9\nminApp: 28.0.0\n')
    rg.FAIL.clear()
    rg.check_min_app()
    assert not rg.FAIL, rg.FAIL
print('round-10 jjstatsplot checks: ok')

# library-audit 2026-09-16 ClinicoPathDescriptives [LOW]: an unnumbered reorder can
# throw on a string or silently swap two numbers. Both block, even if lookup misses.
with tempfile.TemporaryDirectory() as m:
    write(m, 'jamovi/i18n/tr.po', """msgid ""
msgstr ""

msgid "Only the level '%s' is left, holding all %d rows."
msgstr "Tüm %d satırı içeren yalnızca '%s' düzeyi kaldı."

msgid "After %s adjustment across the %d variables, none differed."
msgstr "%2$d değişken genelinde %1$s düzeltmesinden sonra, hiçbiri farklı değil."

msgid "Power = %.1f%% at alpha = %g"
msgstr "Alfa = %g düzeyinde güç = %%%.1f"

msgid "Estimated power = %.1f%% at alpha = %g"
msgstr "Alfa = %2$g düzeyinde tahmini güç = %%%1$.1f"
""")
    sys.argv = ['release_gate.py', '--root', m]
    spec = importlib.util.spec_from_file_location('release_gate', GATE)
    rg = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(rg)
    rg.check_i18n_po_formats()
    fails = '\n'.join(rg.FAIL)
    assert '2 translations do not keep their sprintf conversions' in fails, fails
    assert 'Only the level' in fails and 'Power = ' in fails, fails
    assert 'Estimated power' not in fails, fails
    assert 'wrong values' in fails, fails
    assert 'After %s adjustment' not in fails, fails                  # %n$ markers keep Turkish word order
print('reordered sprintf translation check: ok')

# library-audit 2026-09-16 ClinicoPathDescriptives [INFO]: a TODO/FIXME comment in a shipped R file blocks;
# the word in code (a translated "TODO" label) or in a generated header does not.
with tempfile.TemporaryDirectory() as m:
    write(m, 'R/bad.b.R', '# TODO (cleanup): split this file\nx <- 1  # plain note\ntag <- .("TODO")\n')
    write(m, 'R/bad.h.R', '# FIXME generated\n')
    write(m, 'R/ok.b.R', '    # The audit note that stood here was re-verified.\n')
    sys.argv = ['release_gate.py', '--root', m]
    spec = importlib.util.spec_from_file_location('release_gate', GATE)
    rg = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(rg)
    rg.check_todo_comments()
    fails = '\n'.join(rg.FAIL)
    assert '1 TODO/FIXME comments in shipped R files' in fails and 'bad.b.R:1' in fails, fails
    assert 'bad.b.R:3' not in fails and 'bad.h.R' not in fails and 'ok.b.R' not in fails, fails
print('TODO/FIXME comment check: ok')

# library-audit 2026-09-16 ClinicoPathDescriptives [LOW]: a .() literal hard-wrapped over several lines
# (crosstable's finalfit note) is read whole; padding blocks since 2026-12-06.
with tempfile.TemporaryDirectory() as m:
    write(m, 'jamovi/bad.a.yaml', 'name: bad\nmenuGroup: Exploration\noptions: []\n')
    write(m, 'R/bad.b.R', 'a <- .(" leading")\nb <- .("<b>Note</b> wrapped\n  over lines\n")\n'
          '# c <- .(" commented")\nd <- .("...an ellipsis is fine")\ne <- .("Whole sentence.")\n'
          'f <- .("trailing ")\n')
    sys.argv = ['release_gate.py', '--root', m]
    spec = importlib.util.spec_from_file_location('release_gate', GATE)
    rg = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(rg)
    rg.check_i18n_padding()
    fails = '\n'.join(rg.FAIL)
    assert '3 separator/padding sites' in fails, fails
    assert 'bad.b.R:1' in fails and 'bad.b.R:2' in fails and 'bad.b.R:8' in fails, fails   # b spans lines 2-4
    assert 'bad.b.R:5' not in fails and 'bad.b.R:6' not in fails and 'bad.b.R:7' not in fails, fails
    # a sentence attached through a placeholder after a full stop; tag pairs, versions and values are fine
    write(m, 'R/bad.b.R', 'a <- .("Found {n} using {method}.{caveat}")\nb <- .("<b>Sparse table.</b>%s")\n'
          'c <- .("{tag1}Not a verdict.{tag2} Text.")\nd <- .("R version {major}.{minor}.")\n'
          'e <- .("Found {n}. {total} rows were read.")\nf <- .("p = 0.%s")\n# g <- .("Commented.{x}")\n')
    rg.FAIL.clear(); rg.WARN.clear()
    rg.check_i18n_padding()
    assert not rg.WARN, rg.WARN
    assert len(rg.FAIL) == 1 and rg.FAIL[0].startswith('2 shipped') and rg.FAIL[0].endswith('bad.b.R:1, bad.b.R:2'), rg.FAIL
print('multi-line .() padding check: ok')

# Round 10's word-order forms must survive line wrapping without reading quoted code or comments.
with tempfile.TemporaryDirectory() as m:
    write(m, 'jamovi/splices.a.yaml', 'name: splices\nmenuGroup: Exploration\noptions: []\n')
    write(m, 'R/splices.b.R', r'''label <- paste0(
    .("Count #1: "),                  # parentheses and commas in comments: ),
    NROW(df[keep, "cases (selected)"]),
    .(" observations")
)
density <- ifelse(
    d > 0.5,
    .("highly"),
    .("sparsely")
)
note <- paste(
    .("Density:"),
    density,
    sprintf(.("(%s connected)"), description)
)
literal <- 'paste(.("Count:"), n, .("observations"))'
# commented <- paste(.("Count:"), n, .("observations"))
html <- paste0(.("<b>Label:</b>"), " ", .("A complete sentence."))
paragraphs <- paste(.("See the table."), html, .("Read the instructions."), sep = "\n")
description <- ifelse(has_edges, .("Connected network"), .("Disconnected network"))
sentences <- paste(.("See the table."), sprintf(.("There are %d results."), n), .("Read the instructions."))
list_items <- paste(c(.("Fill by"), .("Weight variable"), .("Node labels")), collapse = ", ")
layout <- paste0(.("Introductory text"), paste0("</p><h3>", .("Next section"), "</h3><p>"), .("New text"))
''')
    sys.argv = ['release_gate.py', '--root', m]
    spec = importlib.util.spec_from_file_location('release_gate', GATE)
    rg = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(rg)
    rg.check_i18n_splices()
    assert len(rg.WARN) == 1 and '3 shipped sites splice' in rg.WARN[0], rg.WARN
    assert rg.WARN[0].endswith('splices.b.R:1, splices.b.R:6, splices.b.R:11'), rg.WARN
    assert not rg.FAIL, rg.FAIL
print('multi-line .() splice check: ok')

# Round 4 CPD follow-up (2026-12-17):
# - check_i18n_padding covers single-quoted .('...'), escaped \n/\t edge whitespace, helper R/*.R, and tracks debt
# - check_i18n_braced_escape is FAIL on shipped analyses (including single-quoted/multi-line), debt on D/P/T
# - check_i18n_catalog_scope checks both unused catalog entries AND missing shipped R .() strings AND po/json drift
with tempfile.TemporaryDirectory() as m:
    write(m, 'jamovi/prod.a.yaml', 'name: prod\nmenuGroup: Exploration\noptions: []\n')
    write(m, 'jamovi/draft.a.yaml', 'name: draft\nmenuGroup: ExplorationD\noptions: []\n')
    write(m, 'R/prod.b.R', r'''a <- .(' leading single')
b <- .("\nEscaped newline")
c <- .("Clean \u03b1 escape")
d <- .('Braced \u{03b1} escape')
e <- .("Multi-line\nbraced \u{2192} escape")
f <- .("Missing from catalog")
''')
    write(m, 'R/utils-helper.R', 'h <- .("helper trailing ")\n')
    write(m, 'R/draft.b.R', 'x <- .(" draft padded")\ny <- .("Draft \\u{2022} bullet")\nz <- .("Unshipped missing")\n')
    write(m, 'jamovi/i18n/catalog.pot', '''msgid ""
msgstr ""

msgid " leading single"
msgstr ""

msgid "\\nEscaped newline"
msgstr ""

msgid "Clean α escape"
msgstr ""

msgid "Braced \\u{03b1} escape"
msgstr ""

msgid "Multi-line\\nbraced \\u{2192} escape"
msgstr ""

msgid "helper trailing "
msgstr ""

msgid "Foreign unused string"
msgstr ""
''')
    write(m, 'jamovi/i18n/tr.po', '''msgid ""
msgstr ""

msgctxt "IQR"
msgid "Median"
msgstr "Medyan"

msgid "Clean α escape"
msgstr "Temiz α kaçışı"
''')
    write(m, 'inst/i18n/tr.json', '''{
  "domain": "messages",
  "locale_data": {
    "messages": {
      "": {"domain": "messages", "lang": "tr"},
      "IQR\\u0004Median": ["Medyan"],
      "Clean \\u03b1 escape": ["Eski çeviri"]
    }
  }
}
''')
    # Run in umbrella-like mode (without --root) so _file_shipped distinguishes prod vs draft
    orig_argv = list(sys.argv)
    repo_root = os.path.dirname(os.path.dirname(GATE))
    try:
        os.chdir(repo_root)
        sys.argv = ['release_gate.py']
        spec = importlib.util.spec_from_file_location('release_gate', GATE)
        rg = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(rg)
        os.chdir(m)
        rg.ROOT = m
        rg.FULL = False
        rg.FAIL.clear(); rg.WARN.clear(); rg.UNSHIPPED.clear()
        rg._shipped.cache_clear()
        rg.check_i18n_padding()
        rg.check_i18n_braced_escape()
        rg.check_i18n_catalog_scope()
        fails, warns = '\n'.join(rg.FAIL), '\n'.join(rg.WARN)
        assert '3 separator/padding sites' in fails, fails
        assert 'prod.b.R:1' in fails and 'prod.b.R:2' in fails and 'utils-helper.R:1' in fails, fails
        assert 'draft.b.R' not in fails and rg.UNSHIPPED['i18n_padding'] == 1, (fails, rg.UNSHIPPED)
        assert '2 .() strings use a braced' in fails, fails
        assert 'prod.b.R:4' in fails and 'prod.b.R:5' in fails and 'prod.b.R:3' not in fails, fails
        assert 'draft.b.R' not in fails and rg.UNSHIPPED['i18n_braced_escape'] == 1, (fails, rg.UNSHIPPED)
        assert '1 of 7 catalog.pot msgids are used by no source' in warns, warns
        assert '1 shipped R .() string(s) are missing from catalog.pot' in warns and 'Missing from catalog' in warns, warns
        assert 'Unshipped missing' not in warns, warns
        assert 'tr (po_only=0, json_only=0, diff=1)' in warns, warns
        # When tr.json matches tr.po (including msgctxt\x04msgid), po/json drift clears
        write(m, 'inst/i18n/tr.json', '''{
  "domain": "messages",
  "locale_data": {
    "messages": {
      "": {"domain": "messages", "lang": "tr"},
      "IQR\\u0004Median": ["Medyan"],
      "Clean \\u03b1 escape": ["Temiz \\u03b1 kaçışı"]
    }
  }
}
''')
        rg.WARN.clear()
        rg.check_i18n_catalog_scope()
        assert not any('out of sync' in w for w in rg.WARN), rg.WARN
    finally:
        os.chdir(repo_root)
        sys.argv = orig_argv
print('round-4 CPD follow-up i18n checks: ok')

# 2026-12-17 ClinicoPathDescriptives learn pass: a scalar `refs: key` is a citation too (30 shipped ones were
# never read, so a dangling scalar could not fail), and a module translation the umbrella tr.po lacks is
# overwritten by the next regeneration (i18n_files).
with tempfile.TemporaryDirectory() as m:
    write(m, 'jamovi/00refs.yaml', '''refs:
  good:
    type: software
    author: "A"
    year: 2024
    title: "good"
    url: https://example.org
    volume: 2
    pages: "355"
  numericPages:
    type: article
    author: "B"
    year: 2017
    title: "numeric"
    url: https://example.org
    pages: 355
''')
    write(m, 'jamovi/sc.r.yaml', '''items:
  - name: a
    type: Html
    refs: good
  - name: b
    type: Html
    refs: scalarDangling
  - name: c
    type: Html
    refs:
      # a comment inside the list
      - listDangling
''')
    write(m, 'umb/_updateModules_config.yaml', '''modules:
  fake:
    i18n_files: ["tr.po"]
  own:
    directory: /x/own
''')
    head = 'msgid ""\nmsgstr ""\n\n'
    write(m, 'umb/jamovi/i18n/tr.po', head + 'msgid "Same"\nmsgstr "Ayni"\n\nmsgid "Differs"\nmsgstr "Eski"\n\n'
          'msgid "Empty upstream"\nmsgstr ""\n')
    write(m, 'jamovi/i18n/tr.po', head + 'msgid "Same"\nmsgstr "Ayni"\n\nmsgid "Differs"\nmsgstr "Yeni"\n\n'
          'msgid "Empty upstream"\nmsgstr "Dolu"\n\nmsgid "Untranslated here"\nmsgstr ""\n')
    write(m, 'DESCRIPTION', 'Package: fake\n')
    sys.argv = ['release_gate.py', '--root', m]
    spec = importlib.util.spec_from_file_location('release_gate', GATE)
    rg = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(rg)
    rg.UMBRELLA = os.path.join(m, 'umb')
    rg.check_refs()
    rg.check_i18n_umbrella_sync()
    fails, warns = '\n'.join(rg.FAIL), '\n'.join(rg.WARN)
    assert 'listDangling, scalarDangling' in fails and 'good' not in fails, fails
    # pages reaches protobuf uncoerced; year and volume are coerced, so they may be numbers
    assert '1 citation fields' in fails and 'numericPages (pages)' in fails, fails
    assert '2 translations in jamovi/i18n/tr.po' in warns, warns
    assert "'Differs'" in warns and "'Empty upstream'" in warns and 'Same' not in warns, warns
    write(m, 'DESCRIPTION', 'Package: own\n')       # the updater never copies a catalog here
    rg.WARN.clear()
    rg.check_i18n_umbrella_sync()
    assert not rg.WARN, rg.WARN
print('scalar refs and umbrella translation sync: ok')

# 2026-12-19: a notice panel is found by its name or its title, not by three fixed names. crosstable
# shipped `errorNotice` and `dataQualityNotice` beside native banners and the module read "native 13".
with tempfile.TemporaryDirectory() as m:
    write(m, 'DESCRIPTION', 'Package: fake\n')
    native = '.run = function() {\n        .renderNativeNotices(self, list())\n'
    for name, body in (
            ('byname', 'self$results$errorNotice$setContent(x)'),          # panel named for what it carries
            ('bytitle', 'self$results$assumptions$setContent(x)'),         # neutral name, title says Warnings
            ('byloop', 'for (out in c("strongWarnings")) self$results[[out]]$setContent(x)'),
            ('waived', 'self$results$metaWarning$setContent(x)'),          # reviewed: # notice-panel:
            ('helponly', 'self$results$ExplanationMessage$setContent(x)'), # help vocabulary is not a notice
            ('unwritten', 'self$results$table$setRow(1, list())'),         # declared, never referred to
            ('parked', 'self$results$errorNotice$setContent(x)')):
        write(m, 'jamovi/%s.a.yaml' % name, 'name: %s\nmenuGroup: %s\noptions: []\n'
              % (name, 'FakeD' if name == 'parked' else 'Fake'))
        write(m, 'R/%s.b.R' % name, '%sClass <- R6::R6Class("%sClass", private = list(\n    %s        %s\n    }\n))\n'
              % (name, name, native, body))
    item = 'items:\n  - name: %s\n    title: %s\n    type: Html\n'
    write(m, 'jamovi/byname.r.yaml', item % ('errorNotice', 'Problem'))
    write(m, 'jamovi/bytitle.r.yaml', item % ('assumptions', 'Statistical Assumptions & Warnings'))
    write(m, 'jamovi/byloop.r.yaml', item % ('strongWarnings', 'Strong'))
    write(m, 'jamovi/waived.r.yaml', item % ('metaWarning', 'Meta-analysis warning')
          + '    # notice-panel: metaWarning sits beside the table it qualifies\n')
    write(m, 'jamovi/helponly.r.yaml', item % ('ExplanationMessage', 'Explanation'))
    write(m, 'jamovi/unwritten.r.yaml', item % ('errorNotice', 'Error'))
    write(m, 'jamovi/parked.r.yaml', item % ('errorNotice', 'Error'))
    sys.argv = ['release_gate.py', '--root', m]
    spec = importlib.util.spec_from_file_location('release_gate', GATE)
    rg = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(rg)
    rg.check_notice_channels()
    warns = '\n'.join(rg.WARN)
    assert ('3 shipped analyses write notices to two separate channels (standardise on one): '
            'byloop (native, strongWarnings), byname (native, errorNotice), bytitle (native, assumptions)') in warns, warns
    assert 'module mixes 2 notice presentations across shipped analyses (html 3, native 6)' in warns, warns
    assert rg.UNSHIPPED['notice_dual_channel'] == 1, rg.UNSHIPPED
print('notice panels found by name or title: ok')

# library-audit 2026-12-29 meddecide: one analysis with every fault of that round, one without any.
with tempfile.TemporaryDirectory() as m:
    write(m, 'jamovi/0000.yaml', 'name: fake\n')
    for name in ('bad', 'good', 'textonly'):
        write(m, 'jamovi/%s.a.yaml' % name, 'name: %s\nmenuGroup: Fake\noptions:\n  - name: vars\n    type: Variables\n' % name)
    write(m, 'jamovi/bad.r.yaml', "items:\n  - name: tab\n    title: ''\n    type: Table\n    columns: []\n")
    write(m, 'jamovi/good.r.yaml', "items:\n  - name: tab\n    title: Results\n    type: Table\n    columns: []\n")
    write(m, 'jamovi/textonly.r.yaml', "items:\n  - name: answer\n    title: Answer\n    type: Html\n")
    write(m, 'R/bad.b.R', '''badClass <- R6::R6Class("badClass", private = list(
    .init = function() {
    },
    .run = function() {
        private$.clearAll()
        private$.validate()
        for (v in self$options$vars) {
            self$results$tab$addRow(rowKey = v, values = list(var = v))
        }
        html <- "<div style='border: 1px solid red;'><b>Note:</b> text</div>"
    },
    .clearAll = function() {
        for (item in self$results$items) item$setState(NULL)
    },
    .validate = function() {
        if (length(self$options$vars) < 2) jmvcore::reject("Validation failed")
    }
))
''')
    write(m, 'R/good.b.R', '''goodClass <- R6::R6Class("goodClass", private = list(
    .init = function() {
        for (v in self$options$vars) self$results$tab$addRow(rowKey = v, values = list(var = v))
    },
    .run = function() {
        private$.validate()
        private$.clearAll()
        for (v in self$options$vars) self$results$tab$setRow(rowKey = v, values = list(n = 1))
    },
    .clearAll = function() {
        for (item in self$results$items) item$setState(NULL)
    },
    .validate = function() {
        if (length(self$options$vars) < 2) jmvcore::reject("Choose at least two variables.")
    }
))
''')
    write(m, 'jamovi/i18n/catalog.pot', 'msgid "Best cutoff"\nmsgstr ""\n\nmsgid "Best cut-point"\nmsgstr ""\n\n'
          'msgid "Youden index"\nmsgstr ""\n\nmsgid "Youden\'s index"\nmsgstr ""\n')
    write(m, 'jamovi/i18n/tr.po', 'msgid "{analyzed} of {total} cases"\nmsgstr "{total} olgudan {analysed}"\n\n'
          'msgid "{a} data {b}"\nmsgstr "{b} verisi"\n')      # leaving a name out can be deliberate
    sys.argv = ['release_gate.py', '--root', m]
    spec = importlib.util.spec_from_file_location('release_gate', GATE)
    rg = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(rg)
    for check, said, where in (
            (rg.check_option_rows_in_run, 'one row per selected variable', 'bad (tab)'),
            (rg.check_untitled_tables, 'Table without a title', 'bad (tab)'),
            (rg.check_generic_error_text, 'does not name the problem', 'bad (1)'),
            (rg.check_answer_without_table, 'only as text', 'textonly'),
            (rg.check_i18n_po_formats, '1 translations do not keep', '{analyzed} of {total}'),
            (rg.check_cleared_before_validation, 'before the last validation', 'bad'),
            (rg.check_boxed_status, 'styled <div>', 'bad::.run')):
        rg.WARN.clear(); rg.FAIL.clear()
        check()
        text = '\n'.join(rg.FAIL + rg.WARN)
        assert said in text and where in text and 'good' not in text, (check.__name__, text)
    rg.WARN.clear()
    rg.check_term_variants()
    assert len(rg.WARN) == 2 and '1 strings spell "cutoff"' in rg.WARN[0], rg.WARN
print('round-11 meddecide checks: ok')

# 2026-12-31: a clearing followed by a refusal, in the shapes the first version of the check missed.
with tempfile.TemporaryDirectory() as m:
    write(m, 'jamovi/0000.yaml', 'name: fake\n')
    helpers = """
    .prepare = function() {
        if (nrow(self$data) == 0) jmvcore::reject("Data contains no rows")
    },
    .start = function() {
        .deleteTableRows(self$results$tab)
    },
    .methodGuide = function() {
        self$results$guide$setContent("")
    }"""
    for name, run in (
            ('badinline', 'self$results$text$setContent("<div></div>")\n        d <- private$.prepare()'),
            ('badhelper', 'private$.start()\n        d <- private$.prepare()'),
            ('baddirect', 'self$results$plot$setState(NULL)\n        if (nrow(self$data) == 0) jmvcore::reject("Data contains no rows")'),
            ('goodorder', 'd <- private$.prepare()\n        private$.start()'),
            ('goodreturn', 'if (is.null(self$options$x)) {\n            private$.start()\n            return()\n        }\n        d <- private$.prepare()'),
            ('goodagain', 'd <- private$.prepare()\n        private$.start()\n        d <- private$.prepare()'),
            ('goodguide', 'private$.methodGuide()\n        self$results$todo$setContent("")\n        d <- private$.prepare()'),
            ('goodwaived', 'private$.start()\n        # late-reject: .prepare has rows here\n        d <- private$.prepare()')):
        write(m, 'jamovi/%s.a.yaml' % name, 'name: %s\nmenuGroup: Fake\noptions: []\n' % name)
        write(m, 'R/%s.b.R' % name, '%sClass <- R6::R6Class("%sClass", private = list(\n    .run = function() {\n        %s\n    },%s\n))\n'
              % (name, name, run, helpers))
    sys.argv = ['release_gate.py', '--root', m]
    spec = importlib.util.spec_from_file_location('release_gate', GATE)
    rg = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(rg)
    rg.check_cleared_before_validation()
    assert len(rg.FAIL) == 1 and rg.FAIL[0].startswith('3 shipped') and \
        rg.FAIL[0].endswith(': baddirect, badhelper, badinline'), rg.FAIL
print('results emptied before validation: ok')

# library-audit 2026-12-29 OncoPath: the same, for the classes of that round.
with tempfile.TemporaryDirectory() as m:
    subprocess.run(['git', 'init', '-q', m], check=True)
    write(m, 'jamovi/0000.yaml', 'name: fake\n')
    write(m, 'docs/audit/REVIEW.md', 'x')
    subprocess.run(['git', '-C', m, 'add', 'docs/audit/REVIEW.md'], check=True)
    write(m, 'jamovi/bad.a.yaml', """name: bad
menuGroup: Fake
options:
  - name: pair1
    title: First reader column name
    type: String
""")
    write(m, 'jamovi/good.a.yaml', """name: good
menuGroup: Fake
options:
  - name: pair1
    title: First reader
    type: Variable
  - name: newvar
    title: New variable name
    type: String
  - name: xlab
    title: X-axis label
    type: String
    description: If empty, uses variable name.
""")
    write(m, 'jamovi/bad.r.yaml', """items:
  - name: styleTable
    title: Style Group Summary
    type: Table
    columns:
      - {name: agree, title: Agreement %, type: number}
      - {name: kappa, title: Kappa, type: number, format: 'dp:3'}
      - {name: pct, title: Share, type: text}
      - {name: share, title: Missing Percentage, type: number}
  - name: styleTable2
    title: Style Groups Summary
    type: Table
    columns: []
""".replace("{name: kappa, title: Kappa, type: number, format: 'dp:3'}", "name: kappa\n        type: number\n        format: dp:3"))
    write(m, 'jamovi/good.r.yaml', """items:
  - name: tab
    title: Agreement
    type: Table
    columns:
      - name: agree
        title: Agreement %
        type: number
        format: pc
      - name: low
        title: 95% CI lower
        type: number
        format: zto,pvalue
      - name: n
        title: n (%)
        type: text
  - name: plot
    title: Agreement
    type: Image
""")
    write(m, 'jamovi/bad.u.yaml', "children:\n  - type: CollapseBox\n    label: 'Step 1: Readers'\n")
    write(m, 'jamovi/good.u.yaml', "children:\n  - type: CollapseBox\n    label: Readers | cases\n")
    write(m, 'R/bad.b.R', '''badClass <- R6::R6Class("badClass", private = list(
    .fill = function() {
        tab$setRow(rowKey = 1, values = list(pct = sprintf("%.1f%%", 100 * x)))
        cell <- paste(colnames(cross), cross[i, ], sep = ": ", collapse = ", ")
    },
    .states = function() {
        state <- list(data = private$.data_matrix, raters = private$.names)
        for (name in private$.plots()) {
            self$results[[name]]$setState(state)
        }
    }
))
''')
    write(m, 'R/good.b.R', '''goodClass <- R6::R6Class("goodClass", private = list(
    .fill = function() {
        tab$setRow(rowKey = 1, values = list(n = sprintf("%d (%.1f%%)", k, 100 * x), agree = x))
        text <- paste(names(cross), collapse = ", ")
    },
    .states = function() {
        state <- list(prevalence = 0.1, raters = private$.names)
        self$results$a$setState(state)
        self$results$b$setState(state)
        self$results$c$setState(state)
        for (name in private$.plots()) {
            self$results[[name]]$setState(states[[name]])
        }
    }
))
''')
    sys.argv = ['release_gate.py', '--root', m]
    spec = importlib.util.spec_from_file_location('release_gate', GATE)
    rg = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(rg)
    for check, said, where in (
            (rg.check_inert_formats, 'which jamovi ignores', 'dp:3'),
            (rg.check_percent_titles, 'store the proportion', 'bad::styleTable.agree'),
            (rg.check_percent_titles, 'store the proportion', 'bad::styleTable.share'),
            (rg.check_text_percentages, 'percentage as text', 'bad::.fill (pct)'),
            (rg.check_joined_counts, 'join a row of counts', 'bad::.fill'),
            (rg.check_shared_plot_state, 'saved once per plot', 'bad::.states (state)'),
            (rg.check_typed_columns, 'ask for a column name', 'bad::pair1'),
            (rg.check_twin_titles, 'apart from a plural', 'bad (styleTable, styleTable2)'),
            (rg.check_panel_text, 'number a step', 'Step 1'),
            (rg.check_artifacts, 'tracked under docs/', 'docs/audit/REVIEW.md')):
        rg.WARN.clear(); rg.FAIL.clear()
        check()
        text = '\n'.join(rg.FAIL + rg.WARN)
        assert said in text and where in text and 'good' not in text, (check.__name__, text)
print('round-12 OncoPath checks: ok')

# 2026-12-29 jjstatsplot: `bad` breaks each rule once, `good` does the same job correctly.
with tempfile.TemporaryDirectory() as m:
    subprocess.run(['git', 'init', '-q', m], check=True)
    write(m, 'DESCRIPTION', 'Package: fake\n')
    for name in ('bad', 'good'):
        is_bad = name == 'bad'
        write(m, 'jamovi/%s.a.yaml' % name, '''
name: %s
menuGroup: Fake
options:
  - {name: pairs, title: Pairs, type: List, options: [%s]}
  - {name: alpha, title: Hull transparency, type: Number}
  - {name: size, title: Point size, type: Number}
''' % (name, '{title: everything, name: everything}, {title: "--- Prism ---", name: separator_prism}' if is_bad
            else '{title: All pairs, name: everything}, {title: jamovi, name: jamovi}'))
        write(m, 'jamovi/%s.u.yaml' % name, '''
children:
  - type: Label
    label: %s
    children:
      - {type: TextBox, name: alpha}
%s''' % (('Hull Transparency', '') if is_bad else ('Hull', '      - {type: TextBox, name: size}\n'
      '  - type: Label\n    label: Transparency is applied to the hull.\n    children:\n      - {type: TextBox, name: alpha}\n')))
        write(m, 'jamovi/%s.r.yaml' % name, '''
items:
  - {name: plot, title: Plot, type: Image}
  %s
  - name: stats
    title: Statistics
    type: Table
    columns:
      - {name: mean, title: Mean, type: number%s}
      - {name: lower, title: Lower, type: number%s}
      - {name: auc, title: AUC, type: number, format: zto}
      - {name: aucLower, title: Lower, type: number, format: zto}
''' % (('# no declaration' if is_bad else '# zto-bounded: stats.mean a mean of proportions',) + (', format: zto', ', format: zto' if is_bad else '')))
        write(m, 'R/%s.b.R' % name, '''
%sClass <- R6::R6Class("%sClass", private = list(
    .init = function() {
        %s
    },
    .run = function() {
        stats <- self$results$stats
        %s
        .renderNativeNotices(self, private$.notes)
    },
    .outliers = function(d) {
        %s
    }%s
))
''' % ((name, name, 'NULL', '''self$results$plot$setVisible(FALSE)
        for (g in levels(d$group)) {
            stats$addRow(rowKey = g, values = list(mean = 1))
        }''', '''items <- paste0("<li><strong>", htmltools::htmlEscape(g), ":</strong> ", n, "</li>")
        paste0("<div style='background-color: rgba(255, 202, 33, 0.23);'><ul>", items, "</ul></div>")''',
            ',\n    .long = function() {\n' + '        x <- 1\n' * 360 + '    }') if is_bad else
           (name, name, '.layoutRows(self$results$stats, private$.levels(), private$.levels())', '''for (g in levels(d$group)) {
            stats$setRow(rowKey = g, values = list(mean = 1))
        }''', 'paste0("<p>", .("Outliers are points beyond the whiskers."), "</p>")', '')))
    for k in range(5):     # five analyses that share a checkbox, one of which calls it something else
        write(m, 'jamovi/s%d.a.yaml' % k, 'name: s%d\nmenuGroup: Fake\noptions:\n  - {name: originaltheme, title: %s, type: Bool}\n'
              % (k, 'Original ggstatsplot theme' if k == 4 else 'ggstatsplot theme'))
    sys.argv = ['release_gate.py', '--root', m]
    spec = importlib.util.spec_from_file_location('release_gate', GATE)
    rg = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(rg)
    for check, where in ((rg.check_hidden_plots, 'bad (plot)'), (rg.check_raw_choices, 'bad.pairs (everything)'),
                         (rg.check_divider_choices, 'bad.pairs "--- Prism ---"'), (rg.check_label_repeats_control, 'bad (1)'),
                         (rg.check_zto_unbounded, 'bad::stats.mean, bad::stats.lower'), (rg.check_html_number_lists, 'bad::.outliers (1)'),
                         (rg.check_level_rows_in_run, 'bad (stats)'), (rg.check_warning_boxes, 'bad::.outliers (1)'),
                         (rg.check_shared_option_titles, 'originaltheme ('), (rg.check_method_length, 'bad::.long (')):
        rg.WARN.clear(); rg.FAIL.clear()
        check()
        text = '\n'.join(rg.FAIL + rg.WARN)
        assert where in text and 'good' not in text and text.startswith('1 shipped' if check is not rg.check_zto_unbounded else '2 shipped'), (check.__name__, text)
print('round-13 jjstatsplot checks: ok')
