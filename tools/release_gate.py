#!/usr/bin/env python3
"""Release-readiness gate for the jamovi module.

Every check corresponds to something the jamovi library reviewer verifies (see
vignettes/jamovi_library_review_guide.md section 1). Exit status is non-zero if
any BLOCKING check fails.
"""
import os, re, sys, glob, json, subprocess, functools
import yaml

# --root <dir> runs every check against another module tree, e.g. a generated submodule
# (the library-audit skill verifies a fix in the sibling repo the reviewer audits).
ROOT = (os.path.abspath(sys.argv[sys.argv.index('--root') + 1]) if '--root' in sys.argv
        else os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
UMBRELLA = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
os.chdir(ROOT)
# with --root every list is printed in full, so it can be compared name by name with a report
FULL = '--root' in sys.argv


def cap(xs, n=10):
    return xs if FULL else xs[:n]


FAIL, WARN = [], []
# Per-check count of hits in analyses that do NOT ship (menuGroup suffixed D/P/T). A shipped hit
# fails the gate; an unshipped one is promotion debt, and tools/promotion_screen.py reads these
# counts (--json) so an analysis carrying them scores lower as a promotion candidate.
UNSHIPPED = {}


def load(p):
    try:
        return yaml.safe_load(open(p, encoding='utf-8'))
    except Exception as e:
        FAIL.append('YAML will not parse: %s (%s)' % (p, e))
        return None


def check_versions():
    desc = open('DESCRIPTION', encoding='utf-8').read()
    dv = re.search(r'^Version:\s*(\S+)', desc, re.M).group(1)
    zz = load('jamovi/0000.yaml') or {}
    zv = str(zz.get('version', ''))
    cite = open('CITATION.cff', encoding='utf-8').read() if os.path.exists('CITATION.cff') else ''
    cv = (re.search(r'^version:\s*"?([^"\n]+)"?', cite, re.M) or [None, ''])[1].strip()
    if dv != zv:
        FAIL.append('version mismatch: DESCRIPTION %s vs 0000.yaml %s' % (dv, zv))
    if cv and cv != dv:
        FAIL.append('version mismatch: DESCRIPTION %s vs CITATION.cff %s' % (dv, cv))
    if dv.startswith('0.'):
        FAIL.append('version %s is still pre-1.0' % dv)
    print('  version %s consistent across DESCRIPTION / 0000.yaml / CITATION.cff' % dv)


def check_news():
    """.github/workflows/release.yaml extracts the GitHub release body from the first NEWS.md
    heading matching `(^|[^0-9.])<version>([^0-9.]|$)`, and falls back to the one-line placeholder
    "Release <v>." on a miss - so `1.0.82.02` does not serve `1.0.83` (2026-09-22 OncoPath [LOW];
    14 of the 16 workflow-era releases shipped with that placeholder).

    Judge only versions the workflow would actually publish. Its cascade keys on DESCRIPTION
    Version:: three components -> release; three with a multi-digit last part -> pre-release;
    four or more -> no release at all. _updateModules.R rewrites Version: in DESCRIPTION,
    CITATION.cff, 0000.yaml and every .a.yaml on every regeneration and never touches NEWS.md,
    so most of the time the version on disk is a four-component dev build that publishes nothing.
    Warning about those was the old bug here: it put all five modules permanently in the red and
    the one module that was really about to ship a placeholder was invisible among them.

    Write the heading BEFORE the version bump: the workflow skips any version whose tag already
    exists, so a release cannot be re-cut once it has gone out with the placeholder."""
    if not os.path.exists('NEWS.md'):
        return
    dv = re.search(r'^Version:\s*(\S+)', open('DESCRIPTION', encoding='utf-8').read(), re.M).group(1)
    parts = dv.split('.')
    # The newest heading names what users read as "the current release"; a four-component one names a
    # dev build the workflow never publishes (2026-09-22 and 2026-10-23 OncoPath [LOW]). Older
    # four-component headings are history - every module has them - so only the newest is judged.
    newest = re.search(r'^#+ .*?\b(\d+(?:\.\d+)+)\b', open('NEWS.md', encoding='utf-8').read(), re.M)
    if newest and newest.group(1).count('.') >= 3:
        WARN.append('newest NEWS.md heading is %s, a four-component dev build the release workflow never '
                    'publishes; changelog headings name the three-component versions in DESCRIPTION'
                    % newest.group(1))
    if len(parts) != 3 or not all(x.isdigit() for x in parts):
        print('  NEWS.md: %s is a %d-part dev build - the release workflow publishes nothing' % (dv, len(parts)))
        return
    heads = re.findall(r'^#+ +(.*)$', open('NEWS.md', encoding='utf-8').read(), re.M)
    covered = any(re.search(r'(^|[^0-9.])%s([^0-9.]|$)' % re.escape(dv), h) for h in heads)
    kind = 'pre-release' if len(parts[2]) > 1 else 'release'
    if not covered:
        WARN.append('NEWS.md has no heading the release workflow can match for %s, so the %s would be '
                    'published with the placeholder body "Release %s." (newest heading: %s). Add the '
                    'heading before the version bump - the tag guard makes a release un-retryable.'
                    % (dv, kind, dv, next((h for h in heads if re.search(r'\d+\.\d+', h)), 'none')))
    print('  NEWS.md: %s (%s) %s' % (dv, kind, 'has a heading' if covered else 'has NO heading'))


def _description_license(path):
    with open(path, encoding='utf-8', errors='replace') as description:
        match = re.search(r'^License:[ \t]*(.*(?:\n[ \t]+.*)*)', description.read(), re.M)
    return ' '.join(match.group(1).split()) if match else ''


_OSL3_NAME = re.compile(r'OSL-3\.0|Open Software License (?:v\.?\s*|version\s+)?3\.0(?: \(OSL-3\.0\))?', re.I)


def _has_osl3_alternative(license_field, description_path):
    # R DESCRIPTION uses | for alternative licenses and + file for additional terms.
    for option in license_field.split('|'):
        option = option.strip()
        if _OSL3_NAME.fullmatch(option):
            return True
        reference = re.fullmatch(r'file (LICEN[CS]E)', option)
        if reference is None:
            continue
        path = os.path.join(os.path.dirname(description_path), reference.group(1))
        try:
            with open(path, encoding='utf-8-sig', errors='replace') as license_file:
                heading = next((line.strip() for line in license_file if line.strip()), '')
        except OSError:
            continue
        if _OSL3_NAME.fullmatch(heading):
            return True
    return False


def check_license():
    lic = _description_license('DESCRIPTION')
    osl3 = _has_osl3_alternative(lic, 'DESCRIPTION')
    if not lic:
        FAIL.append('DESCRIPTION lacks a License field')
    elif 'AGPL' in lic and not osl3:
        FAIL.append('License is %r - the jamovi library does not accept AGPL-3 (dev.jamovi.org '
                    'Distributing Modules, Step 1)' % lic)
    elif 'GPL' not in lic and not osl3:
        WARN.append('License is %r - the reviewer expects an OSI-approved licence' % lic)
    # Inspect the installed dependencies as well as the module's own metadata.
    # pander, for example, declares AGPL-3 | file LICENSE and ships OSL-3.0 as a choice.
    builds = sorted(glob.glob('build/R*'), key=os.path.getmtime)
    unresolved_agpl = []
    osl3_packages = []
    for p in glob.glob(os.path.join(builds[-1], '*', 'DESCRIPTION')) if builds else []:
        dependency_license = _description_license(p)
        if 'AGPL' in dependency_license:
            name = os.path.basename(os.path.dirname(p))
            if _has_osl3_alternative(dependency_license, p):
                osl3_packages.append(name)
            else:
                unresolved_agpl.append(name)
    if unresolved_agpl:
        WARN.append('%s ships package(s) with unresolved AGPL declarations: %s. The library does not '
                    'accept AGPL-3. Check the packaged license options.'
                    % (builds[-1], ', '.join(sorted(unresolved_agpl))))
    print('  license: %s; unresolved AGPL declarations in newest build/: %s'
          % (lic, len(unresolved_agpl) if builds else 'no build/'))
    if osl3:
        print('  module license option for submission: OSL-3.0')
    if osl3_packages:
        print('  OSL-3.0 alternatives in newest build/: %s' % ', '.join(sorted(osl3_packages)))


def check_refs():
    refs = load('jamovi/00refs.yaml') or {}
    defined = set(refs.get('refs', refs).keys()) if isinstance(refs, dict) else set()
    used = set()

    def walk(node):
        # parsed, not matched: a regex over `refs:` lists never saw the scalar form (`refs: tableone`),
        # so a dangling scalar key passed (2026-12-17; 30 shipped scalars, 0 dangling)
        if isinstance(node, dict):
            r = node.get('refs')
            used.update([r] if isinstance(r, str) else map(str, r) if isinstance(r, list) else [])
            for v in node.values():
                walk(v)
        elif isinstance(node, list):
            for v in node:
                walk(v)
    for p in glob.glob('jamovi/*.a.yaml') + glob.glob('jamovi/*.r.yaml'):
        walk(_safe_yaml(p))
    dangling = sorted(used - defined)
    if dangling:
        FAIL.append('refs: keys with no entry in 00refs.yaml: %s' % ', '.join(cap(dangling, 12)))
    body = refs.get('refs', refs) if isinstance(refs, dict) else {}
    nourl = [k for k, v in body.items() if isinstance(v, dict) and not v.get('url')]
    if nourl:
        # Blocking since 2026-12-06 (library-audit 2026-09-16 ClinicoPathDescriptives [LOW]): the shipped
        # count reached 0 in all five modules and the umbrella; a citation without a url can't be clicked.
        FAIL.append('%d citation entries have no url: %s' % (len(nourl), ', '.join(cap(sorted(nourl)))))
    incomplete = []
    for k, v in sorted(body.items()):
        if not isinstance(v, dict):
            continue
        miss = [f for f in ('author', 'year', 'title') if not str(v.get(f) or '').strip()]
        if miss:
            incomplete.append('%s (%s)' % (k, '/'.join(miss)))
    if incomplete:
        FAIL.append('%d citation entries are missing author, year or title in 00refs.yaml: %s'
                    % (len(incomplete), ', '.join(cap(incomplete))))
    # jmvcore's Analysis$asProtoBuf() writes these fields to protobuf strings without paste(), so an
    # unquoted `pages: 355` makes every analysis that cites the entry show nothing in jamovi.
    unquoted = ['%s (%s)' % (k, f) for k, v in sorted(body.items()) if isinstance(v, dict)
                for f in ('type', 'author', 'title', 'publisher', 'url', 'pages')
                if f in v and not isinstance(v[f], str)]
    if unquoted:
        FAIL.append('%d citation fields in 00refs.yaml are not quoted strings; an analysis citing them cannot '
                    'be displayed in jamovi: %s' % (len(unquoted), ', '.join(cap(unquoted))))
    print('  citations: %d defined, %d cited, %d dangling, %d incomplete'
          % (len(defined), len(used), len(dangling), len(incomplete)))


def _walk(node, out):
    """Collect every clearWith list anywhere in a results tree."""
    if isinstance(node, dict):
        cw = node.get('clearWith')
        if isinstance(cw, list):
            out.extend(x for x in cw if isinstance(x, str))
        for v in node.values():
            _walk(v, out)
    elif isinstance(node, list):
        for v in node:
            _walk(v, out)


def check_clearwith():
    """Walk the PARSED yaml. A regex here previously ran on past the clearWith
    block and swallowed the following `refs:` list, reporting package names like
    `ggplot2` and `rms` as dangling options."""
    bad = []
    for p in glob.glob('jamovi/*.r.yaml'):
        name = os.path.basename(p)[:-7]
        a = load('jamovi/%s.a.yaml' % name)
        r = load(p)
        if not a or not r:
            continue
        opts = {o['name'] for o in (a.get('options') or []) if isinstance(o, dict) and 'name' in o}
        entries = []
        _walk(r, entries)
        for e in entries:
            base = e.split(':')[0].strip()
            if base and base not in opts:
                bad.append('%s :: %s' % (name, e))
    if bad:
        FAIL.append('%d clearWith entries do not resolve to an option: %s'
                    % (len(bad), '; '.join(cap(sorted(set(bad))))))
    print('  clearWith: %d dangling entries' % len(bad))


def check_renderfun():
    """A renderFun may be defined in the analysis .b.R or in any shared R file,
    so search the whole R/ tree before calling one unresolved."""
    alltext = ''
    for f in glob.glob('R/*.R'):
        alltext += open(f, encoding='utf-8', errors='replace').read()
    defined = set(re.findall(r'(\.[A-Za-z_][\w.]*)\s*=\s*function', alltext))
    bad = []
    for p in glob.glob('jamovi/*.r.yaml'):
        name = os.path.basename(p)[:-7]
        for fn in re.findall(r'^\s*renderFun:\s*(\.[\w.]+)', open(p, encoding='utf-8').read(), re.M):
            if fn not in defined:
                bad.append('%s :: %s' % (name, fn))
    if bad:
        FAIL.append('%d renderFun values resolve to no method anywhere in R/: %s'
                    % (len(bad), '; '.join(cap(bad))))
    print('  renderFun: %d unresolved' % len(bad))


def check_artifacts():
    # tracked + untracked-but-not-ignored: a gitignored local .jmo/.tar.gz is not shipped
    files = subprocess.run(['git', 'ls-files', '-co', '--exclude-standard'],
                           capture_output=True, text=True).stdout.split('\n')
    arts = [f for f in files if f.endswith(('.tar.gz', '.jmo')) or f.startswith(('build/', 'dist/'))]
    if arts:
        FAIL.append('committed build artifacts: %s' % ', '.join(cap(sorted(set(arts)), 6)))
    # testthat writes _problems/ and testthat-problems.rds only when tests FAIL, so a tracked copy
    # means the commit shipped a red suite; settings.local.json holds a personal absolute path.
    # Tracked files stay tracked after a .gitignore entry: `git rm --cached` (2026-10-23 OncoPath [LOW]).
    tracked = set(subprocess.run(['git', 'ls-files'], capture_output=True, text=True).stdout.split('\n')) - \
        set(subprocess.run(['git', 'ls-files', '--deleted'], capture_output=True, text=True).stdout.split('\n'))
    scratch = [f for f in sorted(tracked) if '/_problems/' in f or f.endswith('testthat-problems.rds')
               or f in ('.claude/settings.local.json', '.Rhistory', '.RData')]
    # FAIL since 2026-10-24: untracked in all six repositories
    if scratch:
        FAIL.append('%d tracked local scratch file(s) - failing-test output or personal config; '
                    'git rm --cached and .gitignore them: %s' % (len(scratch), ', '.join(cap(scratch, 6))))
    # docs/ is the built website, so an internal review in it can end up public, with local paths and
    # security notes about old code. A .gitignore entry does not untrack it (2026-12-29 OncoPath [LOW]).
    reviews = [f for f in sorted(tracked) if f.startswith('docs/audit/')]
    if reviews:
        WARN.append('%d internal review file(s) tracked under docs/, which is published - git rm --cached them: %s'
                    % (len(reviews), ', '.join(cap(reviews, 3)[:6])))
    print('  build artifacts committed: %d; tracked scratch: %d; tracked reviews in docs/: %d'
          % (len(set(arts)), len(scratch), len(reviews)))


def check_tame():
    missing = [os.path.basename(p) for p in glob.glob('jamovi/*.u.yaml')
               if 'compilerMode: tame' not in open(p, encoding='utf-8').read()]
    if missing:
        WARN.append('%d .u.yaml files without compilerMode: tame (e.g. %s)'
                    % (len(missing), ', '.join(cap(missing, 5))))
    print('  compilerMode: tame missing on %d of %d .u.yaml' % (len(missing), len(glob.glob('jamovi/*.u.yaml'))))


def check_visible_bang():
    # jmvcore Options$eval evaluates only `^\([\$A-Za-z].*\)$`; anything else - `(!x)`, `((a || b) && c)`,
    # `( x)` - is returned as a non-empty string, i.e. TRUE, so the item is always visible.
    hits = []
    for p in glob.glob('jamovi/*.r.yaml'):
        for i, l in enumerate(open(p, encoding='utf-8'), 1):
            if re.match(r'^\s*visible:\s*\((?![$A-Za-z])', l):
                hits.append('%s:%d' % (os.path.basename(p), i))
    if hits:
        WARN.append('%d `visible:` expressions not starting `(name` or `($` - jmvcore cannot route '
                    'these, so the item is ALWAYS VISIBLE: %s' % (len(hits), ', '.join(cap(hits, 8))))
    print('  visible: (!x) / ((x)) silent-always-visible: %d' % len(hits))


def check_entities():
    structural = {'&lt;', '&gt;', '&amp;', '&quot;', '&apos;'}
    hits = []
    for p in glob.glob('R/*.R'):
        for i, l in enumerate(open(p, encoding='utf-8', errors='replace'), 1):
            if re.search(r'gsub\(\s*["\']&[a-zA-Z]+;', l):
                continue
            for e in set(re.findall(r'&[a-zA-Z][a-zA-Z0-9]{1,12};', l)) - structural:
                hits.append('%s:%d %s' % (os.path.basename(p), i, e))
    if hits:
        FAIL.append('%d non-structural HTML entities: %s' % (len(hits), ', '.join(cap(hits, 8))))
    print('  non-structural HTML entities: %d' % len(hits))


def _dicts(node):
    if isinstance(node, dict):
        yield node
        for v in node.values():
            yield from _dicts(v)
    elif isinstance(node, list):
        for v in node:
            yield from _dicts(v)


def _images(node, name=None):
    """(Image dict, display name) for every Image in a results tree; an Array template is named
    after its Array."""
    if isinstance(node, dict):
        name = node.get('name') or name
        if node.get('type') == 'Image':
            yield node, name
        for v in node.values():
            yield from _images(v, name)
    elif isinstance(node, list):
        for v in node:
            yield from _images(v, name)


def _safe_yaml(p):
    try:
        return yaml.safe_load(open(p, encoding='utf-8'))
    except Exception:
        return None


@functools.lru_cache(maxsize=None)
def _shipped(name):
    """Production menuGroups carry no D (draft), P (pending) or T (JamoviTest) suffix."""
    a = _safe_yaml('jamovi/%s.a.yaml' % name) or {}
    return not re.search(r'[DPT]$', str(a.get('menuGroup', 'D')))


# Optional leading comma handles comma-first R6 private lists (`, .plot2 = function(` in
# 2026-09-16 jjstatsplot jjpiestats.b.R and multisurvival.b.R); without it those methods were skipped.
_METHOD = re.compile(r'^\s*,?\s*(\.[A-Za-z_][\w.]*)\s*=\s*function\s*\(', re.M)
_DATA = re.compile(r'self\$data\b|self\$readDataset|private\$\.data\b')
_CALL = re.compile(r'private\$(\.[A-Za-z_][\w.]*)\s*\(')
# `if (private$.restored_plot) return(private$.plot_reference)` as a helper's first statement: once
# the renderer has called the method that sets that flag TRUE (pathagreement .restorePlotState), the
# helper answers from state and its self$data lines never run on the render path (OncoPath, 2026-11-27).
_RESTORE_GUARD = re.compile(r'^[^{]*\{\s*if\s*\(\s*private\$(\.[A-Za-z_][\w.]*)\b.*?\)\s*return\s*\(')
_SETS_TRUE = re.compile(r'private\$(\.[A-Za-z_][\w.]*)\s*<-\s*TRUE\b')


def check_requires_data():
    """jmvcore nulls private$.data once .run() returns and re-reads the dataset for a
    redraw or export only when the Image declares requiresData: true (library review
    guide section 15). Trace each renderFun through the private$ helpers it calls.
    ponytail: method bodies are split at method headers with comments stripped - a
    heuristic, but it reproduces the 2026-09-15 jsurvival report exactly."""
    missing, surplus = [], []
    for p in glob.glob('jamovi/*.r.yaml'):
        name = os.path.basename(p)[:-7]
        b = 'R/%s.b.R' % name
        r = _safe_yaml(p)
        if not os.path.exists(b) or not r:
            continue
        src = re.sub(r'#[^\n]*', '', open(b, encoding='utf-8', errors='replace').read())
        heads = list(_METHOD.finditer(src))
        body = {h.group(1): src[h.end(): heads[i + 1].start() if i + 1 < len(heads) else len(src)]
                for i, h in enumerate(heads)}
        for d, iname in _images(r):
            if not d.get('renderFun'):
                continue
            rf = d['renderFun']
            restored = {flag for c in _CALL.findall(body.get(rf, '')) for flag in _SETS_TRUE.findall(body.get(c, ''))}
            seen, todo, touches = set(), [rf], False
            while todo and not touches:
                f = todo.pop()
                if f in seen or f not in body:
                    continue
                seen.add(f)
                g = _RESTORE_GUARD.match(body[f]) if f != rf else None
                if g and g.group(1) in restored:
                    continue
                touches = bool(_DATA.search(body[f]))
                todo.extend(_CALL.findall(body[f]))
            if touches != (d.get('requiresData') is True):
                (missing if touches else surplus).append((name, '%s:%s' % (name, iname)))
    ship_missing = sorted(x for n, x in missing if _shipped(n))
    ship_surplus = sorted(x for n, x in surplus if _shipped(n))
    if ship_missing:
        FAIL.append('%d shipped Image(s) reach self$data without requiresData: true - the plot '
                    'errors on resize / .omv reopen / export: %s' % (len(ship_missing), ', '.join(ship_missing)))
    # Blocking since 2026-12-06: 0 shipped in all five siblings once the 2026-09-16
    # ClinicoPathDescriptives [LOW] (benford, venn) was closed - a red WARN nobody acts on is ignored.
    if ship_surplus:
        FAIL.append('%d shipped Image(s) declare requiresData: true but draw only from image$state '
                    '(dataset re-read for nothing): %s' % (len(ship_surplus), ', '.join(cap(ship_surplus))))
    print('  requiresData: %d missing (%d shipped), %d surplus (%d shipped)'
          % (len(missing), len(ship_missing), len(surplus), len(ship_surplus)))


_ASSIGN_PRIVATE = re.compile(r'private\$(\.[A-Za-z_][\w.]*)\s*(?:\[\[[^\]]*\]\]|\$\w+)?\s*(?:<-|=(?!=))')
_READ_PRIVATE = re.compile(r'private\$(\.[A-Za-z_][\w.]*)\b(?!\s*\()')


def check_render_private_state():
    """Export and .omv reopen rebuild the analysis and call the renderer WITHOUT .run(), so a
    private$ field only .run() fills is NULL there (2026-09-16 meddecide [HIGH]: psychopdaROC
    forest plot exported blank; [MEDIUM]: ROC overlays vanished; jjstatsplot [HIGH]). Traces each
    renderFun through its private$ helpers. Not flagged: fields whose only writer is .init(), private[["..."]] <- restore helpers,
    fields null-checked on a path that reads state (or, on a requiresData: true image, any null-checked
    cache - a miss recomputes from self$data), and fields named in a `# render-state: <field>`
    comment inside the traced code (a traced, deliberate fallback). ponytail: text heuristic; prove a
    hit on the engine path (.createImage on a fresh analysis), guide section 15."""
    hits = []
    for p in glob.glob('jamovi/*.r.yaml'):
        name = os.path.basename(p)[:-7]
        b = 'R/%s.b.R' % name
        r = _safe_yaml(p)
        if not os.path.exists(b) or not r:
            continue
        raw = open(b, encoding='utf-8', errors='replace').read()
        src = re.sub(r'#[^\n]*', '', raw)
        heads = list(_METHOD.finditer(src))
        body = {h.group(1): src[h.end(): heads[i + 1].start() if i + 1 < len(heads) else len(src)]
                for i, h in enumerate(heads)}
        rheads = list(_METHOD.finditer(raw))
        raw_body = {h.group(1): raw[h.end(): rheads[i + 1].start() if i + 1 < len(rheads) else len(raw)]
                    for i, h in enumerate(rheads)}
        init_set = set(_ASSIGN_PRIVATE.findall(body.get('.init', '')))
        for d, iname in _images(r):
            if not d.get('renderFun'):
                continue
            seen, todo = [], [d['renderFun']]
            while todo:
                f = todo.pop()
                if f in seen or f not in body:
                    continue
                seen.append(f)
                todo.extend(_CALL.findall(body[f]))
            traced = ''.join(body[f] for f in seen)
            others = ''.join(v for k, v in body.items() if k not in seen and k != '.init')
            run_set = set(_ASSIGN_PRIVATE.findall(others))
            ok = set(_ASSIGN_PRIVATE.findall(traced)) | (init_set - run_set)   # .init() the only writer
            if re.search(r'private\[\[', traced):
                ok |= set(re.findall(r'["\'](\.[A-Za-z_][\w.]*)["\']', traced))
            reads = set(_READ_PRIVATE.findall(traced)) - set(body)
            if d.get('requiresData') is True or re.search(r'image\$state|\bstate\$|\bst\$', traced):
                ok |= {f for f in reads if re.search(r'is\.null\(\s*private\$' + re.escape(f) + r'\b', traced)}
                # A read that sits in the SAME boolean expression as a state read is a fallback,
                # not a dependency: on the export path state answers and the NULL field is never
                # reached. R/survival.b.R:582 is the house example --
                #   isTRUE(state$has_competing) || isTRUE(private$.eventRecode$has_competing)
                # Distinct from a bare `if (!isTRUE(private$.inputsValid)) return()` (jjdotchart),
                # where the private field is the SOLE gate and export renders blank.
                ok |= {f for f in reads
                       if re.search(r'(?:image\$state|\bstate\$)[^\n]{0,120}(?:\|\||&&)\s*\n?[^\n]{0,80}'
                                    r'private\$' + re.escape(f) + r'\b', traced)
                       or re.search(r'private\$' + re.escape(f) +
                                    r'\b[^\n]{0,120}(?:\|\||&&)\s*\n?[^\n]{0,80}(?:image\$state|\bstate\$)', traced)
}
            ok |= set(re.findall(r'#\s*render-state:\s*(\.[A-Za-z_][\w.]*)', ''.join(raw_body.get(f, '') for f in seen)))
            bad = sorted((reads & run_set) - ok)
            if bad:
                hits.append((name, '%s:%s (%s)' % (name, iname, ', '.join(bad))))
    ship = sorted(x for n, x in hits if _shipped(n))
    if ship:
        FAIL.append('%d shipped Image(s) draw from private$ fields only .run() fills - blank or incomplete on '
                    'export / .omv reopen: %s' % (len(ship), '; '.join(cap(ship))))
    UNSHIPPED['render_private_state'] = len(hits) - len(ship)
    print('  renderer private$ state: %d images (%d shipped)' % (len(hits), len(ship)))


# enclosing scope = an R6 method (`.name = function`) or a top-level function; inline handlers such as
# `error = function(e)` stay inside their method
_FUNC_HEAD = re.compile(r'^(?:\s*(\.[A-Za-z_][\w.]*)\s*=|([A-Za-z.][\w.]*)\s*<-)\s*function\s*\(', re.M)
_STRING = re.compile(r'"(?:[^"\\\n]|\\.)*"|\'(?:[^\'\\\n]|\\.)*\'')


def check_bare_set_seed():
    """Every analysis in a jamovi session runs in one R process, so a bare set.seed() leaves a fixed
    random stream for whatever runs next (2026-09-16 meddecide [LOW]). Seed with
    withr::local_seed() / with_seed(); a function that saves and restores .Random.seed, or calls
    withr::local_preserve_seed(), is not flagged. Strings (generated R code) and comments are ignored."""
    hits = []
    for p in sorted(glob.glob('R/*.R')):
        if p.endswith('.h.R'):
            continue
        code, text = [], []          # code: strings blanked (same length); text: strings kept
        for line in open(p, encoding='utf-8', errors='replace'):
            masked = _STRING.sub(lambda m: m.group(0)[0] + ' ' * (len(m.group(0)) - 2) + m.group(0)[-1], line)
            cut = masked.find('#')
            code.append(masked if cut < 0 else masked[:cut] + '\n')
            text.append(line if cut < 0 else line[:cut] + '\n')
        code, text = ''.join(code), ''.join(text)
        heads = list(_FUNC_HEAD.finditer(code))
        for i, h in enumerate(heads):
            end = heads[i + 1].start() if i + 1 < len(heads) else len(code)
            if re.search(r'(?<![\w.$:])set\.seed\s*\(', code[h.end(): end]) and \
                    not re.search(r'\.Random\.seed|preserve_seed', text[h.end(): end]):
                hits.append((p, '%s::%s' % (os.path.basename(p), h.group(1) or h.group(2))))
    ship = [x for p, x in hits if _file_shipped(p)]
    if ship:
        WARN.append('%d shipped functions call set.seed() without restoring the RNG state (leaks into the '
                    'shared engine process; use withr::local_seed): %s' % (len(ship), ', '.join(cap(ship))))
    print('  bare set.seed(): %d functions (%d shipped)' % (len(hits), len(ship)))


_ATTACHED = {'base', 'stats', 'utils', 'graphics', 'grDevices', 'methods', 'datasets'}


def check_unused_imports():
    """A package in DESCRIPTION Imports that no R/ code uses still installs, with its whole dependency
    tree, for every user (2026-09-16 meddecide [LOW]: ggraph, igraph, glue, Matrix, htmlTable). Used =
    `pkg::`, a NAMESPACE importFrom() symbol that appears in the code, import(pkg), or a
    requireNamespace/library/loadNamespace of it. Comments never count; strings count for `pkg::`
    (formula text) but not for symbols (a `refs:` name is not a use - htmlTable). R/00jmv.R is skipped.
    The always-attached base packages are skipped: their bare calls cannot be told apart."""
    desc = open('DESCRIPTION', encoding='utf-8').read()
    m = re.search(r'^Imports:(.*?)(?=^\S)', desc + '\nEnd:', re.M | re.S)
    imports = [re.sub(r'\(.*', '', x).strip() for x in (m.group(1).split(',') if m else [])]
    imports = [x for x in imports if x and x not in _ATTACHED]
    ns = open('NAMESPACE', encoding='utf-8').read() if os.path.exists('NAMESPACE') else ''
    code, text = [], []          # code: strings blanked; text: strings kept
    for p in sorted(glob.glob('R/*.R')):
        if os.path.basename(p) == '00jmv.R':
            continue
        for line in open(p, encoding='utf-8', errors='replace'):
            masked = _STRING.sub(lambda s: s.group(0)[0] + ' ' * (len(s.group(0)) - 2) + s.group(0)[-1], line)
            cut = masked.find('#')
            code.append(masked if cut < 0 else masked[:cut] + '\n')
            text.append(line if cut < 0 else line[:cut] + '\n')
    code, text = ''.join(code), ''.join(text)
    unused = []
    for pkg in imports:
        q = re.escape(pkg)
        if re.search(r'(?<![\w.])%s:::?' % q, text) or \
                re.search(r'^import\(\s*"?%s"?\s*[,)]' % q, ns, re.M) or \
                re.search(r'(?:requireNamespace|loadNamespace|library|require)\s*\(\s*["\']?%s["\')\s,]' % q, text):
            continue
        syms = [s.strip('"\'` ') for s in re.findall(r'^importFrom\(\s*"?%s"?\s*,\s*(.+?)\)\s*$' % q, ns, re.M)]
        if any(re.search(r'(?<![\w.])%s(?![\w.])' % re.escape(s), code) if re.match(r'^[\w.]+$', s)
               else s in code for s in syms):
            continue
        unused.append(pkg)
    if unused:
        WARN.append('%d DESCRIPTION Imports used by no R/ code (every install pulls them in; drop them from '
                    'Imports and their tags from R/zzz_imports.R, prune_imports in the umbrella registry): %s'
                    % (len(unused), ', '.join(cap(unused))))
    print('  Imports: %d checked, %d unused' % (len(imports), len(unused)))


_SMALL_WORDS = {'a', 'an', 'and', 'as', 'at', 'by', 'for', 'from', 'in', 'of', 'on', 'or',
                'per', 'the', 'to', 'via', 'vs', 'with'}


def check_collapsebox_titlecase():
    """Group headings and variable boxes are Title Case; individual controls are sentence case
    (section 12; variable boxes added 2026-10-26, meddecide [LOW] labels)."""
    bad = []
    for p in glob.glob('jamovi/*.u.yaml'):
        name = os.path.basename(p)[:-7]
        for d in _dicts(_safe_yaml(p)):
            label = d.get('label')
            if d.get('type') not in ('CollapseBox', 'TargetLayoutBox') or not isinstance(label, str):
                continue
            # Strip parenthesised qualifiers such as "(optional)" when checking heading case;
            # R package names inside labels are flagged separately by check_label_notation().
            words = re.findall(r"[A-Za-z][A-Za-z'-]*", re.sub(r'\([^)]*\)', '', label))
            if any(w[0].islower() and (i == 0 or w.lower() not in _SMALL_WORDS)
                   for i, w in enumerate(words)):
                bad.append((name, '%s: %s' % (name, label)))
    ship = sorted(x for n, x in bad if _shipped(n))
    if ship:
        WARN.append('%d shipped headings or variable boxes not in Title Case: %s' % (len(ship), '; '.join(cap(ship))))
    print('  CollapseBox/variable-box Title Case: %d off-convention (%d shipped)' % (len(bad), len(ship)))


_DOT_ANY_LIT = re.compile(r'(?<![\w.])\.\(\s*(?:"((?:[^"\\]|\\.)*)"|\'((?:[^\'\\]|\\.)*)\')', re.S)


def check_i18n_padding():
    """A separator inside .() - leading space , ; . or a trailing space - is load-bearing
    and invisible to translators (section 9). The older checklist grep also matched every
    `collapse = ", "` and buried the real sites."""
    # Whole literals, not lines: library-audit 2026-09-16 ClinicoPathDescriptives [LOW] - crosstable's
    # finalfit note was one .() literal hard-wrapped over six lines (msgid opened and closed on a
    # newline) and a line-at-a-time scan never saw it. FAIL since 2026-12-06, at 0 shipped in all five.
    # 2026-12-17 follow-up: cover single-quoted .('...'), escaped \n/\t edge whitespace, and non-.h.R helpers.
    pad = re.compile(r'^(?:[\s,;:]|\.(?!\.\.))|\s$')            # a leading "..." ellipsis is fine
    # A sentence filled in right after a full stop ("...using {method}.{caveat}") is not part of the
    # one it is attached to, and its space is hidden in the value (library-audit 2026-09-16
    # ClinicoPathDescriptives [LOW]); FAIL since 2026-12-17, at 0 shipped in all five. {tagN} is an HTML tag pair and {major}.{minor} a version number.
    glued = re.compile(r'(?:(?<!\d)\.|[!?])(?:</\w+>)?(?!\{(?:tag\d*|minor)\})(?:\{\w+\}|%s)(?!\w)')
    hits, glue = [], []
    for p in sorted(glob.glob('R/*.R')):
        if os.path.basename(p).endswith('.h.R'):
            continue
        lines = open(p, encoding='utf-8', errors='replace').readlines()
        src = ''.join('\n' if l.lstrip().startswith('#') else l for l in lines)
        for m in _DOT_ANY_LIT.finditer(src):
            raw = m.group(1) if m.group(1) is not None else m.group(2)
            at = (p, '%s:%d' % (os.path.basename(p), src.count('\n', 0, m.start()) + 1))
            if pad.search(_unescape(raw)):
                hits.append(at)
            if glued.search(raw):
                glue.append(at)
    ship = [x for p, x in hits if _file_shipped(p)]
    UNSHIPPED['i18n_padding'] = len(hits) - len(ship)
    if ship:
        FAIL.append('%d separator/padding sites inside .() in shipped analyses: %s'
                    % (len(ship), ', '.join(cap(ship))))
    print('  .() separator/padding: %d sites (%d shipped)' % (len(hits), len(ship)))
    glue_ship = [x for p, x in glue if _file_shipped(p)]
    UNSHIPPED['i18n_glued_sentence'] = len(glue) - len(glue_ship)
    if glue_ship:
        FAIL.append('%d shipped .() string(s) attach another sentence through a placeholder right after a full '
                    'stop - translate each sentence alone and paste() them: %s'
                    % (len(glue_ship), ', '.join(cap(glue_ship))))


def check_todo_comments():
    """The library reviewer counts TODO/FIXME comments in shipped R files as a finding (2026-09-16
    ClinicoPathDescriptives [INFO], OncoPath [INFO]). A follow-up goes in TODO.md under the analysis's
    section, not in the code; a comment that only mentions the word counts too. Blocking since 2026-12-06,
    when the shipped count reached 0 in all five modules."""
    hits = []
    for p in sorted(glob.glob('R/*.R')):
        if os.path.basename(p).endswith('.h.R'):
            continue
        for i, l in enumerate(open(p, encoding='utf-8', errors='replace'), 1):
            if re.match(r'\s*#.*\b(TODO|FIXME)\b', l):
                hits.append((p, '%s:%d' % (os.path.basename(p), i)))
    ship = [x for p, x in hits if _file_shipped(p)]
    UNSHIPPED['todo_comments'] = len(hits) - len(ship)
    if ship:
        FAIL.append('%d TODO/FIXME comments in shipped R files (move the follow-up to TODO.md): %s'
                    % (len(ship), ', '.join(cap(ship))))
    print('  TODO/FIXME comments: %d (%d shipped)' % (len(hits), len(ship)))


_UNESC = re.compile(r'\\(["\'\\nrtbf])')
_UNESC_MAP = {'n': '\n', 'r': '\r', 't': '\t', 'b': '\b', 'f': '\f'}


def _unescape(s):
    return _UNESC.sub(lambda m: _UNESC_MAP.get(m.group(1), m.group(1)), s)


def _i18n_key(s):
    """jamovi-compiler parseContext(): a trailing ' [ctx]' is msgctxt, not msgid."""
    m = re.match(r'(.+) \[([^\[\]]+)\]$', s, re.S)
    return m.group(1) if m else s


def _pot_msgids(p):
    """msgids of a .pot (obsolete #~ entries and the header skipped)."""
    ids, cur, field = [], None, None
    for line in list(open(p, encoding='utf-8')) + ['msgid ""']:
        if line.startswith('#'):
            continue
        m = re.match(r'(msgctxt|msgid|msgid_plural|msgstr(?:\[\d+\])?)\s+"(.*)"\s*$', line)
        if m:
            if m.group(1) == 'msgid' and cur is not None:
                ids.append(cur)
            field = m.group(1)
            if field == 'msgid':
                cur = _unescape(m.group(2))
        elif field == 'msgid' and line.strip().startswith('"'):
            cur += _unescape(line.strip()[1:-1])
    return [i for i in ids if i]


def _po_keyed_entries(p):
    """dict of gettext-json key (`msgid` or `msgctxt\\x04msgid`) -> non-empty msgstr for a .po file."""
    out, cur, field = {}, {}, None
    for line in list(open(p, encoding='utf-8')) + ['msgid ""']:
        if line.startswith('#'):
            continue
        m = re.match(r'(msgctxt|msgid|msgid_plural|msgstr)(?:\[\d+\])?\s+"(.*)"\s*$', line)
        if m:
            if m.group(1) in ('msgctxt', 'msgid') and 'msgstr' in cur:
                mid, mstr = cur.get('msgid', ''), cur['msgstr']
                if mid and mstr:
                    ctx = cur.get('msgctxt', '')
                    out[(ctx + '\x04' + mid) if ctx else mid] = mstr
                cur = {}
            field = m.group(1)
            cur[field] = cur.get(field, '') + _unescape(m.group(2))
        elif field and line.strip().startswith('"'):
            cur[field] += _unescape(line.strip()[1:-1])
    return out


def check_i18n_catalog_scope():
    """jamovi/i18n must describe THIS module (library review guide section 9). The updater
    copies the umbrella catalog and jmvtools::i18nUpdate() trims it to the module's strings;
    without the trim a submodule ships every other module's msgids (2026-09-16 OncoPath:
    31,690 entries, 7.3 MB of inst/i18n json). Checks both directions: unused msgids in
    catalog.pot, shipped R .() literals missing from catalog.pot (2026-09-16 CPD [LOW]), and
    jamovi/i18n/<lang>.po vs inst/i18n/<lang>.json drift when compiled json exists."""
    pot = 'jamovi/i18n/catalog.pot'
    if not os.path.exists(pot):
        print('  i18n catalog: none')
        return
    used = set()
    r_shipped = set()
    for p in sorted(glob.glob('R/*.R')):
        if p.endswith('.h.R'):
            continue
        raw_src = open(p, encoding='utf-8', errors='replace').read()
        # jamovi-compiler extracts .() with regex without stripping # comments, so `used`
        # mirrors raw_src (preventing false unused hits on commented examples), while
        # `r_shipped` strips comment lines so only live code .() strings are required in .pot.
        dec_raw = re.sub(r'\\u([0-9A-Fa-f]{4})', lambda m: chr(int(m.group(1), 16)), raw_src)
        for m in _DOT_ANY_LIT.finditer(dec_raw):
            val = _i18n_key(_unescape(m.group(1) if m.group(1) is not None else m.group(2)))
            if val:
                used.add(val)
        if _file_shipped(p):
            code_src = ''.join('\n' if l.lstrip().startswith('#') else l for l in raw_src.splitlines(True))
            dec_code = re.sub(r'\\u([0-9A-Fa-f]{4})', lambda m: chr(int(m.group(1), 16)), code_src)
            for m in _DOT_ANY_LIT.finditer(dec_code):
                val = _i18n_key(_unescape(m.group(1) if m.group(1) is not None else m.group(2)))
                if val:
                    r_shipped.add(val)

    def leaves(node):
        if isinstance(node, str):
            used.add(_i18n_key(node.strip()))
        elif isinstance(node, dict):
            for v in node.values():
                leaves(v)
        elif isinstance(node, list):
            for v in node:
                leaves(v)
    for p in glob.glob('jamovi/*.yaml'):
        leaves(_safe_yaml(p))
    for p in glob.glob('jamovi/js/**/*.js', recursive=True):
        for a, b in re.findall(r'"((?:[^"\\]|\\.)*)"|\'((?:[^\'\\]|\\.)*)\'', open(p, encoding='utf-8').read()):
            used.add(_i18n_key(_unescape(a or b)))
    ids = _pot_msgids(pot)
    id_set = set(ids)
    foreign = sorted(i for i in ids if i not in used)
    missing = sorted(r_shipped - id_set)
    if foreign:
        WARN.append('%d of %d catalog.pot msgids are used by no source in this module - run '
                    'jmvtools::i18nUpdate() here (the umbrella catalog was copied untrimmed): %s'
                    % (len(foreign), len(ids), ', '.join(repr(f[:40]) for f in foreign[:5])))
    if missing:
        WARN.append('%d shipped R .() string(s) are missing from catalog.pot - run '
                    'jmvtools::i18nUpdate() here so translators can reach them: %s'
                    % (len(missing), ', '.join(repr(m[:40]) for m in missing[:5])))
    json_drift = []
    for po in sorted(glob.glob('jamovi/i18n/*.po')):
        lang = os.path.basename(po)[:-3]
        if lang == 'en':
            continue
        jp = os.path.join('inst', 'i18n', lang + '.json')
        if not os.path.exists(jp):
            continue
        try:
            msgs = json.load(open(jp, encoding='utf-8')).get('locale_data', {}).get('messages', {})
        except Exception as exc:
            json_drift.append('%s.json unreadable (%s)' % (lang, exc))
            continue
        po_map = _po_keyed_entries(po)
        j_map = {}
        for k, v in msgs.items():
            if not k or not isinstance(v, list):
                continue
            val = v[1] if len(v) >= 2 else (v[0] if v else '')
            if val:
                j_map[k] = val
        po_only = len(set(po_map) - set(j_map))
        j_only = len(set(j_map) - set(po_map))
        diff = sum(1 for k in (set(po_map) & set(j_map)) if po_map[k] != j_map[k])
        if po_only or j_only or diff:
            json_drift.append('%s (po_only=%d, json_only=%d, diff=%d)' % (lang, po_only, j_only, diff))
    if json_drift:
        WARN.append('inst/i18n/*.json is out of sync with jamovi/i18n/*.po - run '
                    'Rscript --vanilla tools/i18n_rebuild_json.R <module>: %s' % '; '.join(json_drift))
    print('  i18n catalog: %d msgids, %d not used by this module, %d shipped R .() missing, %d po/json drift'
          % (len(ids), len(foreign), len(missing), len(json_drift)))


def check_i18n_umbrella_sync():
    """_updateModules.R copies the umbrella's tr.po over the module's for every module with i18n_files,
    so a translation written only in the module is lost at the next regeneration, with no error
    (2026-10-26 meddecide: 220 entries; 2026-12-17: CPD 1, OncoPath 1). Section 9."""
    po, upo = 'jamovi/i18n/tr.po', os.path.join(UMBRELLA, 'jamovi/i18n/tr.po')
    if os.path.realpath(UMBRELLA) == os.path.realpath(ROOT) or not (os.path.exists(po) and os.path.exists(upo)):
        return
    pkg = re.search(r'^Package:\s*(\S+)', open('DESCRIPTION', encoding='utf-8').read(), re.M).group(1)
    cfg = (_safe_yaml(os.path.join(UMBRELLA, '_updateModules_config.yaml')) or {}).get('modules', {})
    if 'tr.po' not in ((cfg.get(pkg) or {}).get('i18n_files') or []):
        return
    theirs = _po_keyed_entries(upo)
    lost = sorted(k for k, v in _po_keyed_entries(po).items() if theirs.get(k) != v)
    if lost:
        WARN.append('%d translations in jamovi/i18n/tr.po differ from or are missing in the umbrella tr.po, which '
                    'the next _updateModules.R run copies over this file - add them there: %s'
                    % (len(lost), ', '.join(repr(k[:60]) for k in cap(lost))))
    print('  translations the next regeneration would lose: %d' % len(lost))


_DOT_LIT = re.compile(r'(?<![\w.])\.\(\s*"((?:[^"\\\n]|\\.)*)"')


def _file_shipped(p):
    """A generated submodule ships everything in R/. In the umbrella an analysis ships by its
    menuGroup and a helper `<analysis>-<topic>.R` with its owner; other helpers (utils*.R) ship."""
    base = os.path.basename(p)
    if FULL or not base.endswith('.R'):
        return True
    if base.endswith('.b.R'):
        return _shipped(base[:-4])
    owner = re.split(r'[-_]', base[:-2])[0]
    return _shipped(owner) if os.path.exists('jamovi/%s.a.yaml' % owner) else True


def _dot_literals():
    """(file, line, literal) for every .("...") in R/, comments skipped."""
    for p in sorted(glob.glob('R/*.R')):
        if p.endswith('.h.R'):
            continue
        for i, l in enumerate(open(p, encoding='utf-8', errors='replace'), 1):
            if not l.lstrip().startswith('#'):
                for s in _DOT_LIT.findall(l):
                    yield p, i, s


def check_i18n_bracket():
    """jmvcore's Translator splits "(.*) \\[(.*)\\]": when a string has no catalog entry - any
    language without a catalog - everything from " [" on is dropped (2026-09-16 OncoPath [INFO]:
    diagnosticmeta's LR notes ended at "(specificity"). Section 9."""
    hits = [(p, '%s:%d' % (os.path.basename(p), i)) for p, i, s in _dot_literals() if re.search(r' \[.*\]', s)]
    ship = [x for p, x in hits if _file_shipped(p)]
    if ship:
        FAIL.append('%d .() strings contain " [..]", which jmvcore cuts off when untranslated: %s'
                    % (len(ship), ', '.join(cap(ship))))
    print('  .() " [..]" truncation: %d sites (%d shipped)' % (len(hits), len(ship)))


def check_i18n_braced_escape():
    """The catalog extractor (jamovi-compiler i18n.js) decodes only \\uXXXX. A braced \\u{XXXX}
    inside .() reaches the catalog as a literal escape, so its msgid never matches the runtime
    string and the sentence stays English in every language. Section 9. Blocking since 2026-12-17
    after all five shipped siblings reached 0 (17 unshipped debt in the umbrella)."""
    hits = []
    for p in sorted(glob.glob('R/*.R')):
        if os.path.basename(p).endswith('.h.R'):
            continue
        lines = open(p, encoding='utf-8', errors='replace').readlines()
        src = ''.join('\n' if l.lstrip().startswith('#') else l for l in lines)
        for m in _DOT_ANY_LIT.finditer(src):
            raw = m.group(1) if m.group(1) is not None else m.group(2)
            if '\\u{' in raw:
                hits.append((p, '%s:%d' % (os.path.basename(p), src.count('\n', 0, m.start()) + 1)))
    ship = [x for p, x in hits if _file_shipped(p)]
    UNSHIPPED['i18n_braced_escape'] = len(hits) - len(ship)
    if ship:
        FAIL.append('%d .() strings use a braced \\u{XXXX} escape and can never be translated '
                    '(write \\uXXXX): %s' % (len(ship), ', '.join(cap(ship))))
    print('  .() braced \\u{} escapes: %d sites (%d shipped)' % (len(hits), len(ship)))


# Conversions R's sprintf() accepts in these templates. The space flag and %o are left out on purpose:
# prose such as "50% of cases" would otherwise read as a conversion.
_FMT = re.compile(r'%(?:\d+\$)?[-+0#]*\d*(?:\.\d+)?[sdifeEgGxX]')
_BAD_PCT = re.compile(r'%(?!(?:\d+\$)?[-+0#]*\d*(?:\.\d+)?[sdifeEgGxXo])')


def _po_entries(p):
    """(msgid, msgstr) pairs of a .po file, continuation lines joined."""
    out, cur, field = [], {}, None
    for line in list(open(p, encoding='utf-8')) + ['msgid ""']:
        if line.startswith('#'):
            continue
        m = re.match(r'(msgctxt|msgid|msgid_plural|msgstr)(?:\[\d+\])?\s+"(.*)"\s*$', line)
        if m:
            if m.group(1) in ('msgctxt', 'msgid') and 'msgstr' in cur:
                out.append((cur.get('msgid', ''), cur['msgstr']))
                cur = {}
            field = m.group(1)
            cur[field] = cur.get(field, '') + _unescape(m.group(2))
        elif field and line.strip().startswith('"'):
            cur[field] += _unescape(line.strip()[1:-1])
    return [(i, s) for i, s in out if i and s]


def _conversions_compatible(msgid, msgstr):
    """sprintf() fills conversions in ORDER unless they carry %n$ markers. Without markers the
    translation must keep the msgid's sequence of types; with markers, every %n$ must name an
    argument of the same type and every argument must be used. (Comparing SORTED lists missed
    tr.po reordering '%s ... %s ... %.2f' as '%s ... %.2f ... %s', which put a string on %.2f:
    ihcheterogeneity failed on every Turkish run, 2026-09-18 OncoPath release check C5.)"""
    strip = lambda s: re.sub('%%', '', s)
    marker = lambda c: re.match(r'%(\d+)\$', c)
    src = _FMT.findall(strip(msgid))
    # src = the ARGUMENTS the msgid takes. A numbered msgid may reuse one ('%1$s ... %2$s ... %1$s'
    # takes 2), so count distinct markers - counting occurrences flagged every correct translation.
    if src and all(marker(c) for c in src):
        by_n = {}
        for c in src:
            by_n.setdefault(int(marker(c).group(1)), c)
        src = [by_n.get(n) for n in range(1, max(by_n) + 1)]
    dst = _FMT.findall(strip(msgstr))
    kind = lambda c: c[-1].replace('i', 'd')
    # %s prints any argument (R converts numbers), so only a non-%s slot must match its argument.
    fits = lambda arg, slot: arg is not None and (kind(slot) == 's' or kind(arg) == kind(slot))
    if not any(marker(c) for c in dst):
        return len(src) == len(dst) and all(fits(a, b) for a, b in zip(src, dst))
    if not all(marker(c) for c in dst):
        return False    # R allows mixing, but which argument an unnumbered slot takes is easy to misread
    used = set()
    for c in dst:
        n = int(marker(c).group(1))
        if n < 1 or n > len(src) or not fits(src[n - 1], c):
            return False
        used.add(n)
    return used == set(range(1, len(src) + 1))


# The ihcheterogeneity spatial note: msgid reuses %1$s, Turkish puts % before the number.
assert _conversions_compatible('grades %1$s%%: Low %2$s%%, up to %1$s%%', 'eşik %%%1$s: %%%2$s, %%%1$s')
assert _conversions_compatible('%1$s and %2$s', '%2$s ve %1$s')
assert not _conversions_compatible('%1$s and %2$s', '%1$s ve %1$s')        # argument 2 never used
assert not _conversions_compatible('%s at %.2f', '%.2f ile %s')             # reordered without markers
assert not _conversions_compatible('%1$s, %1$s', '%s, %s')                  # 1 argument, 2 slots


_BRACED = re.compile(r'\{\w+\}')


def check_i18n_po_formats():
    """A translated sprintf template must keep the msgid's conversions. tr.po rendered "50%%" as
    "%%%50", which leaves "%50'" - sprintf() stops with "unrecognised format specification" in
    Turkish only (2026-09-16 OncoPath: diagnosticmeta negative LR; jsurvival singlearm)."""
    bad = []
    for p in sorted(glob.glob('jamovi/i18n/*.po')):
        for msgid, msgstr in _po_entries(p):
            # a {name} the msgid lacks is never filled and prints as typed: decision's {analysed} for
            # {analyzed}, 2026-12-30. Leaving one out can be deliberate, so only extra names count.
            if set(_BRACED.findall(msgstr)) - set(_BRACED.findall(msgid)) and _BRACED.search(msgid):
                bad.append('%s: %s' % (os.path.basename(p), msgid[:50]))
                continue
            if not (_FMT.search(msgid) or '%%' in msgid):
                continue
            strip = lambda s: re.sub('%%', '', s)
            if (not _conversions_compatible(msgid, msgstr)
                    or bool(_BAD_PCT.search(strip(msgstr))) != bool(_BAD_PCT.search(strip(msgid)))):
                bad.append('%s: %s' % (os.path.basename(p), msgid[:50]))
    if bad:
        # library-audit 2026-09-16 ClinicoPathDescriptives [LOW] DONE: seven reordered
        # templates threw on affected branches. The eighth swapped numeric arguments
        # in isolation and missed lookup at runtime. Keep both cases blocking.
        FAIL.append('%d translations do not keep their sprintf conversions or {placeholders} (may raise errors '
                    'or display wrong values when used): %s' % (len(bad), '; '.join(cap(bad, 6))))
    print('  translation format specifiers: %d mismatched' % len(bad))


def check_notice_title_colour():
    """Notice renderers put titles on a translucent tint; a fixed hue there fell to 2.7-2.9:1 on
    jamovi's dark pane (#dc2626, #2563eb). Titles inherit; the border carries severity. Section 4."""
    hits = []
    for p in sorted(glob.glob('R/*.R')):
        src = open(p, encoding='utf-8', errors='replace').read()
        for m in re.finditer(r'\.renderNotices\s*=\s*function', src):
            body = src[m.start(): m.start() + 3000]
            if re.search(r"<strong style='color: \",\s*\w+\$color", body) or \
                    re.search(r'\bcolor\s*=\s*"#[0-9A-Fa-f]{6}"', body):
                hits.append((p, os.path.basename(p)))
    ship = [x for p, x in hits if _file_shipped(p)]
    if ship:
        WARN.append('%d notice renderers give titles a fixed colour (unreadable on the dark theme): %s'
                    % (len(ship), ', '.join(cap(ship))))
    print('  notice title colours: %d renderers (%d shipped)' % (len(hits), len(ship)))


# jmvcore Column$initialize does `strsplit(format, ",", fixed = TRUE)` and then tests membership
# with `"zto" %in% private$.format`; the jamovi client does `w = I.split(",")` and `w.includes("zto")`.
# Both sides are therefore comma-separated and EXACT-match, over this set only.
_FMT_TOKENS = re.compile(r'^(zto|pvalue|pc|log10|(dp|sf|pc):\d+)$')
_FMT_LINE = re.compile(r'^\s*format:\s*[\'"]?([^\'"#\n]+?)[\'"]?\s*$', re.M)


def check_column_formats():
    """A `format:` token jamovi does not recognise is dropped in silence - no error, no warning, the
    column just renders unformatted. `format: zto:4` splits to the single token "zto:4", so `zto` is
    never seen and the leading-zero/no-scientific-notation behaviour is lost. Valid tokens are
    zto, pvalue, pc and log10, separated by commas and nothing else (dp:N and sf:N parse but do
    nothing: check_inert_formats). Verify with:
      strsplit("zto:4", ",", fixed = TRUE)[[1]]        # "zto:4"  -> "zto" %in% . is FALSE"""
    hits = []
    for p in sorted(glob.glob('jamovi/*.r.yaml')):
        name = os.path.basename(p)[:-7]
        for i, line in enumerate(open(p, encoding='utf-8', errors='replace'), 1):
            m = _FMT_LINE.match(line)
            if not m:
                continue
            bad = [t for t in m.group(1).split(',') if not _FMT_TOKENS.match(t.strip())]
            if bad:
                hits.append((name, '%s:%d %s' % (os.path.basename(p), i, m.group(1).strip())))
    ship = sorted(x for n, x in hits if _shipped(n))
    if ship:
        FAIL.append('%d shipped column(s) declare a format: jamovi cannot parse, so the formatting is '
                    'silently dropped (tokens are comma-separated; zto|pvalue|pc|log10): %s'
                    % (len(ship), ', '.join(cap(ship))))
    UNSHIPPED['column_formats'] = len(hits) - len(ship)
    print('  column format tokens: %d malformed (%d shipped)' % (len(hits), len(ship)))


# a literal assigned to a name that reads as an uncertainty, e.g. `se <- 0.1`, `corr_se = 0.15`
# `se <- 0.12`, `cif_se <- 0.02  # Placeholder` - a trailing comment must not hide it
_FAKE_SE = re.compile(r'(?<![\w.$])((?:\w*_)?(?:se|sd|std_?err|stderr|variance|sigma))\s*(?:<-|=(?!=))\s*'
                      r'-?\d+(?:\.\d+)?\s*(?:#[^\n]*)?$', re.M)
# a constant is only harmless until something builds an interval out of it
_INTERVAL = re.compile(r'1\.96|qnorm\s*\(|qt\s*\(|\bci_(?:lower|upper|low|high)\b')
# "placeholder" also means a {} slot in a format string and "simplified" often describes a layout,
# so the word alone is far too noisy: require a numeric literal being assigned on the same line or
# the next one, which is what an actual stand-in value looks like. "approximation" is deliberately
# NOT a marker - it is ordinary statistics vocabulary, and the two sites it flagged (enhancedROC
# .runROCAnalysis, psychopdaROC .calculateBayesianROC) were careful notes telling the user a method
# is asymptotic, i.e. exactly the honesty this check exists to encourage.
_FAKE_MARK = re.compile(r'#[^\n]*\b(placeholder|simplified|for demonstration|would calculate|'
                        r'fake|dummy value|made up)\b[^\n]*\n?'
                        r'(?:[^\n]*\n)?', re.I)
_NUM_ASSIGN = re.compile(r'(?<![\w.$])[\w.]+\s*(?:<-|=(?!=))\s*-?\d+(?:\.\d+)?\b')
_SHOWS = re.compile(r'\$(?:addRow|setRow|setValue|setContent|setValues)\s*\(')
# The sharpest form, and invisible to the numeric rule: a result written as a STRING, e.g.
# `statistical_difference = "p = 0.032 (significant)"` (R/treatmentoptim.b.R:494). Fields that
# DESCRIBE a threshold rather than report a result are excluded - a plot `subtitle` reading
# "Dashed lines at p = 0.05" and a `decision_criterion` of "HR < 0.8 with p < 0.025" are both fine.
_FAKE_STR = re.compile(r'(?<![\w.$])(?!\w*(?:title|label|caption|criterion|note|legend|msg|text|desc_)\b)'
                       r'(\w+)\s*=\s*"[^"\n]*\bp\s*[=<>]\s*0\.\d+', re.I)


def check_fabricated_stats():
    """A constant standing in for a quantity the model did not produce is the worst thing a
    statistics module can ship: `se <- 0.1` pushed through `+- 1.96 * se` renders a confidence
    interval that looks real and means nothing (2026-09-16 CompositeSEM [HIGH]). The D/P/T menuGroup
    convention is what keeps these out of the library today - this makes that mechanical, so a
    menuGroup rename cannot promote fabricated numbers. Flags a literal assigned to an se/sd/variance
    name, and a placeholder comment, when the same method also writes to a result."""
    hits = []
    for p in sorted(glob.glob('R/*.b.R')):
        src = open(p, encoding='utf-8', errors='replace').read()
        heads = list(_FUNC_HEAD.finditer(src))
        for i, h in enumerate(heads):
            body = src[h.end(): heads[i + 1].start() if i + 1 < len(heads) else len(src)]
            # A helper that computes the interval is as damning as the method that prints it -
            # R/differentialdiagnosis.b.R:598 does `se <- 0.12` two lines above `posterior +- 1.96 * se`
            # and never touches a results object itself.
            shows = bool(_SHOWS.search(body) or _INTERVAL.search(body))
            if not shows:
                continue                      # nothing here reaches the user, directly or via a caller
            why = [m.group(1) for m in _FAKE_SE.finditer(body)]
            why += [m.group(1) for m in _FAKE_STR.finditer(re.sub(r'#[^\n]*', '', body))]
            why += sorted({m.group(1).lower() for m in _FAKE_MARK.finditer(body)
                           if _NUM_ASSIGN.search(m.group(0))})
            if why:
                hits.append((p, '%s::%s (%s)' % (os.path.basename(p), h.group(1) or h.group(2),
                                                 ', '.join(sorted(set(why))[:3]))))
    ship = sorted(x for p, x in hits if _file_shipped(p))
    if ship:
        FAIL.append('%d shipped method(s) put a hard-coded constant or an acknowledged placeholder into a '
                    'displayed result - a user cannot tell it from a computed number: %s'
                    % (len(ship), '; '.join(cap(ship))))
    UNSHIPPED['fabricated_stats'] = len(hits) - len(ship)
    print('  fabricated statistics: %d methods (%d shipped)' % (len(hits), len(ship)))


# a fitted model or a whole dataset named in a setState() payload
_HEAVY_NAME = (r'fit|model|models|zph|roc|survfit|coxph|cph|glmnet|rf|object|'
               r'cleandata|cleanData|cutoffdata|mydata|dataset|[\w.]*(?:_fit|_model|Fit|Model)')
# `list(fit = cox_fit, ...)` - a heavy value bound to a state key
_HEAVY = re.compile(r'(?<![\w.])(%s)\s*=(?!=)' % _HEAVY_NAME)
# `setState(zph)` / `setState(cox_fit)` - the whole payload IS the object, no key at all
_HEAVY_BARE = re.compile(r'^\s*(%s)\s*$' % _HEAVY_NAME)
# `list(data = mydata, ...)` - a heavy object as the VALUE of an innocent key; the key-side pattern
# missed this (library-audit 2026-09-15 jsurvival [LOW], oddsratio plot_nomogram)
_HEAVY_VALUE = re.compile(r'(?<![=!<>])=\s*(%s)\s*(?=[,)]|$)' % _HEAVY_NAME)
# `list(data = as.data.frame(analysis_data), ...)` is the same rows behind a coercion (library-audit
# 2026-09-16 ClinicoPathDescriptives [LOW], dataquality: read 0 here while the reviewer named 3 sites).
_STATE_LIST_VALUE = re.compile(r'(?<![=!<>])=\s*(?:as\.data\.frame\s*\(\s*)?(%s|analysis_data)\s*\)?\s*(?=[,)]|$)' % _HEAVY_NAME)


def check_state_payload():
    """image$setState() is serialised into the .omv, so whatever goes in there is copied into every
    saved file and grows with the user's data. A coxph carries linear predictors and residuals of
    length n; a cox.zph carries the residual matrix; a pROC roc carries both input vectors. State
    holds the handful of numbers the plot draws - see CLAUDE.md and jamovi_plots_guide.md section 3.
    Checked with: length(serialize(x, NULL))."""
    hits, waived, indirect = [], [], []
    for p in sorted(glob.glob('R/*.b.R')):
        src = open(p, encoding='utf-8', errors='replace').read()
        for m in re.finditer(r'setState\s*\(', src):
            depth, j = 1, m.end()
            while j < len(src) and depth:                     # balanced-paren payload
                depth += (src[j] == '(') - (src[j] == ')')
                j += 1
            payload = src[m.end(): j - 1]
            # An object the plotting function itself requires, where extracting the drawing data
            # saves little, is a real exception - but it has to be measured and written down:
            #   # state-payload: <why>  (measure with length(serialize(x, NULL)))
            # placed on the setState line or the two above it.
            start = src.rfind('\n', 0, m.start()) + 1   # start of the setState line, whatever it begins with
            for _ in range(8):                           # then the comment block immediately above it
                nl = src.rfind('\n', 0, max(start - 1, 0))
                if start == 0 or not src[nl + 1: start].lstrip().startswith(('#', 'image', 'self$')):
                    break
                start = nl + 1
            if re.search(r'#\s*state-payload:', src[start: j]):
                waived.append(os.path.basename(p))
                continue
            names = sorted({h.group(1) for h in _HEAVY.finditer(payload)} |
                           {h.group(1) for h in _HEAVY_VALUE.finditer(payload)})
            bare = _HEAVY_BARE.match(payload)
            if bare:
                names = sorted(set(names) | {bare.group(1)})
            # `setState(plot)` (finished ggplot object), `setState(analysis_data)`, `setState(state_df)`,
            # `setState(data)` and `setState(as.data.frame(data))` - 2026-09-16 jjstatsplot [LOW] named
            # five sites and this check previously read 0 because none matched _HEAVY_NAME directly.
            unwrapped = re.sub(r'^\s*as\.data\.frame\s*\(\s*(.*?)\s*\)\s*$', r'\1', payload, flags=re.S).strip()
            if not names and unwrapped in ('plot', 'data', 'analysis_data', 'state_df'):
                indirect.append((p, '%s:%d (setState(%s))' % (
                    os.path.basename(p), src.count('\n', 0, m.start()) + 1, re.sub(r'\s+', ' ', payload).strip())))
            # `plotData <- list(cleanData = cleanData, ...)` ... `image$setState(plotData)`: the
            # payload text is one innocent identifier (2026-11-20 jsurvival [LOW]: singlearm, survival
            # and oddsratio read 0 here). Resolve it to the nearest list() it was assigned above.
            # `setState(if (shown) plotData else NULL)` is the same payload behind a switch.
            ident = re.match(r'^\s*(?:if\s*\(.*?\)\s*)?([A-Za-z_.][\w.]*)\s*(?:else\s+NULL\s*)?$', payload, re.S)
            if ident and not names and unwrapped not in ('plot', 'data', 'analysis_data', 'state_df'):
                built = [b for b in re.finditer(r'(?<![\w.$])%s\s*(?:<-|=)\s*list\s*\(' % re.escape(ident.group(1)), src[:m.start()])]
                if built:
                    d, k = 1, built[-1].end()
                    while k < len(src) and d:
                        d += (src[k] == '(') - (src[k] == ')')
                        k += 1
                    body = re.sub(r'(?m)#.*$', '', src[built[-1].end(): k - 1])
                    # `plotState <- list(data = analysis_data, ...)` (raincloud, 2026-09-16
                    # jjstatsplot [LOW]): analysis_data was only known as a bare payload. A helper's
                    # return (`prepared <- private$.prepare_data()`, hullplot) stays invisible here -
                    # measure it with serialize() in the module's audit test instead.
                    via = sorted({h.group(1) for h in _STATE_LIST_VALUE.finditer(body)})
                    if via:
                        indirect.append((p, '%s:%d (%s <- list(%s))' % (
                            os.path.basename(p), src.count('\n', 0, m.start()) + 1, ident.group(1), ', '.join(via[:3]))))
            if names:
                line = src.count('\n', 0, m.start()) + 1
                hits.append((p, '%s:%d (%s)' % (os.path.basename(p), line, ', '.join(names[:3]))))
    ship = sorted(x for p, x in hits if _file_shipped(p))
    if ship:
        FAIL.append('%d shipped setState() payload(s) name a fitted object or a dataset; state is saved into '
                    'the .omv, so store the values the plot draws instead: %s' % (len(ship), '; '.join(cap(ship))))
    UNSHIPPED['state_payload'] = len(hits) - len(ship)
    print('  heavy setState payloads: %d sites (%d shipped, %d waived)'
          % (len(hits), len(ship), len(waived)))
    # FAIL since 2026-12-06 (library-audit 2026-09-16 ClinicoPathDescriptives [LOW], dataquality's
    # `plotData <- list(data = as.data.frame(analysis_data))` x3), at 0 shipped in all five modules.
    # A Kaplan-Meier curve does need rows: measure it, store it once, waive it with `# state-payload:`.
    _report('state_payload_indirect', 'setState(variable) built from a dataset or model',
            [(_file_shipped(q), x) for q, x in indirect],
            'setState() payloads are a variable whose list() holds a dataset or a fitted object',
            fail=True)


def _uses_28_3(node, name=None):
    """(name, feature) for each File option, Text result and vector Image in a yaml tree; an Array
    template is named after its Array. Table columns may also say `type: Text` (a cell type, not
    the 28.3 element), so columns are skipped."""
    if isinstance(node, dict):
        name = node.get('name') or name
        if node.get('type') in ('File', 'Text'):
            yield name, node['type']
        elif node.get('type') == 'Image' and node.get('mode') == 'vector':
            yield name, 'mode: vector'
        for k, v in node.items():
            if k != 'columns':
                yield from _uses_28_3(v, name)
    elif isinstance(node, list):
        for v in node:
            yield from _uses_28_3(v, name)


def check_min_app():
    """File options and Text results exist from jamovi 28.3: older apps bundle a jmvcore without
    OptionFile/Text, yet the compiler emits them whatever minApp says, so the module installs there
    and the analysis fails. Also enforces two 2026-12-05 jamovi-2.7 findings: (1) minApp in
    0000.yaml must parse as a 3-part semver string (unquoted `minApp: 28.0` parses as a YAML float
    and crashes jamovi-compiler/index.js:323 `.split('.')`), and (2) a shipped module requiring
    `ggforce (>= 0.5.0)` needs `minApp >= 28.0.0` because jamovi 2.7 bundles ggforce 0.4.2."""
    raw_min_app = (load('jamovi/0000.yaml') or {}).get('minApp')
    if raw_min_app is not None and (
        not isinstance(raw_min_app, str) or not re.match(r'^\d+\.\d+\.\d+$', raw_min_app.strip())
    ):
        FAIL.append('jamovi/0000.yaml minApp must be a 3-part semver string (e.g. 28.0.0), got %r '
                    '(unquoted 28.0 parses as numeric and crashes jamovi-compiler)' % (raw_min_app,))
    min_app = '' if raw_min_app is None else str(raw_min_app).strip()
    ver = tuple(int(x) for x in re.findall(r'\d+', min_app)[:3])
    old = ver < (28, 3, 0)
    uses = [(os.path.basename(p), n, f)
            for p in sorted(glob.glob('jamovi/*.a.yaml') + glob.glob('jamovi/*.r.yaml'))
            for n, f in _uses_28_3(_safe_yaml(p))]
    need = ['%s %s (%s)' % u for u in uses if u[2] != 'mode: vector']
    vec = ['%s %s' % u[:2] for u in uses if u[2] == 'mode: vector']
    if old and need:
        FAIL.append('%d File/Text uses need minApp: 28.3.0 in jamovi/0000.yaml (is %s): %s'
                    % (len(need), min_app or 'unset', ', '.join(cap(need))))
    if old and vec:
        WARN.append('%d Image mode: vector under minApp %s (behaviour on jamovi < 28.3 unverified): %s'
                    % (len(vec), min_app or 'unset', ', '.join(cap(vec))))
    desc_txt = open('DESCRIPTION', encoding='utf-8', errors='replace').read() if os.path.exists('DESCRIPTION') else ''
    pkg_m = re.search(r'^Package:\s*(\S+)', desc_txt, re.M)
    pkg_name = pkg_m.group(1) if pkg_m else ''
    if pkg_name != 'ClinicoPath' and re.search(r'\bggforce\s*\(>=\s*0\.[5-9]', desc_txt) and ver < (28, 0, 0):
        FAIL.append('DESCRIPTION requires ggforce (>= 0.5.0) which fails lazy-load on jamovi 2.7 '
                    '(bundles 0.4.2); set minApp: 28.0.0 in jamovi/0000.yaml (is %s)' % (min_app or 'unset'))
    print('  jamovi 28.3 features: %d File/Text, %d vector images; minApp %s' % (len(need), len(vec), min_app))


_TOPKEYS = ('title', 'menuTitle', 'menuSubtitle', 'description')


def _scalar_newlines(path):
    """Yield (line, key, n_newlines) for every .a.yaml scalar that reaches jamovi/0000.yaml and
    resolves with an interior newline. yaml.compose keeps the node's line and style; safe_load
    would lose both. rstrip('\\n') is mandatory - a `>` block always clip-chomps to one trailing
    newline, and without the strip every folded description is a false positive."""
    try:
        root = yaml.compose(open(path, encoding='utf-8'))
    except Exception:
        return
    if not isinstance(root, yaml.MappingNode):
        return
    for k, v in root.value:
        if k.value not in _TOPKEYS:
            continue
        pairs = ([(k2, v2) for k2, v2 in v.value if k2.value == 'main']
                 if k.value == 'description' and isinstance(v, yaml.MappingNode) else [(k, v)])
        for kn, vn in pairs:
            if not isinstance(vn, yaml.ScalarNode):
                continue
            body = vn.value.rstrip('\n')
            if '\n' in body:
                yield kn.start_mark.line + 1, kn.value, body.count('\n')


def check_description_newlines():
    """The jamovi library listing renders every newline left in an analysis `description: main:`
    as a paragraph break, so a `|` literal block shatters the entry mid-sentence, and jmvtools
    truncates it at the first blank line - silently dropping the rest (2026-09-22 OncoPath [LOW];
    jjdotchart lost 25 of 28 lines, crosstable 11 of 12, sequentialtests 10 of 14). Use a single
    `>` folded paragraph with no blank line. Tested on the RESOLVED value, not the block style:
    a `>` block containing a blank line folds to a newline too, and a single-line `|` is harmless.
    options[].description.R is deliberately out of scope - it reaches man/*.Rd, where newlines
    do not matter."""
    bad, debt = [], 0
    for p in sorted(glob.glob('jamovi/*.a.yaml')):
        name = os.path.basename(p)[:-7]
        for line, key, n in _scalar_newlines(p):
            if _shipped(name):
                bad.append('%s:%d %s (%d newline%s)' % (os.path.basename(p), line, key, n, '' if n == 1 else 's'))
            else:
                debt += 1
    UNSHIPPED['description_newlines'] = debt
    if bad:
        WARN.append('%d shipped analysis description(s) resolve with an interior newline, so the jamovi '
                    'library listing breaks them into paragraphs and drops everything after the first '
                    'blank line (use one `>` paragraph): %s' % (len(bad), ', '.join(cap(bad))))
    print('  description newlines: %d shipped, %d debt' % (len(bad), debt))


_ISSUE_URL = re.compile(r'https?://github\.com/([\w.-]+/[\w.-]+?)(?:\.git)?/issues', re.I)


def check_issue_urls():
    """Every file that tells a user where to report a bug must name the same repository. OncoPath
    sent DESCRIPTION's readers to sbalci/OncoPath/issues and the jamovi library's readers (via
    jamovi/0000.yaml) to sbalci/ClinicoPathJamoviModule/issues (2026-09-22 OncoPath [LOW]); four
    of the six module trees disagree with themselves. Case is ignored - only the repository
    identity matters."""
    seen = {}
    for p in ('DESCRIPTION', 'jamovi/0000.yaml', 'README.md', 'CITATION.cff'):
        if not os.path.exists(p):
            continue
        for repo in _ISSUE_URL.findall(open(p, encoding='utf-8', errors='replace').read()):
            seen.setdefault(repo.lower(), set()).add(p)
    if len(seen) > 1:
        WARN.append('%d different bug-report repositories across DESCRIPTION / 0000.yaml / README.md / '
                    'CITATION.cff (a user is sent to whichever file they happened to read): %s'
                    % (len(seen), '; '.join('%s in %s' % (r, ', '.join(sorted(f))) for r, f in sorted(seen.items()))))
    print('  bug-report URL: %d distinct repositor%s' % (len(seen), 'y' if len(seen) == 1 else 'ies'))


def check_dataset_descriptions():
    """Two example datasets that describe themselves identically cannot be told apart in the
    jamovi data picker, and an entry whose .omv is missing is a dead row (2026-09-22 OncoPath
    [LOW]: waterfall_percentage_basic and waterfall_raw_longitudinal - the two input modes the
    waterfall description itself distinguishes - both read 'Example analysis for Waterfall Plot.').
    The contract itself (dev.jamovi.org Module Datasets): name, path and description are required,
    name is a unique identifier, and data/ holds .omv or .csv. document_module_omv() derives
    `name` from the file stem, so two .omv sharing a stem get one name."""
    ds = (_safe_yaml('jamovi/0000.yaml') or {}).get('datasets') or []
    descs, dup, missing, bad, names = {}, [], [], [], set()
    for d in ds:
        if not isinstance(d, dict):
            continue
        absent = [k for k in ('name', 'path', 'description') if not str(d.get(k) or '').strip()]
        if absent:
            bad.append('%s lacks %s' % (d.get('name') or d.get('path'), '/'.join(absent)))
        if d.get('name') in names:
            bad.append('name %r used twice' % d['name'])
        names.add(d.get('name'))
        if d.get('path') and not str(d['path']).lower().endswith(('.omv', '.csv')):
            bad.append('%s is not .omv or .csv' % d['path'])
        t = (d.get('description') or '').strip()
        if t and t in descs:
            dup.append('%s / %s: %r' % (descs[t], d.get('name'), t))
        elif t:
            descs[t] = d.get('name')
        if d.get('path') and not os.path.exists(os.path.join('data', d['path'])):
            missing.append('%s -> data/%s' % (d.get('name'), d['path']))
    if dup:
        WARN.append('%d example dataset pair(s) share one description, so the data picker cannot tell '
                    'them apart: %s' % (len(dup), '; '.join(cap(dup))))
    if missing:
        FAIL.append('%d datasets: entr%s names a file that is not in data/: %s'
                    % (len(missing), 'y' if len(missing) == 1 else 'ies', ', '.join(cap(missing))))
    if bad:
        FAIL.append('%d datasets: entr%s break jamovi\'s contract (name/path/description required, '
                    'unique name, .omv or .csv): %s' % (len(bad), 'y' if len(bad) == 1 else 'ies', '; '.join(cap(bad))))
    print('  datasets: %d listed, %d duplicate descriptions, %d missing files, %d contract breaks'
          % (len(ds), len(dup), len(missing), len(bad)))


_INSERT = re.compile(r'\$insert\s*\(\s*([0-9]+)\s*,')


def check_sentinel_insert():
    """`jmvcore::Group$insert(index, item)` has NO bounds check. For any index above
    length(items) it slices `.items[index:length(.items)]`, and R's `:` counts DOWN, so the
    results tree is padded with NULLs; the next traversal calls NULL$asProtoBuf() and the user
    gets `attempt to apply non-function` from the serialization path. Measured 2026-09-22 on
    jmvcore 2.7.38: 21 items, insert(999) -> 1978 items / 1955 NULLs, insert(22) -> 1 NULL, and
    a jmvcore::Html fails identically - the element type is irrelevant. This is what the
    2025-12 `survival` / `swimmerplot` crashes actually were; the conclusion drawn then
    (\"Notice objects cannot be serialized\") was wrong and cost the project 80 hand-rolled HTML
    notice helpers. There is no append index: use `$add(item)` for the bottom and `insert(1, item)`
    for the top of a NON-EMPTY group. 999 is never a valid index in this codebase - the largest
    results tree measured has 21 items - so any literal above the cutoff is the sentinel bug."""
    hits, debt = [], 0
    for p in sorted(glob.glob('R/*.R')):
        if '.bak' in p:
            continue
        for i, line in enumerate(open(p, encoding='utf-8', errors='replace'), 1):
            code = line.split('#', 1)[0]
            for idx in _INSERT.findall(code):
                if int(idx) < 100:
                    continue
                if _file_shipped(p):
                    hits.append('%s:%d insert(%s,)' % (p, i, idx))
                else:
                    debt += 1
    UNSHIPPED['sentinel_insert'] = debt
    if hits:
        FAIL.append('%d $insert() call(s) use a sentinel index far past the number of results items; '
                    'jmvcore pads the tree with NULLs and serialization dies with "attempt to apply '
                    'non-function" (use $add() to append): %s' % (len(hits), ', '.join(cap(hits))))
    print('  sentinel $insert(): %d shipped, %d debt' % (len(hits), debt))


def _tables(node, out):
    if isinstance(node, dict):
        if node.get('type') == 'Table' and node.get('name'):
            out.append(node)
        for k in ('items', 'template'):
            if node.get(k):
                _tables(node[k], out)
    elif isinstance(node, list):
        for x in node:
            _tables(x, out)


def check_init_row_structure():
    """A table whose whole row set is known before the data is seen must be scaffolded in
    .init() and filled with setRow(); built with addRow() in .run() it appears as an empty
    header and then restructures - the visible jump (library review guide section 6). Raised
    against meddecide three rounds running (2026-07-13 MEDIUM, 2026-08-17 MEDIUM,
    2026-09-16 LOW) with a rule but no detector.

    The unit is the TABLE, not the addRow call: a table that already has an .init() skeleton
    and gains one extra conditional row in .run() does not blink, and flagging those buried the
    real hits (6 of 8 in a call-level probe). Flagged only when the table declares no rows:,
    nothing reachable from .init() names it, and EVERY addRow it gets uses a literal rowKey -
    which is the proof that the row set was known at the time the code was written.

    ponytail: blind to a loop index over a fixed-length result (`for (i in 1:nrow(res))
    addRow(rowKey = i)`, the epiR shape in 2026-09-16 meddecide), so 0 here is not proof.
    """
    hits = []
    for p in glob.glob('jamovi/*.r.yaml'):
        name = os.path.basename(p)[:-7]
        b = 'R/%s.b.R' % name
        r = _safe_yaml(p)
        if not os.path.exists(b) or not r:
            continue
        tl = []
        _tables(r, tl)
        src = re.sub(r'#[^\n]*', '', open(b, encoding='utf-8', errors='replace').read())
        heads = list(_METHOD.finditer(src))
        body = {h.group(1): src[h.end(): heads[i + 1].start() if i + 1 < len(heads) else len(src)]
                for i, h in enumerate(heads)}
        reach, todo = {'.init'}, ['.init']
        while todo:
            for c in _CALL.findall(body.get(todo.pop(), '')):
                if c not in reach:
                    reach.add(c)
                    todo.append(c)
        init_src = '\n'.join(body.get(m, '') for m in reach)
        run_src = '\n'.join(v for k, v in body.items() if k not in reach)
        for t in tl:
            tn = t['name']
            if t.get('rows'):
                continue
            # Only an .init() call that actually scaffolds rows (addRow/setRows) counts as .init()
            # structure - self$results$correlation$setVisible(FALSE) in .init() does not (2026-09-16
            # jjstatsplot linechart::correlation had setVisible(FALSE) in .init() and hid from this check).
            init_adds = bool(re.search(r'%s\s*\$(?:addRow|setRows)\s*\(' % re.escape(tn), init_src))
            if not init_adds:
                for iv in set(re.findall(r'(\w+)\s*<-\s*self\$results(?:\$\w+)*\$%s\b' % re.escape(tn), init_src)):
                    if re.search(r'\b%s\s*\$(?:addRow|setRows)\s*\(' % re.escape(iv), init_src):
                        init_adds = True
                        break
            if init_adds:
                continue
            keys = re.findall(r'%s\s*\$addRow\s*\(\s*rowKey\s*=\s*([^,\n]+)' % re.escape(tn), run_src)
            aliases = set(re.findall(r'(\w+)\s*<-\s*self\$results(?:\$\w+)*\$%s\b' % re.escape(tn), run_src))
            for v in aliases:
                keys += re.findall(r'\b%s\s*\$addRow\s*\(\s*rowKey\s*=\s*([^,\n]+)' % re.escape(v), run_src)
            if keys and all(re.match(r'\s*["\']', k) for k in keys):
                hits.append((name, '%s::%s (%d rows)' % (name, tn, len(keys))))
            elif len(keys) >= 3:
                # Counter-variable sequential addRow (`row_num <- 1; table$addRow(rowKey = row_num, ...);
                # row_num <- row_num + 1`) with >= 3 literal-labelled rows - 2026-09-16 jjstatsplot [LOW]
                # linechart::correlation had sequential addRow(rowKey = row_num) calls with literal
                # measure = .("...") labels, unlike a loop over computed bins (categorize::freqTable).
                # A row counts only when it is laid down UNCONDITIONALLY, at the brace depth where the
                # counter starts. A row inside an if/for below that is a finding that appears only when
                # the data produce it (checkdata::patterns, ihcheterogeneity::compartmentComparison:
                # 13 rows, none unconditional - both flagged until 2026-12-18), which section 6 leaves
                # in .run(). Two unconditional rows are enough when a third is conditional: the layout
                # is still mostly fixed (enhancedtwowayfrequency::associationMeasuresTable, a phi row
                # for 2x2 tables only). Blind to a block that tests an OPTION, not the data: as above.
                counters = {k.strip() for k in keys if re.fullmatch(r'[A-Za-z_]\w*', k.strip())}
                if len(counters) == 1:
                    c = next(iter(counters))
                    if re.search(r'\b%s\s*<-\s*%s\s*\+\s*1\b' % (re.escape(c), re.escape(c)), run_src):
                        pat_names = '|'.join(re.escape(x) for x in ({tn} | aliases))
                        depth = lambda pos: run_src.count('{', 0, pos) - run_src.count('}', 0, pos)
                        starts = [m.start() for m in re.finditer(r'\b%s\s*<-\s*1L?\b' % re.escape(c), run_src)]

                        def unconditional(pos):
                            before = [x for x in starts if x < pos]
                            return not before or depth(pos) == depth(before[-1])
                        lit_rows = sum(
                            1 for m in re.finditer(
                                r'\b(?:%s)\s*\$addRow\s*\(\s*rowKey\s*=\s*%s\b' % (pat_names, re.escape(c)),
                                run_src)
                            if re.search(r'=\s*(?:\.\(\s*)?["\'][A-Za-z]', run_src[m.end(): m.end() + 220])
                            and unconditional(m.start())
                        )
                        if lit_rows >= 2:
                            hits.append((name, '%s::%s (%d counter rows)' % (name, tn, lit_rows)))
    ship = sorted(x for n, x in hits if _shipped(n))
    UNSHIPPED['init_row_structure'] = len(hits) - len(ship)
    if ship:
        WARN.append('%d shipped table(s) with a fixed row set built by addRow() in .run() - the '
                    'table appears empty and then restructures: %s' % (len(ship), ', '.join(cap(ship))))
    print('  fixed rows built in .run(): %d tables (%d shipped)' % (len(hits), len(ship)))


# British/American pairs seen mixed in one module's user-visible text (2026-10-23 OncoPath [LOW]).
_SPELLING = [('tumour', 'tumor'), ('analysed', 'analyzed'), ('colour', 'color'), ('behaviour', 'behavior'),
             ('centre', 'center'), ('randomis', 'randomiz'), ('normalis', 'normaliz'), ('summaris', 'summariz'),
             ('equalis', 'equaliz'), ('standardis', 'standardiz')]  # 2026-10-26 meddecide; not 'optimis': it matches 'optimism'


def check_label_case():
    """All-caps notice titles read as shouting and are harder to translate; the module's other
    notices are sentence case, as jmv's are (2026-10-23 OncoPath [LOW]: 34 of waterfall's 38).
    Spelling is American (project decision 2026-10-24); all five modules were swept the same day, so a
    British form in shipped text FAILs (section 12)."""
    hits = []
    text = []
    for p, i, s in _dot_literals():
        t = re.sub(r'<[^>]*>|\{[^}]*\}|%[-+ #0-9.]*[a-z]', ' ', s)
        text.append((p, t))
        words = re.findall(r'[A-Za-z]{2,}', t)
        if len(words) >= 2 and any(len(w) >= 5 for w in words) and all(w.isupper() for w in words):
            hits.append((p, '%s:%d "%s"' % (os.path.basename(p), i, s[:40])))
    ship = [x for p, x in hits if _file_shipped(p)]
    UNSHIPPED['label_caps'] = len(hits) - len(ship)
    # FAIL since 2026-10-24: 0 shipped in the umbrella and all five siblings after the cross-module sweep
    if ship:
        FAIL.append('%d shipped all-caps .() strings (notice titles are sentence case): %s'
                    % (len(ship), ', '.join(cap(ship))))
    low = ' '.join(t for p, t in text if _file_shipped(p)).lower()
    for p in glob.glob('jamovi/*.a.yaml') + glob.glob('jamovi/*.r.yaml'):
        if _shipped(os.path.basename(p).split('.')[0]):
            low += ' ' + ' '.join(re.findall(r'^\s*(?:title|label|description):\s*(.+)$',
                                             open(p, encoding='utf-8').read(), re.M)).lower()
    # American spelling is the project convention (2026-10-24) and every module is swept, so any British
    # form in shipped text is a FAIL, not just a module that mixes both.
    british = [b for b, a in _SPELLING if re.search(r'\b' + b, low)]
    if british:
        FAIL.append('British spelling in shipped user-visible text (convention: American): %s' % ', '.join(british))
    print('  all-caps .() strings: %d (%d shipped); British spellings: %s'
          % (len(hits), len(ship), ', '.join(british) or 'none'))


def check_collapsebox_nested():
    """Variables first, then top-level CollapseBoxes. A CollapseBox inside a LayoutBox of
    always-open Label sections pushes the rest of the panel down when opened
    (2026-10-23 OncoPath [LOW], diagnosticmeta.u.yaml)."""
    hits = []
    for p in glob.glob('jamovi/*.u.yaml'):
        for top in (_safe_yaml(p) or {}).get('children') or []:
            if isinstance(top, dict) and any(d.get('type') == 'CollapseBox' for d in _dicts(top.get('children') or [])):
                hits.append(os.path.basename(p)[:-7])
                break
    ship = sorted(n for n in hits if _shipped(n))
    UNSHIPPED['collapsebox_nested'] = len(hits) - len(ship)
    # FAIL since 2026-10-24: 0 shipped in the umbrella and all five siblings after diagnosticmeta was regrouped
    if ship:
        FAIL.append('%d shipped panels nest a CollapseBox below the top level: %s' % (len(ship), ', '.join(cap(ship))))
    print('  nested CollapseBox: %d panels (%d shipped)' % (len(hits), len(ship)))


_FWD = re.compile(r'upcoming release|future release|coming soon|will be available|not yet available|'
                  r'planned for a future', re.I)


def check_forward_refs():
    """User-visible text must not point to an analysis or feature the user cannot find. The library
    listing shows the description, so "use the lesion-level analysis. It will be available in
    upcoming releases." sends the reader to an empty menu (2026-10-23 OncoPath [LOW]; section 27).
    Add the pointer back when the thing ships."""
    hits = []
    for p in glob.glob('jamovi/*.a.yaml') + glob.glob('jamovi/*.r.yaml') + ['jamovi/0000.yaml', 'DESCRIPTION', 'README.md']:
        if not os.path.exists(p):
            continue
        name = os.path.basename(p).split('.')[0]
        live = _shipped(name) if p.endswith(('.a.yaml', '.r.yaml')) else True
        for i, l in enumerate(open(p, encoding='utf-8', errors='replace'), 1):
            if _FWD.search(l) and not l.lstrip().startswith('#'):
                hits.append((live, '%s:%d' % (p, i)))
    for p, i, s in _dot_literals():
        if _FWD.search(s):
            hits.append((_file_shipped(p), '%s:%d' % (p, i)))
    ship = [x for live, x in hits if live]
    UNSHIPPED['forward_refs'] = len(hits) - len(ship)
    if ship:
        WARN.append('%d shipped user-visible strings promise something not yet released: %s'
                    % (len(ship), ', '.join(cap(ship))))
    print('  forward references: %d (%d shipped)' % (len(hits), len(ship)))


_TAG = re.compile(r'library-audit \d{4}-\d{2}-\d{2}')  # the tag, not prose about the tests


def check_review_breadcrumbs():
    """A library-audit tag is for the reviewer reading code. README/DESCRIPTION/NEWS.md are read by
    users, and NEWS.md is the GitHub release body; a test that REQUIRES a tag there makes the user
    files carry review bookkeeping to stay green (2026-10-23 OncoPath [LOW]). Test the claim
    the finding was about instead."""
    files = [f for f in ('README.md', 'README.Rmd', 'DESCRIPTION', 'NEWS.md')
             if os.path.exists(f) and _TAG.search(open(f, encoding='utf-8', errors='replace').read())]
    tests = []
    for p in sorted(glob.glob('tests/testthat/*.R')):
        for i, l in enumerate(open(p, encoding='utf-8', errors='replace'), 1):
            if 'library-audit' in l and 'grepl' in l and re.search(r'readme|desc|news', l, re.I):
                tests.append('%s:%d' % (os.path.basename(p), i))
    # FAIL since 2026-10-24: 0 in all six trees
    if files or tests:
        FAIL.append('review breadcrumbs in user-facing files %s; tests requiring one: %s'
                    % (files or 'none', ', '.join(cap(tests)) or 'none'))
    print('  review breadcrumbs: %d user-facing files, %d test assertions' % (len(files), len(tests)))


# ---- 2026-10-23 meddecide [HIGH..LOW] (round 8). Every class below passed every earlier check:
# the gate read meddecide 1.1.2 as "0 blocking" while the reviewer found 20 items. WARN until the
# shipped count is 0 in all five siblings (learn-targets.md section 4).

def _report(key, label, hits, warn, fail=False):
    """hits: (shipped?, text). Prints the count, WARNs on shipped hits (FAILs when `fail`: a class
    promoted once its shipped count reached 0 in all five modules), books the rest as debt."""
    ship = [x for live, x in hits if live]
    UNSHIPPED[key] = len(hits) - len(ship)
    if ship:
        (FAIL if fail else WARN).append('%d shipped %s: %s' % (len(ship), warn, ', '.join(cap(ship))))
    print('  %s: %d (%d shipped)' % (label, len(hits), len(ship)))


@functools.lru_cache(maxsize=None)
def _bodies(src):
    """{method name: body} for an R6 .b.R source with comments removed."""
    heads = list(_METHOD.finditer(src))
    return [(h.group(1), src[h.end(): heads[i + 1].start() if i + 1 < len(heads) else len(src)],
             src.count('\n', 0, h.end()) + 1) for i, h in enumerate(heads)]


@functools.lru_cache(maxsize=None)
def _uncommented(path, _stamp):
    return re.sub(r'(?m)^[ \t]*#.*$', '', open(path, encoding='utf-8', errors='replace').read())


def _b_sources():
    for p in sorted(glob.glob('R/*.b.R')):
        st = os.stat(p)     # the cache follows the file, so a changed or replaced one is read again
        yield p, os.path.basename(p)[:-4], _uncommented(os.path.abspath(p), (st.st_mtime_ns, st.st_size, st.st_ino))


def _options(name):
    return [o for o in (_safe_yaml('jamovi/%s.a.yaml' % name) or {}).get('options') or [] if isinstance(o, dict)]


# Methods whose HTML is help, not data - the reviewer exempts these explicitly (section 26).
_HELP_METHOD = re.compile(r'instruction|intro|welcome|guide|help|about|glossary|explan|tutorial|example|usecase|methodolog', re.I)


# A cell that splices anything but a translated literal is a computed value, whatever the method is called.
_DATA_CELL = re.compile(r'<t[dh]\b[^>]*>\s*\\?["\']\s*,\s*(?!\s|\.\(|\.fmt\(|jmvcore::format\(|["\'])')
# Captured console text, wherever it goes next (a variable, a helper's return value). dput()/str() write
# code or a log, and `x <- ...`, `{` and type = "message" silence a call rather than print an object.
_PRINTED = re.compile(r'capture\.output\(\s*(?!(?:utils::)?(?:dput|str)\(|[\w.$]+\s*<-|\{|invisible\(|type\s*=|file\s*=)')
_TOPLEVEL = re.compile(r'^(\.?[A-Za-z_][\w.]*)\s*<-\s*function\s*\(', re.M)


def _printed_on_purpose(name, method):
    src = open('R/%s.b.R' % name, encoding='utf-8', errors='replace').read()
    return bool(re.search(r'#\s*printed-output:\s*%s\s+\S' % re.escape(method), src))


def _styled_on_purpose(name, method):
    src = open('R/%s.b.R' % name, encoding='utf-8', errors='replace').read()
    m = re.search(r'#\s*styled-html:\s*%s\s.*\bbeside\s+(\w+)' % re.escape(method), src)
    return bool(m and re.search(r'results\$%s\b' % m.group(1), src))


def check_html_tables():
    """Tabular output drawn as <table> markup (or knitr::kable(format = "html")) loses the user's
    number format, the results theme, Copy as a grid, Copy Latex and screen readers (section 26).
    2026-10-23 meddecide [HIGH]: psychopdaROC confusion matrices, decisioncalculator summary grid,
    decisioncompare cross-tabs, lassologistic suitability check - exactly the four non-help
    methods this finds there. Help/explanation methods are exempt by NAME, not by markup.
    2026-11-20 jsurvival [HIGH] read 0 here against four site groups, through three blind spots:
    a method NAMED ...Guide that fills cells with computed values (now counted by its data cells),
    a file-level helper outside R/*.b.R (now scanned, shipped when a shipped analysis calls it),
    and a printed model object in a Preformatted (capture.output(print(x)) into setContent).
    2026-12-29 meddecide [HIGH]/[MEDIUM] read 0 against four analyses: the pattern wanted the print()
    inside the setContent() call, but psychopdaROC printed in a helper and the three kappa planners
    captured into a variable first. Any captured print counts now. Package output the user asks for,
    beside a Table that already holds the answer, is declared in the .b.R: `# printed-output: <method> <why>`.
    2026-12-31, user decision: a styled layout (finalfit, janitor) that stands beside a native Table with the same
    values is a feature: `# styled-html: <method> <why>, beside <table>`. The named table must be filled there."""
    hits = []
    b_src = {name: src for p, name, src in _b_sources()}
    for name, src in b_src.items():
        for meth, body, line in _bodies(src):
            k = len(re.findall(r'<table\b', body)) + len(re.findall(r'kable\([^)]*format\s*=\s*["\']html', body))
            if k and _HELP_METHOD.search(meth):
                k = len(_DATA_CELL.findall(body))
            if k and not _styled_on_purpose(name, meth):
                hits.append((_shipped(name), '%s::%s (%d)' % (name, meth, k)))
            if _PRINTED.search(body) and not _printed_on_purpose(name, meth):
                hits.append((_shipped(name), '%s::%s (printed)' % (name, meth)))
    for p in sorted(glob.glob('R/*.R')):
        if p.endswith(('.b.R', '.h.R')):
            continue
        src = re.sub(r'(?m)^[ \t]*#.*$', '', open(p, encoding='utf-8', errors='replace').read())
        heads = list(_TOPLEVEL.finditer(src))
        for i, h in enumerate(heads):
            body = src[h.end(): heads[i + 1].start() if i + 1 < len(heads) else len(src)]
            k = len(re.findall(r'<table\b', body))
            if k and not _HELP_METHOD.search(h.group(1)):
                call = re.compile(r'(?<![\w.])%s\(' % re.escape(h.group(1)))
                live = any(_shipped(n) for n, b in b_src.items() if call.search(b))
                hits.append((live, '%s::%s (%d)' % (os.path.basename(p), h.group(1), k)))
    _report('html_tables', 'HTML <table> outside help methods', hits,
            'methods draw a table as HTML or printed console text instead of a Table result')


def check_error_presentation():
    """jamovi greys a failed analysis and shows the error over the results; that needs the results
    to stay where they are (section 5). Two mechanical shapes from 2026-10-23 meddecide [MEDIUM]:
    an on.exit() that hides still-empty panels (it runs on every validation return), and panels
    blanked at the top of a method that then reject()s with no normal return in between.
    Measured in jmvcore 2.7.38: fromProtoBuf never restores visibility, so an imperative hide is
    not needed to undo anything; Html/Preformatted CONTENT is restored (stale), which is why
    clearing before a NORMAL early return stays correct - only blanking before reject() is flagged."""
    hits = []
    for p, name, src in _b_sources():
        for meth, body, line in _bodies(src):
            for m in re.finditer(r'on\.exit\(', body):
                depth, j = 1, m.end()                       # the on.exit() call's own argument only
                while j < len(body) and depth:
                    depth += (body[j] == '(') - (body[j] == ')')
                    j += 1
                if 'setVisible' in body[m.end(): j]:
                    hits.append((_shipped(name), '%s::%s on.exit hides' % (name, meth)))
            # clearing an onboarding panel (todo/welcome/instructions) once variables are set is not a blank
            b = re.search(r'(?<!todo)(?<!welcome)(?<!instructions)\$setContent\(\s*["\'](?:<div>\s*</div>)?["\']\s*\)', body)
            r = re.search(r'\breject\(', body)
            if b and r and b.start() < r.start() and 'return(' not in body[b.start(): r.start()]:
                hits.append((_shipped(name), '%s::%s blanks before reject()' % (name, meth)))
    _report('error_presentation', 'results hidden/blanked on a failure path', hits,
            'failure paths hide or blank results instead of letting reject() present the error')


def _u_walk(node, anc=()):
    if isinstance(node, dict):
        yield node, anc
        for v in node.values():
            if isinstance(v, (list, dict)):
                yield from _u_walk(v, anc + (node.get('type'),))
    elif isinstance(node, list):
        for v in node:
            yield from _u_walk(v, anc)


def check_variables_first():
    """Every variable role in the top VariableSupplier, optional ones greyed with enable:, as jmv's
    linreg does. 2026-10-23 meddecide [MEDIUM]: agreement had six suppliers inside collapsed boxes,
    decisioncurve one; decision/decisioncompare opened with a CollapseBox above the variables."""
    hits = []
    for p in sorted(glob.glob('jamovi/*.u.yaml')):
        name = os.path.basename(p)[:-7]
        top = (_safe_yaml(p) or {}).get('children') or []
        sup = [i for i, c in enumerate(top) if isinstance(c, dict) and c.get('type') == 'VariableSupplier']
        buried = sum(1 for d, anc in _u_walk(top) if d.get('type') == 'VariableSupplier' and 'CollapseBox' in anc)
        if buried:
            hits.append((_shipped(name), '%s (%d supplier(s) in a CollapseBox)' % (name, buried)))
        if sup and sup[0] > 0:
            hits.append((_shipped(name), '%s (%s before the variables)' % (name, top[0].get('type'))))
    _report('variables_first', 'variable boxes not first', hits, 'panels bury or postpone variable boxes')


def check_level_as_string():
    """A factor level typed as free text silently matches nothing on a typo; type: Level with a
    LevelSelector lists the levels (2026-10-23 meddecide [MEDIUM]: enhancedROC validationNegative,
    agreement specificPositiveCategory). Keyed on the option NAME, which is what a level is called.
    A LevelSelector lists the levels of ONE Variable option, and a Level is always a required
    argument of the R wrapper, so some labels cannot be a Level (one label shared by several
    reader columns; a label of an optional variable on an analysis that already has R callers).
    Such an option stays a String only if the backend rejects a label that matches nothing and
    lists the levels; say so with `# level-as-string: <why>` on a line above its `- name:`."""
    hits = []
    for p in sorted(glob.glob('jamovi/*.a.yaml')):
        name = os.path.basename(p)[:-7]
        lines = open(p, encoding='utf-8').read().split('\n')
        for o in _options(name):
            if o.get('type') == 'String' and re.search(r'(Positive|Negative|Level|Category|Class)$', o['name']):
                at = next((i for i, l in enumerate(lines) if re.match(r'\s*-\s*name:\s*%s\s*$' % re.escape(o['name']), l)), 0)
                if not any('level-as-string:' in l for l in lines[max(0, at - 3): at]):
                    hits.append((_shipped(name), '%s::%s' % (name, o['name'])))
    _report('level_as_string', 'factor levels typed as String', hits, 'String options name a factor level')


def check_number_list_strings():
    """A fixed number of numbers in one String loses the TextBox's own validation and min/max
    (2026-10-23 meddecide [MEDIUM]: enhancedROC partialRange, psychopdaROC treatmentThreshold, the
    kappaSize props). Open-ended lists have no native control and may stay: mark one with
    `# number-list: open-ended` on the line above its `- name:`."""
    hits = []
    for p in sorted(glob.glob('jamovi/*.a.yaml')):
        name = os.path.basename(p)[:-7]
        lines = open(p, encoding='utf-8').read().split('\n')
        for o in _options(name):
            d = str(o.get('default', ''))
            if o.get('type') == 'String' and re.fullmatch(r'\s*-?\d*\.?\d+(\s*[,;]\s*-?\d*\.?\d+){1,5}\s*', d):
                at = next((i for i, l in enumerate(lines) if re.match(r'\s*-\s*name:\s*%s\s*$' % re.escape(o['name']), l)), 0)
                if not any('number-list:' in l for l in lines[max(0, at - 3): at]):
                    hits.append((_shipped(name), '%s::%s' % (name, o['name'])))
    _report('number_list_strings', 'numbers entered as one String', hits,
            'String options hold a list of numbers (split into Number options, or mark open-ended)')


def check_default_guidance():
    """Help belongs to the empty state. 2026-10-23 meddecide [LOW]: cotest's showGuidance defaulted
    to true (no empty state, so the welcome sat above every result) and enhancedROC's instructions
    were never hidden. Flags a guidance Bool defaulting to true, and an instructions-like Html that
    is always visible and never setVisible()'d (decisioncurve is the model)."""
    hits = []
    for p in sorted(glob.glob('jamovi/*.r.yaml')):
        name = os.path.basename(p)[:-7]
        b = 'R/%s.b.R' % name
        src = open(b, encoding='utf-8', errors='replace').read() if os.path.exists(b) else ''
        for o in _options(name):
            if o.get('type') == 'Bool' and o.get('default') is True and \
                    re.search(r'guid|instruct|welcome|intro|tutorial', o['name'], re.I):
                hits.append((_shipped(name), '%s::%s default true' % (name, o['name'])))
        for d in _dicts(((_safe_yaml(p) or {}).get('items')) or []):
            n = str(d.get('name'))
            if d.get('type') == 'Html' and re.search(r'instruct|welcome|intro', n, re.I) and \
                    d.get('visible') in (None, True) and not re.search(r'\b%s\s*\$\s*setVisible' % re.escape(n), src):
                hits.append((_shipped(name), '%s::%s always shown' % (name, n)))
    _report('default_guidance', 'guidance shown on every run', hits, 'analyses show help above results by default')


def check_empty_preformatted():
    """A Preformatted that is never filled is a heading pretending to be content: Copy and Export
    treat it as output. A type: Group's title is the heading, and the Group hides itself with its
    children (2026-10-23 meddecide [LOW]: 15 agreement *Heading elements)."""
    hits = []
    for p in sorted(glob.glob('jamovi/*.r.yaml')):
        name = os.path.basename(p)[:-7]
        b = 'R/%s.b.R' % name
        src = re.sub(r'#[^\n]*', '', open(b, encoding='utf-8', errors='replace').read()) if os.path.exists(b) else ''
        for d in _dicts(((_safe_yaml(p) or {}).get('items')) or []):
            n = d.get('name')
            # filled directly, through [["name"]], or through a helper: item <- f("name"); item$setContent()
            if d.get('type') == 'Preformatted' and n and not re.search(
                    r'\$%s\s*\$\s*setContent|\[\[\s*["\']%s["\']\s*\]\]\s*\$\s*setContent' % (n, n), src) and \
                    not any('setContent(' in src[m.end(): m.end() + 300] for m in re.finditer(r'["\']%s["\']\s*\)' % n, src)):
                hits.append((_shipped(name), '%s::%s' % (name, n)))
    _report('empty_preformatted', 'Preformatted never filled', hits, 'Preformatted items are never filled (use a Group title)')


def check_setnote_errors():
    """An optional sub-analysis that cannot run is a WARNING notice naming it, not a footnote on an
    empty table (2026-10-23 meddecide [LOW]: about 30 in agreement; its own TODO said users 'see
    results that look fine until they spot the small note')."""
    hits = []
    for p, name, src in _b_sources():
        for m in re.finditer(r'setNote\(\s*["\'](?:error|err|fail\w*)["\']\s*,(?!\s*NULL\b)', src):
            hits.append((_shipped(name), '%s:%d' % (name, src.count('\n', 0, m.start()) + 1)))
    _report('setnote_errors', 'failures reported as table footnotes', hits, 'setNote("error") calls report a failed sub-analysis')


def check_uyaml_structure():
    """A ComboBox that repeats options: drifts from the .a.yaml (nogoldstandard listed them in a
    different order); a Title Case Label with no children is a heading that wraps nothing
    (psychopdaROC, 2026-10-23 meddecide [LOW])."""
    hits = []
    for p in sorted(glob.glob('jamovi/*.u.yaml')):
        name = os.path.basename(p)[:-7]
        for d in _dicts(_safe_yaml(p) or {}):
            if d.get('type') == 'ComboBox' and d.get('options'):
                hits.append((_shipped(name), '%s::%s options:' % (name, d.get('name'))))
            lab = str(d.get('label', ''))
            if d.get('type') == 'Label' and not d.get('children') and ' ' in lab and all(w[0].isupper() or w in _SMALL_WORDS for w in lab.split()):
                hits.append((_shipped(name), '%s "%s"' % (name, lab)))
    _report('uyaml_structure', 'duplicated ComboBox options / childless headings', hits, 'panel structure issues')


def check_plot_theme_option():
    """jamovi passes the user's chosen theme to every render function as ggtheme; a module-level
    theme option makes these plots disagree with the rest of the document (2026-10-23 meddecide
    [LOW]: enhancedROC plotTheme; section 23). Some plots have their own default look by design
    (user, 2026-12-18), so the default is not judged: a hit is a list with no jamovi choice at all."""
    def follows_jamovi(o):
        return any(isinstance(x, dict) and (x.get('name') == 'jamovi' or
                                            str(x.get('title', '')).startswith('jamovi (follow global)'))
                   for x in o.get('options', []))
    hits = [(_shipped(n), '%s::%s' % (n, o['name']))
            for n in sorted(os.path.basename(p)[:-7] for p in glob.glob('jamovi/*.a.yaml'))
            for o in _options(n) if o.get('type') == 'List' and re.search(r'theme', o['name'], re.I)
            and not follows_jamovi(o)]
    _report('plot_theme_option', 'module-level plot theme options', hits, 'plot theme List options without a "jamovi (follow global)" choice')


_R_NOTATION = re.compile(
    r'\b[a-z][\w.]*::[a-z][\w.]*'
    r'|\((?:[a-z]+[A-Z0-9][A-Za-z0-9]*)\)'
    r'|\b(?:theme|geom|scale)_[a-z0-9_]+\b'
)
# R implementation package names that should not appear in clinician-facing UI/result labels
# (2026-12-05 jjstatsplot [LOW]: ggpubr color palette, Balloon Plot (ggpubr), Default (theme_minimal)).
# "ggstatsplot" is intentionally excluded: the reviewer noted "ggstatsplot theme" names a
# recognisable visual style in a ggstatsplot wrapper.
_R_PKG_LABEL = re.compile(
    r'\b(?:ggpubr|ggalluvial|easyalluvial|RColorBrewer|visdat|ggdist|ggrain|ggforce|ggridges|ggplot2|cowplot|patchwork|'
    r'ggvenn|ggVennDiagram|UpSetR|ComplexUpset|arsenal|finalfit|gtsummary|tableone|'
    r'survminer|pROC|cutpointr|epiR|[Hh]misc|janitor|gtExtras)\b'
)
_UNACCENTED_EPONYM = re.compile(r"\bCramer'?s\s+V\b")


def check_label_notation():
    """Labels are for clinicians: no R function names (`psych::cohen.kappa`, `theme_minimal`),
    no R implementation package names (`(ggpubr)`, `ggpubr color palette`; `ggstatsplot` exempt),
    no argument names in brackets (`(kappa0)`), no verb that only toggles output ("Explain ..."),
    and eponyms in their possessive and accented form (`Fleiss' kappa`, `Cohen's kappa`,
    `Cram\\u00e9r's V`) (2026-10-23 meddecide [LOW], 2026-12-05 jjstatsplot [LOW]; section 12)."""
    hits = []
    for p in sorted(glob.glob('jamovi/*.[aur].yaml')):
        name = os.path.basename(p).split('.')[0]
        for i, l in enumerate(open(p, encoding='utf-8'), 1):
            m = re.match(r'\s*-?\s*(title|label|superTitle|content):\s*(.+)$', l)
            if not m:
                continue
            val = m.group(2)
            if (_R_NOTATION.search(val) or _R_PKG_LABEL.search(val)
                    or _UNACCENTED_EPONYM.search(val)
                    or (m.group(1) != 'content' and re.match(r'\s*["\']?Explain\b', val))):
                hits.append((_shipped(name), '%s:%d' % (os.path.basename(p), i)))
    for p, i, s in _dot_literals():
        if re.search(r'\b(?:Fleiss|Cohen)\s+kappa\b', s):
            hits.append((_file_shipped(p), '%s:%d' % (os.path.basename(p), i)))
    # Unaccented "Cramer's V" also appears in R string literals outside .() (2026-12-05 jjstatsplot
    # statsplot2.b.R:349,:354) as well as inside .() (OncoPath pathagreement.b.R:6105).
    for p in sorted(glob.glob('R/*.R')):
        base = os.path.basename(p)
        if base.endswith('.h.R') or base == '00jmv.R':
            continue
        src = open(p, encoding='utf-8', errors='replace').read()
        for t in _R_TOKEN.finditer(src):
            if t.group(0)[0] in '"\'' and _UNACCENTED_EPONYM.search(t.group(0)):
                line = src.count('\n', 0, t.start()) + 1
                hits.append((_file_shipped(p), '%s:%d' % (base, line)))
    _report('label_notation', 'R notation / package names / verb labels / eponyms', hits,
            'labels use R notation, R package names, verb toggles or non-possessive/unaccented eponyms')


_TEXT_NUM_FMT = re.compile(
    r'\b(value|val|mean|median|sd|se|iqr|min|max|stat|statistic|estimate|p|pvalue|p_value)\s*=\s*'
    r'((?:base::)?(?:format|formatC|sprintf|prettyNum|round|signif)\s*\(|private\$\.[A-Za-z_]*fmt[A-Za-z_]*\s*\()',
    re.I
)


def _table_col_types(r_path):
    """Map table_name -> {col_name: col_type} from a .r.yaml file."""
    r = _safe_yaml(r_path)
    if not r:
        return {}
    out = {}
    tl = []
    _tables(r, tl)
    for t in tl:
        cols = {}
        for c in (t.get('columns') or []):
            if isinstance(c, dict) and c.get('name'):
                cols[c['name']] = str(c.get('type', '')).lower()
        out[t['name']] = cols
    return out


def check_text_number_cells():
    """A number formatted in R ignores the user's number format, so the table disagrees with every
    other in the document (2026-10-23 meddecide [LOW]: agreement sample-size table; 2026-12-05
    jjstatsplot [LOW]: linechart and lollipop summary tables). Pass the raw number to a
    number/integer column. Scans multi-line setRow/addRow/setCell calls and custom private$.fmt*()
    helpers per method so a local `table <- self$results$...` alias in one method does not shadow
    another; skips columns explicitly declared type: number/integer in the target table."""
    hits = []
    for p, name, src in _b_sources():
        rp = 'jamovi/%s.r.yaml' % name
        tcols = _table_col_types(rp) if os.path.exists(rp) else {}
        for meth, body, base_line in _bodies(src):
            aliases = {}
            for am in re.finditer(r'\b([A-Za-z_]\w*)\s*<-\s*self\$results(?:\$\w+)*\$(\w+)\b', body):
                if am.group(2) in tcols:
                    aliases[am.group(1)] = am.group(2)
            for m in re.finditer(r'(?:([A-Za-z_]\w*)\$)?(setRow|addRow|setCell)\s*\(', body):
                target = m.group(1) or ''
                tname = target if target in tcols else aliases.get(target)
                depth, j = 1, m.end()
                while j < len(body) and depth:
                    depth += (body[j] == '(') - (body[j] == ')')
                    j += 1
                call = body[m.start(): j]
                fm = _TEXT_NUM_FMT.search(call)
                if not fm:
                    continue
                col = fm.group(1)
                fn_expr = fm.group(2).lower()
                rhs = call[fm.start():]
                if 'object.size' in rhs:
                    continue
                if re.search(r'sprintf\s*\(\s*["\'][^"\']*[\s(%/]', rhs):
                    continue
                if tname and col in tcols[tname]:
                    if tcols[tname][col] != 'text':
                        continue
                elif re.match(r'(?:base::)?(?:round|signif)\s*\(', fn_expr):
                    continue
                hits.append((_shipped(name), '%s:%d' % (name, base_line + body.count('\n', 0, m.start()))))
    _report('text_number_cells', 'numbers formatted into text cells', hits, 'cells receive R-formatted numbers', fail=True)


def check_notice_myths():
    """The 2025-11 claim that jmvcore::Notice cannot be serialised was retracted 2026-09-22 (the
    crash was Group$insert()); a comment still giving it as the reason to avoid Notice is read by
    the reviewer as our current position (2026-10-23 meddecide [LOW]: nogoldstandard.b.R:16-19)."""
    hits = []
    for p in sorted(glob.glob('R/*.R')):
        lines = open(p, encoding='utf-8', errors='replace').read().split('\n')
        for i, l in enumerate(lines):
            # 'protobuf' too: 2026-11-20 jsurvival [LOW] quoted "to avoid Notice protobuf issues", which read 0 here
            if l.lstrip().startswith('#') and re.search(r'seriali[sz]|protobuf', l, re.I):
                near = ' '.join(lines[max(0, i - 2): i + 3])
                if re.search(r'Notice', near) and not re.search(r'retract|corrected|fine|not about|never existed|fails identically', near, re.I):
                    hits.append((_file_shipped(p), '%s:%d' % (os.path.basename(p), i + 1)))
    _report('notice_myths', 'comments blaming Notice serialisation', hits, 'comments repeat the retracted Notice-serialisation claim')


_R_TOKEN = re.compile(r'#[^\n]*|"(?:\\.|[^"\\])*"|\'(?:\\.|[^\'\\])*\'|`[^`\n]*`', re.S)
_PROSE = re.compile(r"[A-Za-z][A-Za-z'/-]*(?: [A-Za-z(][A-Za-z'/().,;:-]*){3,}")
_R_OWNER = re.compile(r'^(?:[ \t]+(\.[A-Za-z_][\w.]*)[ \t]*=|(\.?[A-Za-z_][\w.]*)[ \t]*<-)[ \t]*function[ \t]*\(', re.M)


def check_untranslated_prose():
    """A run of four or more English words in a string literal that is not the argument of .() is
    text a translated module still shows in English (2026-11-20 jsurvival [LOW]: recode summary,
    explanation panels, section headings beside a full Turkish catalogue). Counted per function.
    Blind to: headings under four words, text built from single words, and .(x) on a non-literal
    (never extracted). For those run `Rscript --vanilla tools/i18n_scan_literals.R R/<file>.R`, which
    lists every English literal outside .() from the parse tree (2026-11-23 jsurvival: short labels
    in all nine analyses while this check read 0).
    Counts developer-only stop()/message() text too - read the list, don't sum it.
    A function whose English is not prose for the user (generated R code, identifiers compared in
    code, a fallback for callers with no translator) says so with `# i18n-exempt: <why>` in its body."""
    hits = []
    for p in sorted(glob.glob('R/*.R')):
        base = os.path.basename(p)
        if base.endswith('.h.R') or base == '00jmv.R':
            continue
        src = open(p, encoding='utf-8', errors='replace').read()
        heads = [(m.start(), m.group(1) or m.group(2)) for m in _R_OWNER.finditer(src)]
        exempt = {name for i, (pos, name) in enumerate(heads)
                  if re.search(r'#\s*i18n-exempt:', src[pos: heads[i + 1][0] if i + 1 < len(heads) else len(src)])}
        per, hi = {}, 0
        for t in _R_TOKEN.finditer(src):
            if t.group(0)[0] not in '"\'' or src[max(0, t.start() - 8): t.start()].rstrip().endswith('.('):
                continue
            text = re.sub(r'<style.*?</style>', ' ', t.group(0)[1:-1], flags=re.S)
            text = re.sub(r'<[^>]*>|\\[nt"\']', ' ', text)
            k = len(_PROSE.findall(re.sub(r'\s+', ' ', text)))
            if k:
                while hi < len(heads) and heads[hi][0] <= t.start():
                    hi += 1
                owner = heads[hi - 1][1] if hi else '<top>'
                per[owner] = per.get(owner, 0) + k
        for owner, k in sorted(per.items(), key=lambda kv: -kv[1]):
            if k >= 3 and owner not in exempt:
                hits.append((_file_shipped(p), '%s::%s (%d)' % (base[:-2].replace('.b', ''), owner, k)))
    _report('untranslated_prose', 'functions with English prose outside .()', hits,
            'functions build user-visible sentences that never reach the translation catalogue')


def check_reject_positional():
    """jmvcore::reject(formats, code = NULL, ...): a second POSITIONAL argument is `code`, not a
    value for the message, so reject("Unknown type: ", x) drops x (2026-11-20 jsurvival [INFO],
    multisurvival-formula.R). Use one .() template with {} placeholders, values after code =."""
    hits = []
    for p in sorted(glob.glob('R/*.R')):
        if p.endswith('.h.R'):
            continue
        src = open(p, encoding='utf-8', errors='replace').read()
        ms = _R_TOKEN.sub(lambda t: re.sub(r'[^\n]', ' ' if t.group(0)[0] == '#' else 'x', t.group(0)), src)
        for m in re.finditer(r'(?<![\w.$])(?:jmvcore::)?reject\(', ms):
            depth, j, last, args = 1, m.end(), m.end(), []
            while j < len(ms) and depth:
                ch = ms[j]
                depth += (ch in '([{') - (ch in ')]}')
                if ch == ',' and depth == 1:
                    args.append(ms[last:j])
                    last = j + 1
                j += 1
            args.append(ms[last:j - 1])
            named = [bool(re.match(r'\s*[\w.]+\s*=(?!=)', a)) for a in args]
            if named.count(False) >= 2 and not any(re.match(r'\s*code\s*=', a) for a in args):
                hits.append((_file_shipped(p), '%s:%d' % (os.path.basename(p), src.count('\n', 0, m.start()) + 1)))
    _report('reject_positional', 'reject() with a value in the code position', hits,
            'reject() calls pass a value as the second positional argument, which is `code`; the message loses it',
            fail=True)   # promoted 2026-11-22: 0 shipped in all five modules



def check_reject_swallowed():
    """A catch-all tryCatch(..., error = function(e) ...) around code that calls jmvcore::reject()
    turns the reject into "carry on": jamovi never enters its error state, the specific message is
    replaced or hidden, and .checkpoint() restarts (an error class too) are swallowed with it
    (CLAUDE.md; ClinicoPathDescriptives outlierdetection, 2026-11-27: a multivariate method's own
    reject() became a generic HTML panel on an analysis marked complete). Lists tryCatch blocks
    outside render functions whose expression calls reject() or a private method that does
    (transitively). Renderers are skipped: .run() has already rejected bad input there. A
    deliberate catch (a failed bootstrap replicate becoming NULL) says so in a comment and is
    re-read when this is promoted. A handler that re-raises (stop(e)) or rejects again is not a
    swallow and is not listed, nor is a call to a per-run cache wrapper the analysis also calls
    unguarded. Wrap only the third-party call."""
    hits = []
    for p, name, src in _b_sources():
        bodies = {n: b for n, b, _ in _bodies(src)}
        exprs = []                                    # (start, end) of each tryCatch's guarded expression
        for m in re.finditer(r'(?<![\w.])tryCatch\s*\(', src):
            depth, j = 1, m.end()
            while j < len(src) and depth:
                depth += (src[j] == '(') - (src[j] == ')')
                j += 1
            h = re.search(r',\s*error\s*=\s*function', src[m.end(): j - 1])
            exprs.append((m.end(), m.end() + h.start() if h else j - 1))
        # A per-run cache wrapper - `if (!private$.done) { private$.cache <- ...; private$.done <- TRUE }`
        # - rejects only on its first call. When the analysis also calls it outside every tryCatch,
        # later calls inside a handler return the cache and cannot reject (multisurvival .cleandata()
        # and .cox_model(), first called unguarded in .executeAnalysis(); check-module 2026-11-28).
        # ponytail: call ORDER is not checked - an unguarded call that runs after a guarded first one
        # still passes; add a call-graph walk from .run() if that shape ever appears.
        cached = set()
        for n, b in bodies.items():
            f = re.search(r'if\s*\(\s*!\s*(?:isTRUE\()?\s*private\$([\w.]+)', b)
            if f and re.search(r'private\$%s\s*<-\s*TRUE' % re.escape(f.group(1)), b) and any(
                    not any(a <= c.start() < z for a, z in exprs)
                    for c in re.finditer(r'private\$%s\s*\(' % re.escape(n), src)):
                cached.add(n)
        rej = {n for n, b in bodies.items() if re.search(r'(?<![\w.$])(?:jmvcore::)?reject\(', b)}
        grew = True
        while grew:
            grew = False
            for n, b in bodies.items():
                if n not in rej and any(re.search(r'private\$%s\s*\(' % re.escape(r), b)
                                        for r in rej - cached):
                    rej.add(n)
                    grew = True
        renderers = set(re.findall(r'renderFun:\s*(\.[\w.]+)', open('jamovi/%s.r.yaml' % name, encoding='utf-8').read())) \
            if os.path.exists('jamovi/%s.r.yaml' % name) else set()
        heads = [(h.start(), h.group(1)) for h in _METHOD.finditer(src)]
        for m in re.finditer(r'(?<![\w.])tryCatch\s*\(', src):
            depth, j = 1, m.end()
            while j < len(src) and depth:
                depth += (src[j] == '(') - (src[j] == ')')
                j += 1
            body = src[m.end(): j - 1]
            h = re.search(r',\s*error\s*=\s*function', body)
            if not h:
                continue
            expr = body[:h.start()]
            owner = ([n for st, n in heads if st < m.start()] or ['?'])[-1]
            if owner in renderers:
                continue
            # A handler that re-raises its own condition (stop(e)) or rejects again does not
            # swallow: it tidies up and jamovi still enters its error state (jjbarstats,
            # jjpiestats, jwaffle; check-module 2026-11-27).
            handler = body[h.start():]
            arg = re.match(r',\s*error\s*=\s*function\s*\(\s*([\w.]+)', handler)
            if arg and re.search(r'(?<![\w.])stop\(\s*%s\s*[,)]' % re.escape(arg.group(1)), handler) \
                    or re.search(r'(?<![\w.$])(?:jmvcore::)?reject\(', handler):
                continue
            via = sorted(r for r in rej - cached if re.search(r'private\$%s\s*\(' % re.escape(r), expr))
            if re.search(r'(?<![\w.$])(?:jmvcore::)?reject\(', expr):
                via.append('reject()')
            if via:
                hits.append((_file_shipped(p), '%s:%d %s (%s)' % (
                    os.path.basename(p), src.count('\n', 0, m.start()) + 1, owner, ', '.join(via[:2]))))
    _report('reject_swallowed', 'catch-all tryCatch around a reject() path', hits,
            'catch-all tryCatch blocks in .run() paths swallow a jmvcore::reject() (and .checkpoint()); '
            'wrap only the third-party call')

def check_render_state_and_data():
    """jamovi feeds a plot one of two ways: a summary in image$state, or requiresData: true and the
    rows read in the renderer. A renderer that does both pays twice - the rows are saved in the .omv
    and the dataset is read again on every redraw (2026-11-20 jsurvival [LOW]: five survival
    renderers ran the whole .getData() pipeline to recover one display name). Lists renderers of
    requiresData images that read $state and also load the dataset; a guard-only read
    (nrow(self$data) == 0) is a hit too - trace it, then drop the read or the state. A renderer on
    the data route whose state holds no rows (a flag, a version stamp, column names) says so with
    `# render-route: data - <what the state holds>` in its body."""
    hits = []
    for ry in sorted(glob.glob('jamovi/*.r.yaml')):
        name = os.path.basename(ry)[:-7]
        fns = set()

        def walk(n):
            if isinstance(n, dict):
                if n.get('type') == 'Image' and n.get('renderFun') and n.get('requiresData'):
                    fns.add(n['renderFun'])
                for v in n.values():
                    walk(v)
            elif isinstance(n, list):
                for v in n:
                    walk(v)
        walk(_safe_yaml(ry) or {})
        bp = 'R/%s.b.R' % name
        if not fns or not os.path.exists(bp):
            continue
        raw = open(bp, encoding='utf-8', errors='replace').read()
        declared = {meth for meth, body, line in _bodies(raw) if re.search(r'#\s*render-route:\s*data\b', body)}
        src = re.sub(r'(?m)^[ \t]*#.*$', '', raw)
        for meth, body, line in _bodies(src):
            if meth in fns and meth not in declared and re.search(r'\$state\b', body) and re.search(
                    r'private\$\.(?:getData|cleandata|cleanData|prepareData|getCleanData)\(|self\$data\b', body):
                hits.append((_shipped(name), '%s::%s' % (name, meth)))
    _report('render_state_and_data', 'renderers that read state and also load the dataset', hits,
            'renderers draw from image$state and still read the dataset; pick one route per plot')


def check_dead_remotes():
    """A Remotes: entry whose package is in neither Imports, Suggests, Depends nor LinkingTo is
    inert scaffolding (2026-08-18 and 2026-09-16 jjstatsplot [LOW]/[INFO]: gastonstat/arcdiagram
    remained in jjstatsplot/DESCRIPTION after arcdiagram was vendored; the 2026-08-20 response
    marked it DONE after grepping the umbrella DESCRIPTION instead of the sibling's)."""
    if not os.path.exists('DESCRIPTION'):
        return
    txt = open('DESCRIPTION', encoding='utf-8').read()

    def field(name):
        m = re.search(r'^%s:(.*?)(?=^\S+:|\Z)' % name, txt, re.M | re.S)
        return m.group(1) if m else ''

    declared = set()
    for fn in ('Imports', 'Suggests', 'Depends', 'LinkingTo'):
        for item in field(fn).split(','):
            pkg = re.sub(r'\(.*', '', item).strip()
            if pkg:
                declared.add(pkg)
    dead = []
    for item in re.split(r'[,\n]+', field('Remotes')):
        item = item.strip()
        if not item:
            continue
        if '=' in item:
            pkg = item.split('=', 1)[0].strip()
        else:
            tail = item.split('/')[-1].split('::')[-1]
            pkg = re.split(r'[@#]', tail)[0].strip()
        if pkg and pkg not in declared:
            dead.append('%s (%s)' % (item, pkg))
    if dead:
        WARN.append('%d Remotes: entries name a package not in Imports/Suggests/Depends (inert fetch; '
                    'remove once vendored or dropped): %s' % (len(dead), ', '.join(cap(dead))))
    print('  dead Remotes: %d' % len(dead))


def check_dotted_options():
    """A dot in an .a.yaml option name breaks JS property access (`ui.test.value` throws, forcing
    bracket lookups) and cannot be used in `.u.yaml` `enable:` binding expressions (2026-09-16
    jjstatsplot [LOW]: jjhistostats `test.value`, `conf.level`, `bf.message`). Use camelCase or
    snake_case in `.a.yaml` and map to R's dotted argument names at the call site.
    Blocking since the 2026-11-28 sweep found zero shipped hits in all five siblings and
    the umbrella; D/P/T analyses remain promotion debt rather than release blockers."""
    hits = [(_shipped(n), '%s::%s' % (n, o['name']))
            for n in sorted(os.path.basename(p)[:-7] for p in glob.glob('jamovi/*.a.yaml'))
            for o in _options(n)
            if '.' in str(o.get('name', ''))]
    _report('dotted_options', 'dotted option names in .a.yaml', hits,
            'option names contain a dot (breaks JS ui.<name> and .u.yaml enable: expressions)',
            fail=True)


# ---- 2026-12-05 jjstatsplot 1.1.9 (round 10) checks. WARN until swept to 0 across all five siblings.

def check_menu_icons():
    """The canonical jamovi/icon.svg is unused unless jamovi/0000.yaml declares it
    under `menuIcons:` keyed by exact menuGroup name (2026-12-05 jjstatsplot [LOW]: jamovi/icon.svg
    present, no menuIcons: key, plus duplicate inst/jamovi/icon.svg; all five siblings share this).
    Older jamovi versions ignore menuIcons:, so minApp does not need to change."""
    issues = []
    svgs = sorted(os.path.basename(p) for p in glob.glob('jamovi/*.svg'))
    inst_svgs = sorted(os.path.basename(p) for p in glob.glob('inst/jamovi/*.svg'))
    zz = _safe_yaml('jamovi/0000.yaml') or {}
    mi = zz.get('menuIcons')
    groups = {str((_safe_yaml(p) or {}).get('menuGroup', '')).strip()
              for p in glob.glob('jamovi/*.a.yaml') if _shipped(os.path.basename(p)[:-7])} - {''}
    has_ribbon_icon = 'icon.svg' in svgs
    if has_ribbon_icon and not isinstance(mi, dict):
        issues.append('jamovi/icon.svg exists but jamovi/0000.yaml has no menuIcons: mapping')
    elif isinstance(mi, dict):
        if has_ribbon_icon and groups and not any(
            grp in groups and os.path.normpath(str(icon)) == 'icon.svg' for grp, icon in mi.items()
        ):
            issues.append('no shipped menuGroup references jamovi/icon.svg in menuIcons:')
        for grp, icon in sorted(mi.items()):
            icon_path = os.path.join('jamovi', str(icon))
            if not os.path.exists(icon_path):
                issues.append('menuIcons[%s] points to missing jamovi/%s' % (grp, icon))
            else:
                svg_txt = open(icon_path, encoding='utf-8', errors='replace').read()
                if re.search(r'<script\b|xlink:href\s*=\s*["\']https?://|href\s*=\s*["\']https?://', svg_txt, re.I):
                    issues.append('jamovi/%s contains script or external reference' % icon)
            if groups and grp not in groups:
                issues.append('menuIcons key %r matches no shipped menuGroup (%s)' % (grp, ', '.join(sorted(groups))))
    dups = [f for f in inst_svgs if f in svgs]
    if dups:
        issues.append('duplicate icon in inst/jamovi/%s (keep only jamovi/%s)' % (dups[0], dups[0]))
    if issues:
        WARN.append('menuIcons / ribbon icon: %s' % '; '.join(issues))
    print('  menuIcons / ribbon icon: %d svg(s), %d issue(s)' % (len(svgs), len(issues)))


_BARE_SEV_SWITCH = re.compile(
    r'(?:ERROR|STRONG_WARNING|WARNING)\s*=\s*["\']\s*(?:ERROR|IMPORTANT WARNING|STRONG WARNING|IMPORTANT|WARNING)\s*:?\s*["\']'
)
_BARE_SEV_HTML = re.compile(
    r'<strong[^>]*>\s*(?:ERROR|STRONG WARNING|IMPORTANT WARNING|WARNING)\s*:?\s*</strong>'
)


# A notice panel is recognised by what it is called: its schema name, or the title the user reads.
# Until 2026-12-19 the check knew three names (`notices`, `warnings`, `analysisNotes`), so crosstable
# shipped two Html panels (`errorNotice`, `dataQualityNotice`) beside native banners and the module
# read "native 13". A panel that sits next to the table it qualifies is legitimate: say so in the
# .r.yaml with `# notice-panel: <item name> <why>` and it is no longer counted.
# ponytail: vocabulary on name and title; a panel with a neutral name and title (tableone's
# `assumptions`) still passes. Tracing what setContent() receives is the upgrade if that matters.
_NOTICE_NAME = re.compile(r'notice|warn|error|alert|caution|messages?$|^analysisNotes$', re.I)
_NOTICE_TITLE = re.compile(r'\b(?:warnings?|errors?|notices?|cautions?|alerts?|messages)\b', re.I)
_NOTICE_WAIVER = re.compile(r'#\s*notice-panel:\s*([A-Za-z_]\w*)')


def _notice_panels(name, src, kind):
    """Names of the `kind` (Html / Preformatted) results items of one analysis that carry errors or
    warnings, by name or title, and that the backend refers to (`$name` or a quoted "name")."""
    rp = 'jamovi/%s.r.yaml' % name
    if not os.path.exists(rp):
        return []
    waived = set(_NOTICE_WAIVER.findall(open(rp, encoding='utf-8', errors='replace').read()))
    out = []
    for d in _dicts(_safe_yaml(rp) or {}):
        nm = str(d.get('name') or '')
        if d.get('type') != kind or not nm or nm in waived or _HELP_METHOD.search(nm):
            continue
        if not (_NOTICE_NAME.search(nm) or _NOTICE_TITLE.search(str(d.get('title') or ''))):
            continue
        if re.search(r'\$%s\b|["\']%s["\']' % (re.escape(nm), re.escape(nm)), src) and nm not in out:
            out.append(nm)
    return out


def check_notice_channels():
    """Mixing notice mechanisms inside one module (Preformatted plain text, styled Html <div>,
    native jmvcore::Notice, and dual-channel analyses writing both warnings Html and notices
    Preformatted) gives users inconsistent warnings and duplicates renderer code, while bare
    severity labels ("ERROR: ", "IMPORTANT WARNING: ") bypass .() (2026-12-05 jjstatsplot [MEDIUM];
    section 13). Checks: (1) dual-channel analyses writing to two notice outputs; (2) bare English
    severity prefixes in notice renderers; (3) in a single-module tree (--root), mixing >=2 notice
    mechanisms across shipped analyses. A panel is found by name or title (_notice_panels)."""
    channels = {'native': [], 'preformatted': [], 'html': []}
    dual, bare = [], []
    for p, name, src in _b_sources():
        shipped = _shipped(name)
        has_nat = bool(re.search(r'jmvcore::Notice\$new|\.renderNativeNotices\s*\(', src))
        pre, html = _notice_panels(name, src, 'Preformatted'), _notice_panels(name, src, 'Html')
        has_pre, has_html = bool(pre), bool(html)
        if shipped:
            if has_nat:
                channels['native'].append(name)
            if has_pre:
                channels['preformatted'].append(name)
            if has_html:
                channels['html'].append(name)
        if (has_pre and has_html) or (has_nat and (has_pre or has_html)):
            dual.append((shipped, '%s (%s)' % (name, ', '.join((['native'] if has_nat else []) + pre + html))))
        for pat in (_BARE_SEV_SWITCH, _BARE_SEV_HTML):
            for m in pat.finditer(src):
                bare.append((shipped, '%s:%d' % (name, src.count('\n', 0, m.start()) + 1)))
    _report('notice_dual_channel', 'analyses using two notice channels at once', dual,
            'analyses write notices to two separate channels (standardise on one)')
    _report('notice_bare_severity', 'bare English severity prefixes in notice renderers', bare,
            'notice severity prefixes bypass .() (stay English in translated installs)')
    active = {k: len(v) for k, v in channels.items() if v}
    if FULL and len(active) > 1:
        WARN.append('module mixes %d notice presentations across shipped analyses (%s); standardise on '
                    'jmvcore::Notice or one shared helper (section 13)'
                    % (len(active), ', '.join('%s %d' % kv for kv in sorted(active.items()))))
    print('  notice channels (shipped): %s' % (', '.join('%s %d' % kv for kv in sorted(active.items())) or 'none'))


_SPLICE_CALL = re.compile(r'(?<![\w.$:@])(?:base::)?(paste0?|ifelse)\s*\(')
_SPLICE_TRANSLATION = re.compile(r'\.\s*\(\s*(.+?)\s*\)', re.S)
_SPLICE_SPRINTF = re.compile(r'(?:base::)?sprintf\s*\(\s*\.\s*\(')
_SPLICE_NAMED = re.compile(r'[\w.]+\s*=(?!=)')
_SPLICE_LINE_BREAK = re.compile(r'sep\s*=\s*(["\'])(?:\\[nr]|\r|\n)+\1')
_SPLICE_BLOCK_END = r'</(?:div|p|li|ol|ul|h[1-6]|table|dl|dt|dd)\s*>'
_SPLICE_COMPLETE = re.compile(r'[.!?](?:[)"\']|</[^>]+>)*\s*$|' + _SPLICE_BLOCK_END + r'\s*$', re.I)
_SPLICE_LAYOUT = re.compile(r'(?:base::)?paste0?\s*\(\s*["\']\s*'
                            r'(?:' + _SPLICE_BLOCK_END + r'|<br\s*/?>)', re.I)


def _splice_arguments(src, masked, open_end):
    """Read the direct arguments of a call using code with strings and comments masked."""
    depth, start = 1, open_end
    args = []
    for pos in range(open_end, len(masked)):
        char = masked[pos]
        depth += (char in '([{') - (char in ')]}')
        if (char == ',' and depth == 1) or depth == 0:
            args.append(src[start:pos].strip())
            start = pos + 1
        if depth == 0:
            return args
    return []


def _translated_splice_arg(arg):
    translated = _SPLICE_TRANSLATION.fullmatch(arg)
    if translated:
        literal = translated.group(1)
        if literal.startswith(('"', "'")) and _R_TOKEN.fullmatch(literal):
            return literal[1:-1]
    return None


def check_i18n_splices():
    """Translatable sentences assembled with paste(.('...'), x, .('...')), ifelse(..., .('word'), ...),
    or paste(.('<li>...'), x, sprintf(.('(%s ...)'))) carry no leading/trailing space inside .() and
    therefore read 0 under check_i18n_padding, yet still give translators disconnected fragments and
    broken word order (2026-12-05 jjstatsplot [LOW]: jjpiestats, lollipop, jjarcdiagram; section 9).
    Inspect direct arguments across lines. A complete first sentence, a literal separator, or a
    visible HTML/newline boundary is evidence that the call joins independent units."""
    hits = []
    for p in sorted(glob.glob('R/*.R')):
        base = os.path.basename(p)
        if base.endswith('.h.R') or base == '00jmv.R':
            continue
        src = open(p, encoding='utf-8', errors='replace').read()
        src = _R_TOKEN.sub(lambda t: ' ' * len(t.group()) if t.group().startswith('#') else t.group(), src)
        masked = _R_TOKEN.sub(lambda t: re.sub(r'[^\n]', 'x', t.group()), src)
        lines = set()
        for call in _SPLICE_CALL.finditer(masked):
            args = _splice_arguments(src, masked, call.end())
            if call.group(1) == 'ifelse':
                splice = any(re.fullmatch('[a-z]+', _translated_splice_arg(arg) or '') for arg in args[1:])
            else:
                if not args or any(_SPLICE_LINE_BREAK.fullmatch(arg) for arg in args):
                    continue
                fragments = [_translated_splice_arg(arg) for arg in args]
                splice = any(
                    before and after and fragments[i + 1] is None and middle
                    and not _SPLICE_COMPLETE.search(before)
                    and not _SPLICE_NAMED.match(middle)
                    and not _SPLICE_LAYOUT.match(middle)
                    and not (middle.startswith(('"', "'")) and _R_TOKEN.fullmatch(middle))
                    for i, (before, middle, after) in enumerate(zip(fragments, args[1:], fragments[2:]))
                )
                splice = splice or (call.group(1) == 'paste' and fragments[0]
                                    and not _SPLICE_COMPLETE.search(fragments[0])
                                    and any(_SPLICE_SPRINTF.match(arg) for arg in args[1:]))
            if splice:
                lines.add(src.count('\n', 0, call.start()) + 1)
        hits.extend((_file_shipped(p), '%s:%d' % (base, i)) for i in sorted(lines))
    _report('i18n_splices', '.() word-order splices (paste / ifelse-word)', hits,
            'sites splice .() fragments with paste() or single-word ifelse() (use one .() template with {})')


_PROPER_CTRL_WORDS = {
    'X', 'Y', 'Z', 'P', 'F', 'N', 'V', 'W', 'U', 'H', 'T', 'R', 'K', 'D', 'C', 'B', 'A', 'I', 'II', 'III', 'IV',
    'SD', 'SE', 'CI', 'IQR', 'DPI', 'URL', 'ID', 'IDs', 'CSV', 'HTML', 'PDF', 'SVG', 'PNG', 'AIC', 'BIC',
    'OR', 'HR', 'RR', 'PPV', 'NPV', 'LR', 'DOR', 'ROC', 'AUC', 'PR', 'PRC', 'NRI', 'IDI', 'ICC', 'CV', 'MCID',
    'VIF', 'PH', 'KM', 'RMST', 'CIF', 'GEE', 'GLMM', 'LMM', 'LCA', 'PCA', 'UMAP', 'TSNE', 'LOESS', 'LOWESS',
    'KDE', 'BF', 'MAD', 'ANOVA', 'ANCOVA', 'MANOVA', 'QQ', 'Q-Q', 'APA', 'JCO', 'NPG', 'AAAS', 'JAMA', 'NEJM',
    'WHO', 'RECIST', 'AJCC', 'TNM', 'IHC', 'HER2', 'TIL', 'DNA', 'RNA', 'SNP', 'ORs', 'HRs', 'CIs', 'SDs',
    'SEs', 'NA', 'NAs', 'NaN', 'Inf', 'SQL', 'JSON', 'YAML', 'XML', 'JS', 'CSS', 'UTF', 'ASCII',
    'Tukey', 'Welch', 'Games', 'Howell', 'Bonferroni', 'Holm', 'Hochberg', 'Hommel', 'Benjamini', 'Yekutieli',
    'Sidak', 'Dunn', 'Dunnett', 'Scheffe', 'Newman', 'Keuls', 'Student', 'Cohen', 'Hedges', 'Glass', 'Cramer',
    'Pearson', 'Spearman', 'Kendall', 'Fisher', 'McNemar', 'Cochran', 'Mantel', 'Haenszel', 'Friedman',
    'Kruskal', 'Wallis', 'Mann', 'Whitney', 'Wilcoxon', 'Shapiro', 'Wilk', 'Kolmogorov', 'Smirnov',
    'Anderson', 'Darling', 'Levene', 'Bartlett', 'Fligner', 'Killeen', 'Brown', 'Forsythe', 'Brunner',
    'Munzel', 'Yuen', 'Dwass', 'Steel', 'Critchlow', 'Fleiss', 'Gwet', 'Krippendorff', 'Bland', 'Altman',
    'Passing', 'Bablok', 'Deming', 'Lin', 'Kaplan', 'Meier', 'Nelson', 'Aalen', 'Cox', 'Breslow', 'Peto',
    'Prentice', 'Tarone', 'Ware', 'Harrington', 'Fleming', 'Fine', 'Gray', 'Harrell', 'Uno', 'Heagerty',
    'DeLong', 'Youden', 'Fagan', 'Bayes', 'Bayesian', 'Gaussian', 'Poisson', 'Weibull', 'Gompertz', 'Gamma',
    'Dirichlet', 'Cauchy', 'Laplace', 'Jeffreys', 'Bernoulli', 'Binomial', 'Monte', 'Carlo', 'Markov',
    'Gibbs', 'Metropolis', 'Hastings', 'Okabe', 'Ito', 'Viridis', 'Brewer', 'Lancet', 'Nature', 'Science',
    'Tableau', 'Usubutun', 'Benford', 'Lollipop', 'Raincloud', 'Waffle', 'Swimmer', 'Waterfall', 'Sankey',
    'Alluvial', 'Venn', 'UpSet', 'Google', 'GitHub', 'CRAN', 'ggplot2', 'ggpubr', 'ggstatsplot',
    'ggalluvial', 'visdat',
}


def _is_title_case_control(label):
    if not isinstance(label, str) or not label.strip():
        return False
    outside = re.sub(r'\([^)]*\)', '', label).strip()
    words = re.findall(r"[A-Za-z][A-Za-z0-9'-]*", outside)
    if not words:
        return False
    first_sub_caps = []
    if '-' in words[0]:
        parts = words[0].split('-')
        first_sub_caps = [p for p in parts[1:] if p and p[0].isupper() and not p.isupper() and p not in _PROPER_CTRL_WORDS]
    non_first = []
    for w in words[1:]:
        for part in w.split('-'):
            if part and part[0].isalpha():
                non_first.append(part)
    cap_nonproper = first_sub_caps + [
        w for w in non_first
        if w[0].isupper() and not w.isupper() and w not in _PROPER_CTRL_WORDS and w.rstrip("'s") not in _PROPER_CTRL_WORDS
    ]
    low_content = [
        w for w in non_first
        if w[0].islower() and w.lower() not in _SMALL_WORDS and w not in _PROPER_CTRL_WORDS
    ]
    return len(cap_nonproper) >= 1 and len(low_content) == 0


def check_control_sentencecase():
    """Individual UI controls (TextBox, ComboBox, CheckBox) use sentence case; only CollapseBox and
    TargetLayoutBox headings are Title Case (section 12). Crucially, a .u.yaml control with no
    explicit `label:` inherits `title:` from .a.yaml — the 2026-08-20 sweep fixed only explicit
    .u.yaml labels and left ~90 inherited .a.yaml titles in Title Case (2026-12-05 jjstatsplot
    [LOW]: advancedraincloud 25, jjscatterstats 18, jjcorrmat 14, jjdotplotstats 14, hullplot 10)."""
    hits = []
    for p in sorted(glob.glob('jamovi/*.u.yaml')):
        name = os.path.basename(p)[:-7]
        titles = {o['name']: o.get('title', '') for o in _options(name) if 'name' in o}
        n_bad = 0
        for d in _dicts(_safe_yaml(p) or {}):
            if d.get('type') in ('TextBox', 'ComboBox', 'CheckBox'):
                opt = d.get('name')
                lab = d.get('label')
                eff = lab if lab is not None else titles.get(opt, '')
                if _is_title_case_control(eff):
                    n_bad += 1
        if n_bad:
            hits.append((_shipped(name), '%s (%d)' % (name, n_bad)))
    _report('control_sentencecase', 'analyses with Title Case individual control labels', hits,
            'analyses have Title Case TextBox/ComboBox/CheckBox labels (check .a.yaml titles too; section 12)')


# ---- 2026-12-29 meddecide (round 11): every class below read 0 or had no check when the reviewer found it.

_INIT_SAFE_ITER = re.compile(r'self\$options\$\w+')


_FOR = re.compile(r'\bfor\s*\(\s*\w+\s+in\s+')


def _close(code, pos, pair):
    """Index just past the bracket that closes the one opened before `pos`."""
    d = 1
    for m in re.compile('[%s]' % re.escape(pair)).finditer(code, pos):
        d += 1 if m.group() == pair[0] else -1
        if not d:
            return m.end()
    return len(code)


def _reach(body, root):
    """Methods reachable from `root` through private$.method() calls, root included."""
    seen, todo = {root}, [root]
    while todo:
        for c in _CALL.findall(body.get(todo.pop(), '')):
            if c in body and c not in seen:
                seen.add(c)
                todo.append(c)
    return seen


_DATA_ITER = re.compile(r'head\(|\bmax_|max[A-Z]|levels|cluster', re.I)   # case lists, factor levels: from the data


def _option_iterator(expr, text):
    """TRUE when a for() iterates over something the options alone fix: an option, a name list held for
    the selected variables, or pairs of them."""
    src = r'names\((?:private\$\.)?\w*(?:Results|Vars|Predictors|Markers|List)\)|combn\(|(?:ncol|names)\(ratings\w*\)|\bn_raters\b'
    if _DATA_ITER.search(expr):
        return False
    if _INIT_SAFE_ITER.search(expr) or re.search(src, expr):
        return True
    for v in set(re.findall(r'[A-Za-z_]\w*', expr)) - {'seq_along', 'seq_len', 'length', 'nrow', 'ncol', 'names', 'unique', 'in'}:
        for m in re.finditer(r'\b%s\s*(?:<-|=)\s*([^\n]+)' % re.escape(v), text):
            if _INIT_SAFE_ITER.search(m.group(1)) or re.search(src, m.group(1)):
                return True
    return False


def check_option_rows_in_run():
    """One row per selected variable (or per pair) is known from the options, so it belongs in .init()
    (section 6). check_init_row_structure sees only literal and counter keys; this one looks at the
    loop: an addRow() outside .init()'s reach, inside a for() over an option or a per-variable list,
    on a table .init() never touches. Named by 2026-12-29 meddecide [MEDIUM] at 26 sites.
    ponytail: text-level; a list built through two helpers is missed. The runtime test
    (test-zzz-init-row-structure-runtime.R) is the proof."""
    hits = []
    for p, name, src in _b_sources():
        body = {m: b for m, b, _ in _bodies(src)}
        if '.run' not in body:
            continue
        init = _reach(body, '.init') if '.init' in body else set()
        init_src = '\n'.join(body.get(m, '') for m in init)
        found = set()
        for meth, text in body.items():
            if meth in init or '$addRow' not in text:
                continue
            code = _R_TOKEN.sub(lambda t: ' ' * len(t.group()) if t.group().startswith('#')     # brackets in strings
                                else t.group()[0] + 'x' * (len(t.group()) - 2) + t.group()[-1], text)  # do not nest
            loops = []
            for f in _FOR.finditer(code):
                j = _close(code, f.end(), '()')
                b = re.compile(r'\s*\{').match(code, j)
                if b:
                    loops.append((j, _close(code, b.end(), '{}'), text[f.end(): j - 1], f.start()))
            for a in re.finditer(r'([\w.$\[\]"]+)\s*\$addRow\s*\(', code):
                around = [(q, e) for lo, hi, e, q in loops if lo < a.start() < hi]
                if not around:
                    continue
                ref = text[a.start(1): a.end(1)]
                t = re.search(r'\$(\w+)$', ref)
                table = t.group(1) if t else (re.findall(r'\b%s\s*<-\s*self\$results(?:\$\w+)*\$(\w+)' % re.escape(ref), text) or [ref])[-1]
                if re.search(r'\b%s\b' % re.escape(table), init_src):
                    continue
                # every open loop must be fixed by the options; a literal list (`c("auc", ...)`) is
                if all(re.match(r'\s*c\(\s*["\']', e) or _option_iterator(e, text[:q]) for q, e in around):
                    found.add(table)
        if found:
            hits.append((_shipped(name), '%s (%s)' % (name, ', '.join(sorted(found)))))
    _report('option_rows_in_run', 'tables whose per-variable rows are added in .run()', hits,
            'analyses add one row per selected variable in .run() instead of .init() (section 6)', fail=True)


_WIPE = re.compile(r'\bitem\$clear\(\)|\$setState\(\s*NULL|\.deleteTableRows\(|\$deleteRows\(\)|\$setContent\(\s*["\'](?:<div>\s*</div>)?["\']\s*\)')
_REJECT = re.compile(r'(?<![\w.$])(?:jmvcore::)?reject\(')


def check_cleared_before_validation():
    """.run() that empties results and only then reaches a reject(): jamovi greys the previous results
    under the error, so they have to be there still (section 5). Reads .run() in order: a clearing
    write, or a private$.helper() that makes one, followed by a reject() or a helper that reaches one.
    Not a hit: a clearing block that returns, the `todo` panel and help panels, a validator that already
    passed before the first clearing, a helper named in `# late-reject: .helper <why it cannot refuse>`.
    The second rule finds a clearing just above a reject() in any method.
    (2026-12-29 meddecide [MEDIUM] at 5 sites; the first version of this check followed only helpers
    named clear/reset/valid/check and saw 24 of the 39 shipped analyses that did it.)
    ponytail: text order, not data flow; the *-refused-run-audit.R tests are the proof."""
    hits = []
    for p, name, src in _b_sources():
        body = {m: b for m, b, _ in _bodies(src)}
        run = body.get('.run')
        if not run:
            continue
        waived = set(re.findall(r'#\s*late-reject:\s*(\.[A-Za-z_][\w.]*)', open(p, encoding='utf-8', errors='replace').read()))
        rej = {m for m, b in body.items() if _REJECT.search(b)} - waived
        reach = functools.lru_cache(maxsize=None)(lambda m: frozenset(_reach(body, m)) if m not in waived else frozenset())
        wipe = {m for m, b in body.items() if _WIPE.search(b) and not _HELP_METHOD.search(m) and not reach(m) & rej}
        code = _R_TOKEN.sub(lambda t: ' ' * len(t.group()) if t.group().startswith('#')     # brackets in strings
                            else t.group()[0] + 'x' * (len(t.group()) - 2) + t.group()[-1], run)     # do not nest

        def leaves(pos):
            """The block around pos (inside .run()'s own braces) returns after it."""
            opened = []
            for i, c in enumerate(code[:pos]):
                if c == '{':
                    opened.append(i)
                elif c == '}' and opened:
                    opened.pop()
            return any(re.search(r'\breturn\(', code[pos: _close(code, o + 1, '{}')]) for o in opened[1:])

        calls = [(m.start(), m.group(1)) for m in _CALL.finditer(code)]
        w = [m.start() for m in _WIPE.finditer(run) if code[m.start()] != ' ' and 'todo' not in run[max(0, m.start() - 14): m.start()]]
        w = [x for x in w + [x for x, m in calls if m in wipe] if not leaves(x)]
        late = False
        if w:
            passed = set().union(*[reach(m) for x, m in calls if x < min(w)])
            late = any(m.start() > min(w) for m in _REJECT.finditer(code)) or \
                any(x > min(w) and (reach(m) & rej) - passed for x, m in calls)
        near = any(_WIPE.search(b[max(0, r.start() - 700): r.start()]) and
                   not re.search(r'\breturn\(|\belse\b|= function', b[max(0, r.start() - 700): r.start()][_WIPE.search(b[max(0, r.start() - 700): r.start()]).end():])
                   for b in body.values() for r in _REJECT.finditer(b))
        if late or near:
            hits.append((_shipped(name), name))
    _report('cleared_before_validation', 'results emptied in .run() before validation ends', hits,
            'analyses empty their results before the last validation, so an error shows over a blank pane (section 5)', fail=True)


def check_generic_error_text():
    """The message of stop()/reject() is what jamovi prints over the greyed results. "Validation failed"
    tells the reader nothing they can act on (2026-12-29 meddecide [LOW] decisioncompare, 12 sites)."""
    pat = re.compile(r'\b(?:stop|reject)\(\s*(?:jmvcore::)?(?:\.\(\s*)?["\'](?:(?:input |data |option )?validation (?:failed|error)|'
                     r'(?:an? )?(?:error|failed|invalid(?: input| data)?|analysis failed))[.!]?["\']', re.I)
    hits = []
    for p, name, src in _b_sources():
        n = len(pat.findall(src))
        if n:
            hits.append((_shipped(name), '%s (%d)' % (name, n)))
    _report('generic_error_text', 'errors that do not say what is wrong', hits,
            'analyses stop with a message that does not name the problem', fail=True)


def check_untitled_tables():
    """A Table with `title: ''` cannot be referred to once exported (2026-12-29 meddecide [LOW])."""
    hits = []
    for p in sorted(glob.glob('jamovi/*.r.yaml')):
        name = os.path.basename(p)[:-7]
        tl = []
        _tables(_safe_yaml(p) or {}, tl)
        bad = [t['name'] for t in tl if not str(t.get('title') or '').strip()]
        if bad:
            hits.append((_shipped(name), '%s (%s)' % (name, ', '.join(bad))))
    _report('untitled_tables', 'Table results with an empty title', hits, 'analyses have a Table without a title', fail=True)


def check_answer_without_table():
    """An analysis that prints numbers but declares neither a Table nor an Image has only text to copy
    (2026-12-29 meddecide [MEDIUM]: the three kappa planners)."""
    hits = []
    for p in sorted(glob.glob('jamovi/*.r.yaml')):
        name = os.path.basename(p)[:-7]
        kinds = {d.get('type') for d in _dicts(_safe_yaml(p) or {})}
        if kinds & {'Html', 'Preformatted', 'Text'} and not kinds & {'Table', 'Image'}:
            hits.append((_shipped(name), name))
    _report('answer_without_table', 'analyses whose only results are text', hits,
            'analyses give their answer only as text; add a results Table (section 26)', fail=True)


# One concept, one spelling per module. The first form of each row is the one we write.
_VARIANTS = [('cutoff', r'\bcut-?points?\b|\bcut-offs?\b'), ("Youden's index", r"\bYouden[ -][Ii]ndex\b")]


def check_term_variants():
    """2026-12-29 meddecide [LOW]: one concept in four spellings (cutoff, cutpoint, cut-off, cut-point), and
    "Youden index" beside "Youden's index". Reads the shipped msgids, i.e. everything a user sees."""
    p = 'jamovi/i18n/catalog.pot'
    if not os.path.exists(p):
        return
    msgs = _pot_msgids(p)
    for keep, pat in _VARIANTS:
        bad = [m for m in msgs if re.search(pat, m, re.I if keep == 'cutoff' else 0)]
        if bad and any(re.search(re.escape(keep), m, re.I) for m in msgs):
            WARN.append('%d strings spell "%s" another way in the same module (section 12): %s' % (
                len(bad), keep, ' | '.join(repr(b[:60]) for b in cap(bad, 3)[:6])))
        print('  strings not using "%s": %d' % (keep, len(bad)))


def check_boxed_status():
    """Status text in a coloured div beside native notices: say it once, as a Notice (section 13;
    2026-12-29 meddecide [LOW]: enhancedROC, kappaSizeCI, kappaSizePower). The box style is often kept in a
    variable or a one-line helper, so the style and the word are looked for within one method."""
    hits = []
    for p, name, src in _b_sources():
        for meth, body, _ in _bodies(src):
            if _HELP_METHOD.search(meth):
                continue
            if re.search(r'<div style=["\'\\]+[^>]*(?:border-left|border:)[^>]*>', body) and \
                    re.search(r'<b>["\']?,?\s*\.\(["\'](?:Note|Warning|Caution|Important|Error)|<(?:b|strong)>(?:Note|Warning|Caution|Important|Error)\b|Not Generated|Not Available', body):
                hits.append((_shipped(name), '%s::%s' % (name, meth)))
    _report('boxed_status', 'status messages drawn as coloured boxes', hits,
            'methods draw a note or warning as a styled <div> instead of a Notice (section 13)')


def check_run_length():
    """Over 1,000 lines nobody can see what runs before validation and what after
    (2026-12-29 meddecide [LOW]: five analyses). Lines of code, comments and blanks left out."""
    hits = []
    for p, name, src in _b_sources():
        for meth, body, _ in _bodies(src):
            n = sum(1 for l in body.split('\n') if l.strip())
            if meth == '.run' and n > 1000:
                hits.append((_shipped(name), '%s (%d)' % (name, n)))
    _report('run_length', '.run() over 1,000 lines', hits, 'analyses have a .run() of over 1,000 lines; split validate / compute / populate')


# FAIL for the classes that read 0 shipped in all five modules on 2026-12-31, WARN for the rest.
# --- 2026-12-29 OncoPath: what a results table and a panel look like to the person reading them ---

def _calls(body, names):
    """(position, text) of every balanced `<name>(...)` call in a method body."""
    for m in re.finditer(r'(?:%s)\s*\(' % names, body):
        depth, j = 1, m.end()
        while j < len(body) and depth:
            depth += (body[j] == '(') - (body[j] == ')')
            j += 1
        yield m.start(), body[m.start(): j]


def check_inert_formats():
    """dp:N and sf:N are accepted by the compiler and read by nobody: the client's column formatter tests
    for zto, pvalue, pc and log10, and decimals come from the user's Number format setting (read in the
    28.3, 28.13 and 29.0.1 clients). [LOW], 13 columns; our own tables guide taught them."""
    hits = []
    for p in sorted(glob.glob('jamovi/*.r.yaml')):
        name = os.path.basename(p)[:-7]
        for i, line in enumerate(open(p, encoding='utf-8', errors='replace'), 1):
            m = _FMT_LINE.match(line)
            if m and re.search(r'(?:^|,)\s*(?:dp|sf|pc):\d', m.group(1)):
                hits.append((_shipped(name), '%s:%d %s' % (name, i, m.group(1).strip())))
    for p in sorted(glob.glob('R/*.R')):   # a format handed to addColumn() from R never met the yaml scan (2027-01-01)
        base = os.path.basename(p)
        if base.endswith('.h.R'):
            continue
        for i, line in enumerate(open(p, encoding='utf-8', errors='replace'), 1):
            if re.search(r'["\'](?:[\w:]+,)*(?:dp|sf):\d+["\']', line.split('#')[0]):
                hits.append((_file_shipped(base), '%s:%d' % (base, i)))
    _report('inert_formats', 'column formats jamovi ignores (dp:N, sf:N)', hits,
            'columns ask for decimals with dp:/sf:, which jamovi ignores; remove the token (section 21)', fail=True)


# "95% CI", "Lower 95% limit" name a confidence level, not the unit of the column.
_PCT_LEVEL = re.compile(r'(?:\d|\{\w+\}|%s|%d)\s*%+\s*(?:\w+\s+)?(?:CI|CrI|HDI|PI|LoA|limits?|confidence|credible|prediction|interval|UI)\b', re.I)


def check_percent_titles():
    """A percentage column holds the unrounded proportion with `format: pc`; 82.5 under "Agreement %"
    ignores the user's number format ([LOW], pathagreement, diagnosticmeta, ihcheterogeneity). "Percent" and
    "Percentage" titles count too: four of the nine columns converted on 2026-12-31 had no % sign."""
    hits = []
    for p in sorted(glob.glob('jamovi/*.r.yaml')):
        name = os.path.basename(p)[:-7]
        tl = []
        _tables(_safe_yaml(p) or {}, tl)
        for t in tl:
            for c in t.get('columns') or []:
                title = str((c or {}).get('title') or '')
                if str(c.get('type', '')).lower() in ('number', 'integer') and re.search(r'%|\bpercent', title, re.I) \
                        and not _PCT_LEVEL.search(title) and 'pc' not in str(c.get('format') or '').split(','):
                    hits.append((_shipped(name), '%s::%s.%s' % (name, t['name'], c.get('name'))))
    _report('percent_titles', 'percentages stored as 82.5 under a "%" or "Percent" title', hits,
            'number columns are titled as percentages; store the proportion with format: pc (section 21)', fail=True)


# The whole cell is one rounded percentage. check_text_number_cells skips every format with a % sign,
# because "12 (34%)" is a legitimate text cell; this shape is not.
_PCT_CELL = re.compile(r'(\w+)\s*=\s*(?:if\s*\([^\n]*?\)\s*)?(?:sprintf\(\s*["\']%\.?\d*f\s?%%["\']|paste0\(\s*(?:round|sprintf|format)\([^()]*(?:\([^()]*\)[^()]*)*\)\s*,\s*["\']\s?%["\']\s*\))')


def check_text_percentages():
    """A cell that is nothing but a percentage, written as text ([LOW], waterfall person-time table)."""
    hits = []
    for p, name, src in _b_sources():
        text = {c for t in _table_col_types('jamovi/%s.r.yaml' % name).values() for c, kind in t.items() if kind == 'text'}
        for meth, body, _ in _bodies(src):
            cols = sorted(text & {m.group(1) for _, call in _calls(body, 'setRow|addRow|setCell')
                           for m in _PCT_CELL.finditer(call)})
            if cols:
                hits.append((_shipped(name), '%s::%s (%s)' % (name, meth, ', '.join(cols))))
    _report('text_percentages', 'percentages written as text cells', hits,
            'methods write a percentage as text; use a number column with format: pc (section 21)', fail=True)


_JOINED = re.compile(r'(?:colnames|names)\(\s*([\w.$]+)\s*\)\s*,\s*\1\s*\[\s*\w+\s*,\s*\]')


def check_joined_counts():
    """`paste(colnames(tab), tab[i, ], sep = ": ", collapse = ", ")` puts a row of a cross-tabulation into
    one text cell ([MEDIUM], pathagreement): no diagonal to read, and text when pasted into Excel."""
    hits = []
    for p, name, src in _b_sources():
        for meth, body, _ in _bodies(src):
            if any('collapse' in c and _JOINED.search(c) for _, c in _calls(body, r'(?<![\w.])paste0?')):
                hits.append((_shipped(name), '%s::%s' % (name, meth)))
    _report('joined_counts', 'cross-tabulation rows joined into one cell', hits,
            'methods join a row of counts into one text cell; add one integer column per level (section 26)', fail=True)


# the analysis's own copy of the rows; a local frame is judged by check_state_payload
_DATA_VALUE = re.compile(r'=\s*(?:self\$data\b|private\$\.\w*(?:data|matrix|cases)\w*\b(?!\s*\())')


def check_shared_plot_state():
    """The same state handed to many plots is saved in the .omv once per plot ([LOW], pathagreement: two
    copies of the ratings in each of 13 plots). Two shapes: setState(x) in a loop over image names, and
    three or more setState(x) of one variable in a method. `# state-payload: <why>` waives a site."""
    hits = []
    for p in sorted(glob.glob('R/*.b.R')):
        name = os.path.basename(p)[:-4]
        src = open(p, encoding='utf-8', errors='replace').read()
        for meth, raw, _ in _bodies(src):
            if 'state-payload:' in raw:
                continue
            body = re.sub(r'(?m)^[ \t]*#.*$', '', raw)
            loop = [m.group(2) for m in re.finditer(
                r'for\s*\(\s*(\w+)\s+in\b[^\n]*\)\s*\{?\s*(?:if\s*\([^\n]*\)\s*\{?\s*)?'
                r'self\$results(?:\$\w+)*\[\[\s*\1\s*\]\]\$setState\(\s*([A-Za-z_][\w.]*)\s*\)', body)
                if m.group(2) != 'NULL']
            args = re.findall(r'\$setState\(\s*([A-Za-z_][\w.]*)\s*\)', body)
            many = {a for a in args if a not in ('NULL', 'FALSE', 'TRUE') and args.count(a) >= 3}
            # A few numbers or names shared by several plots cost nothing; rows of the dataset do.
            heavy = [v for v in sorted(set(loop) | many)
                     for m in [re.search(r'(?<![\w.$])%s\s*(?:<-|=)\s*list(?=\()' % re.escape(v), body)] if m
                     and _DATA_VALUE.search(next(_calls(body[m.end() - 4:], 'list'))[1])]
            if heavy:
                hits.append((_shipped(name), '%s::%s (%s)' % (name, meth, ', '.join(heavy))))
    _report('shared_plot_state', 'one state given to several plots', hits,
            'methods give several plots the same state, saved once per plot; store what each one draws (section 17)', fail=True)


def check_typed_columns():
    """A String option that asks for the name of a column: `type: Variable` in a one-item box cannot be
    mistyped ([MEDIUM], five options of pathagreement). A reader that is already in another box needs
    `persistentItems: true` on the supplier."""
    asks = re.compile(r'\b(?:column|variable) name\b', re.I)
    creates = re.compile(r'\bnew\b|comput|separat|added to the data', re.I)      # names a column to create, or how to split names
    hits = []
    for p in sorted(glob.glob('jamovi/*.a.yaml')):
        name = os.path.basename(p)[:-7]
        for o in _options(name):
            d, title = o.get('description'), str(o.get('title') or '')
            d = ' '.join(map(str, d.values())) if isinstance(d, dict) else str(d or '')
            if o.get('type') == 'String' and (asks.search(title) or re.search(r'\bexact (?:column |variable )?name\b', d, re.I)) \
                    and not creates.search(title + ' ' + d):
                hits.append((_shipped(name), '%s::%s' % (name, o['name'])))
    _report('typed_columns', 'columns named in a text box', hits,
            'String options ask for a column name; use type: Variable (section 12)', fail=True)


def check_twin_titles():
    """Two tables, or two plots, side by side whose titles match apart from a plural: "Diagnostic Style Group
    Summary" and "Diagnostic Style Groups Summary" ([LOW]). A table and its plot may share a title."""
    def lists(node):
        if isinstance(node, dict):
            if isinstance(node.get('items'), list):
                yield node['items']
            for v in node.values():
                yield from lists(v)
        elif isinstance(node, list):
            for v in node:
                yield from lists(v)
    hits = []
    for p in sorted(glob.glob('jamovi/*.r.yaml')):
        name = os.path.basename(p)[:-7]
        for items in lists(_safe_yaml(p) or {}):
            seen = {}
            for it in items:
                title = str(it.get('title') or '') if isinstance(it, dict) else ''
                if it and title.strip() and it.get('type') in ('Table', 'Image'):
                    key = (it['type'], re.sub(r's\b', '', re.sub(r'\W+', ' ', title.lower())).strip())
                    if key in seen:
                        hits.append((_shipped(name), '%s (%s, %s)' % (name, seen[key], it['name'])))
                    seen.setdefault(key, it['name'])
    _report('twin_titles', 'tables or plots with the same title', hits,
            'pairs of results have the same title apart from a plural; say how they differ', fail=True)


def check_panel_text():
    """Panel labels are one line of text: no "Step 1:" numbering (sections are optional and move) and no
    table laid out with | and spaces ([LOW], pathagreement)."""
    hits = []
    for p in sorted(glob.glob('jamovi/*.u.yaml')):
        name = os.path.basename(p)[:-7]
        for d, _ in _u_walk((_safe_yaml(p) or {}).get('children') or []):
            label = str(d.get('label') or '')
            if re.match(r'\s*(?:Step|Phase|Part)\s+\d+\b', label) or ('|' in label and '\n' in label.strip()):
                hits.append((_shipped(name), '%s "%s"' % (name, re.sub(r'\s+', ' ', label)[:40])))
    _report('panel_text', 'numbered sections or tables in panel labels', hits,
            'panel labels number a step or hold a table', fail=True)


# --- 2026-12-29 jjstatsplot: results that vanish, choices nobody can read, rows that arrive late ---

_HIDE = re.compile(r'\b(\w+)\$setVisible\(\s*(?:visible\s*=\s*)?FALSE\s*\)')
_REFUSES = re.compile(r'(?<![\w.$])(?:jmvcore::)?reject\(')


def check_hidden_plots():
    """A plot or table the user asked for that the code hides again: a refused run then leaves an empty pane
    instead of the greyed results ([MEDIUM], jjwithinstats .clearResults(); raincloud pairwise table).
    `visible:` in the .r.yaml decides from the options. check_error_presentation read 0: it wants the hiding
    and the reject() in one method. A reason to hide that only the data can give is declared in the .b.R:
    `# hidden-result: <item> <why>`."""
    hits = []
    for p, name, src in _b_sources():
        r = _safe_yaml('jamovi/%s.r.yaml' % name) or {}
        kinds = {d.get('name') for d in _dicts(r) if d.get('type') in ('Image', 'Table')}
        said = set(re.findall(r'#\s*hidden-result:\s*(\w+)\s+\S', open(p, encoding='utf-8', errors='replace').read()))
        found = set()
        for meth, body, _ in _bodies(src):
            alias = dict(re.findall(r'\b(\w+) *<- *self\$results(?:\$\w+)*\$(\w+)', body)) if _HIDE.search(body) else {}
            found |= {alias.get(t, t) for t in _HIDE.findall(body)} & kinds
        found -= said
        if found:
            hits.append((_shipped(name), '%s (%s)' % (name, ', '.join(sorted(found)))))
    _report('hidden_plots', 'plots or tables hidden from code', hits,
            'analyses hide a plot or table with setVisible(FALSE); declare visible: in the .r.yaml (section 5)', fail=True)


def _choices(o):
    return [c for c in o.get('options') or [] if isinstance(c, dict)]


# Product names and codes that are written in lower case or are the choice itself.
_LOWER_OK = re.compile(r'^(?:jamovi|ggplot2|ggpubr|gg\w+|gdoc|viridis\w*|magma|plasma|inferno|cividis|turbo|npg|aaas|nejm|lancet|jama|jco|ucscgb|'
                       r'd3|locuszoom|igv|uchicago|startrek|tron|futurama|rickandmorty|simpsons|p\b|n\b|k\b|r\b|z\b|t\b|x\b|y\b|h\b|iPhone)', re.I)


def check_raw_choices():
    """A list item whose title is the value R receives (`biased`, `everything`, `fdr`): the reader has to know
    the argument to choose ([MEDIUM], four analyses). `name:` stays, `title:` is a choice in words."""
    hits = []
    for p in sorted(glob.glob('jamovi/*.a.yaml')):
        name = os.path.basename(p)[:-7]
        for o in _options(name):
            if o.get('hidden') or o.get('type') not in ('List', 'NMXList'):
                continue
            raw = [str(c.get('title', c.get('name'))) for c in _choices(o)
                   if re.match(r'[a-z]', str(c.get('title', c.get('name')))) and not _LOWER_OK.match(str(c.get('title', c.get('name'))))]
            raw += [str(c) for c in o.get('options') or [] if isinstance(c, str) and re.match(r'[a-z]', c) and not _LOWER_OK.match(c)]
            if raw:
                hits.append((_shipped(name), '%s.%s (%s)' % (name, o.get('name'), ', '.join(raw[:3]))))
    _report('raw_choices', 'lists whose items are R argument values', hits,
            'lists show R argument values instead of choices in words (section 12)', fail=True)


def check_divider_choices():
    """A divider is an ordinary list item: a user can pick "--- Prism palettes ---" ([LOW], raincloud)."""
    hits = []
    for p in sorted(glob.glob('jamovi/*.a.yaml')):
        name = os.path.basename(p)[:-7]
        for o in _options(name):
            for c in _choices(o):
                if re.match(r'\s*[-=_*\u2013\u2014\u2500]{2,}', str(c.get('title') or '')) or re.match(r'separator|divider', str(c.get('name') or ''), re.I):
                    hits.append((_shipped(name), '%s.%s "%s"' % (name, o.get('name'), c.get('title'))))
    _report('divider_choices', 'divider lines that can be selected', hits,
            'lists hold a divider the user can select; remove it (section 12)', fail=True)


_CONTROL = {'CheckBox', 'TextBox', 'ComboBox', 'RadioButton', 'VariablesListBox', 'LevelSelector'}
_STOP = {'the', 'a', 'an', 'of', 'for', 'and', 'or', 'to', 'in', 'plot', 'options', 'option', 'settings', 'setting', 'show', 'add', 'type', 'selection'}


def _words(s):
    return {re.sub(r's$', '', w) for w in re.findall(r'[a-z]+', re.sub(r'\(.*?\)', '', str(s)).lower())} - _STOP


def check_label_repeats_control():
    """A Label around one control that says its name again: "Hull Transparency" above "Hull transparency" makes the
    panel twice as long ([LOW], ten in hullplot). A Label is a heading for several controls (an Output control
    counts), or a sentence of guidance, which ends with a period."""
    hits = []
    for p in sorted(glob.glob('jamovi/*.u.yaml')):
        name = os.path.basename(p)[:-7]
        titles = {o.get('name'): o.get('title') for o in _options(name)}
        n = 0
        for d, _ in _u_walk((_safe_yaml(p) or {}).get('children') or []):
            if d.get('type') != 'Label':
                continue
            inside = [c for c, _ in _u_walk(d.get('children') or []) if c.get('type') in _CONTROL | {'Output'}]
            if len(inside) == 1 and not str(d.get('label')).rstrip().endswith('.') and _words(d.get('label')) & _words(inside[0].get('label') or titles.get(inside[0].get('name'))):
                n += 1
        if n:
            hits.append((_shipped(name), '%s (%d)' % (name, n)))
    _report('label_repeats_control', 'panels with a label that repeats its only control', hits,
            'panels wrap a control in a label that repeats its name (section 12)', fail=True)


_UNBOUNDED = re.compile(r'\b(?:means?|sds?|std|deviation|medians?|min|max|minimum|maximum|q[13]|iqr|statistic|chi|chisq|hazard|odds|ratio|hr|or|aic|bic|'
                        r'log.?lik\w*|likelihood|person|time|days|months|years|counts?|variance|z|t|f|df|effect size|q statistic|beta|slope|intercept)\b', re.I)
_BOUNDED = re.compile(r'\b(?:auc|agreement|kappa|icc|probabilit\w*|proportions?|f1|nb|sensitivity|specificity|accuracy|p)\b', re.I)
_CI_COL = re.compile(r'\b(?:ci|lower|upper|low|high|lcl|ucl)\b', re.I)


def check_zto_unbounded():
    """zto is for a value between 0 and 1: it fixes the decimals, so a mean of 0.0004 prints as 0.000
    ([LOW], jjridges mean, SD, statistic). 2026-12-31: the first sweep removed only dp:/sf: and left eleven `zto`.
    A quantity that does stay between 0 and 1 (the SE of an AUC) is declared in the .r.yaml:
    `# zto-bounded: <table>.<column> <why>`."""
    hits = []
    for p in sorted(glob.glob('jamovi/*.r.yaml')):
        name = os.path.basename(p)[:-7]
        said = set(re.findall(r'#\s*zto-bounded:\s*(\w+\.\w+)\s+\S', open(p, encoding='utf-8', errors='replace').read()))
        tl = []
        _tables(_safe_yaml(p) or {}, tl)
        for t in tl:
            estimate = False                                   # limits follow the estimate to their left
            for c in t.get('columns') or []:
                c = c or {}
                text = re.sub(r'(?<=[a-z])(?=[A-Z])|_', ' ', '%s %s' % (c.get('name'), c.get('title') or ''))
                f = str(c.get('format') or '').split(',')
                if not _CI_COL.search(text):
                    estimate = bool(_UNBOUNDED.search(text)) and not _BOUNDED.search(text)
                if estimate and 'zto' in f and 'pvalue' not in f and '%s.%s' % (t['name'], c.get('name')) not in said:
                    hits.append((_shipped(name), '%s::%s.%s' % (name, t['name'], c.get('name'))))
    _report('zto_unbounded', 'zto on columns that are not between 0 and 1', hits,
            'columns use zto for a quantity that can exceed 1 (section 21)', fail=True)


# One item per group: the label itself is computed ("<li><strong>", htmlEscape(group), ":</strong> ", n). And one item per
# measure: `.fmt(.("<strong>Density:</strong> {density}"), density = round(...))`.
_LI_GROUP = re.compile(r'<li>(?:<strong>|<b>)?["\']\s*,\s*(?!\s*(?:\.\(|\.fmt\(|["\']))[^\n"\']{1,80}?,\s*["\']\s*(?::\s*)?(?:</strong>|</b>)?\s*:')
_LI_LABEL = re.compile(r'\.\(["\'](?:<li>)?<(?:strong|b)>[^"\']{2,60}:</(?:strong|b)>\s*\{\w+\}')


def check_html_number_lists():
    """Numbers per group or per measure written as an HTML list instead of a Table: no number format, no copy as a
    grid ([MEDIUM], raincloud and hullplot outliers, jjarcdiagram network statistics). check_html_tables looks for
    <table>. Prose that quotes a figure is fine; items labelled by a group, or three or more
    label-and-value lines in one method, are a table. Sentences per group stay, declared: `# html-list: <method> <why>`."""
    hits, said = [], {}
    for p, name, src in _b_sources():
        said[name] = set(re.findall(r'#\s*html-list:\s*(\S+)\s+\S', open(p, encoding='utf-8', errors='replace').read()))
        for meth, body, _ in _bodies(src):
            if _HELP_METHOD.search(meth) or meth in said[name]:
                continue
            li = len(_LI_GROUP.findall(body))
            lab = [m for m in _LI_LABEL.finditer(body) if not re.search(r'(?:Warning|Notice|Message|Note)\((?:\s*\.fmt\()?\s*$', body[max(0, m.start() - 90): m.start()])]
            if '<li>' not in body:
                lab = []
            if li or len(lab) >= 3:
                hits.append((_shipped(name), '%s::%s (%d)' % (name, meth, li + len(lab))))
    _report('html_number_lists', 'numbers listed in HTML instead of a Table', hits,
            'methods list computed numbers in HTML instead of a Table (section 26)', fail=True)


_LEVEL_ITER = re.compile(r'levels\(|unique\(|\bsplit\(|combn\(|names\(\w*(?:groups|by_group|splits)\w*\)|\blvls\b|groups?\b|nrow\((?:res|tab|stats|summary|data|stats_df|rows)\w*\)')


def check_level_rows_in_run():
    """One row per level of a grouping variable (or per pair) is known in .init(): self$data has no rows there, but its
    factor levels ([MEDIUM], raincloud, hullplot, jjcorrmat, jjdotchart, jjridges). check_option_rows_in_run read 0
    because it treated levels as data. Rows that the computation decides are declared: `# rows-in-run: <table> <why>`."""
    hits = []
    for p, name, src in _b_sources():
        body = {m: b for m, b, _ in _bodies(src)}
        if '.run' not in body:
            continue
        init = _reach(body, '.init') if '.init' in body else set()
        said = set(re.findall(r'#\s*rows-in-run:\s*(\w+)\s+\S', open(p, encoding='utf-8', errors='replace').read()))
        found = set()
        for meth, text in body.items():
            if meth in init:
                continue
            for a in re.finditer(r'([\w.$\[\]"]+)\s*\$addRow\s*\(\s*(?:\n\s*)?rowKey\s*=\s*([\w.$\[\]]+)', text):
                loops = [f for f in re.finditer(r'\bfor\s*\(\s*(\w+)\s+in\s+([^\n]+)', text[:a.start()])]
                if not loops or not _LEVEL_ITER.search(loops[-1].group(2)):
                    continue
                ref = a.group(1)
                t = re.search(r'\$(\w+)$', ref)
                table = t.group(1) if t else (re.findall(r'\b%s\s*<-\s*self\$results(?:\$\w+)*\$(\w+)' % re.escape(ref), text) or [ref])[-1]
                laid_out = any(re.search(r'\b%s\b' % re.escape(table), body.get(m, '')) and re.search(r'\$addRow\(|\.layoutRows\(', body.get(m, ''))
                               for m in init)
                if table not in said and not laid_out:
                    found.add(table)
        if found:
            hits.append((_shipped(name), '%s (%s)' % (name, ', '.join(sorted(found)))))
    _report('level_rows_in_run', 'tables whose rows per group are added in .run()', hits,
            'analyses add one row per group in .run() instead of .init() (section 6)', fail=True)


# The amber and red fills the theme-safe palette gave to warning boxes (tools/theme_safe_html.py), and their hex forms.
_ALERT_BOX = re.compile(r'background(?:-color)?:\s*(?:rgba\((?:255, ?202, ?33|216, ?33, ?50|255, ?193, ?7|220, ?53, ?69)\b|#(?:fff3cd|f8d7da|ffebee|fff8e1|ffeaa7)\b)', re.I)


def check_warning_boxes():
    """A warning drawn as an amber or red panel, in a module whose other warnings are native notices ([MEDIUM],
    jjbetweenstats .storeDiagnostics(), advancedraincloud at five sites). check_boxed_status wants the word Warning
    inside <b>; the colour is the steadier sign. ponytail: help methods are exempt by name only."""
    hits = []
    for p, name, src in _b_sources():
        if 'renderNativeNotices' not in src and 'jmvcore::Notice' not in src:
            continue
        for meth, body, _ in _bodies(src):
            n = len(_ALERT_BOX.findall(body))
            if n and not _HELP_METHOD.search(meth):
                hits.append((_shipped(name), '%s::%s (%d)' % (name, meth, n)))
    _report('warning_boxes', 'warnings drawn as amber or red panels', hits,
            'methods draw a warning as a coloured panel beside the native notices (section 13)', fail=True)


def check_shared_option_titles():
    """One checkbox, three names ([LOW]: `originaltheme` was "ggstatsplot theme", "Original ggstatsplot theme" and
    "GGStatsPlot theme layer"). Compares the title of a Bool option that five or more shipped analyses share."""
    seen = {}
    for p in sorted(glob.glob('jamovi/*.a.yaml')):
        name = os.path.basename(p)[:-7]
        if _shipped(name):
            labels = {d.get('name'): d.get('label') for d, _ in _u_walk((_safe_yaml('jamovi/%s.u.yaml' % name) or {}).get('children') or [])}
            for o in _options(name):
                if o.get('type') == 'Bool' and not o.get('hidden'):
                    seen.setdefault(o['name'], {}).setdefault(str(labels.get(o['name']) or o.get('title')), []).append(name)
    same = lambda a, b: a != b and (_words(a) <= _words(b) or _words(b) <= _words(a))   # "Clinical summary" and "Chart summary" differ on purpose
    hits = [(True, '%s (%s)' % (k, ' | '.join(sorted(v)))) for k, v in sorted(seen.items())
            if sum(map(len, v.values())) >= 5 and any(same(a, b) for a in v for b in v)]
    _report('shared_option_titles', 'checkboxes with more than one name', hits,
            'checkboxes shared by five or more analyses have different names (section 12)')


def check_method_length():
    """A fix to one branch of a 550-line method cannot be checked against the others ([LOW]; six methods, 430 to 706
    lines, each longer than the round before). Code lines only; check_run_length covers .run() over 1,000."""
    hits = []
    for p, name, src in _b_sources():
        for meth, body, _ in _bodies(src):
            n = sum(1 for l in body.split('\n') if l.strip())
            if n > 350:
                hits.append((_shipped(name), '%s::%s (%d)' % (name, meth, n)))
    _report('method_length', 'methods over 350 lines', hits, 'methods are over 350 lines of code; split along their phases (section 18, round 13)', fail=True)


def _html_items(node, out):
    if isinstance(node, dict):
        if node.get('type') in ('Html', 'Preformatted') and node.get('name'):
            out.append(node)
        for k in ('items', 'template'):
            _html_items(node.get(k) or [], out)
    elif isinstance(node, list):
        for x in node:
            _html_items(x, out)
    return out


def check_undeclared_columns():
    """`columns: []` filled by addColumn() in .run() gives the table no columns until the run ends, and R users get
    column1, column2 ([MEDIUM], nine tables in six jsurvival analyses, 2027-01-01). Declare the columns in the
    .r.yaml; when the options decide them, add them in .init()."""
    hits = []
    for p, name, src in _b_sources():
        tl = []
        _tables((_safe_yaml('jamovi/%s.r.yaml' % name) or {}), tl)
        empty = [t['name'] for t in tl if not t.get('columns')]
        if not empty:
            continue
        body = {m: b for m, b, _ in _bodies(src)}
        init = '\n'.join(body[m] for m in (_reach(body, '.init') if '.init' in body else ()) if m in body)
        bad = [t for t in empty if not ('$addColumn(' in init and re.search(r'\b%s\b' % re.escape(t), init))]
        if bad:
            hits.append((_shipped(name), '%s (%s)' % (name, ', '.join(bad))))
    _report('undeclared_columns', 'tables that get their columns in .run()', hits,
            'tables have no columns in the .r.yaml and none added in .init() (section 32)', fail=True)


_RATIO = r'(?:HR|OR|RR|IRR|AUC|SHR|RMST|hazard ratio|odds ratio|risk ratio)'
_RATIO_TITLE = re.compile(r'\b%s\b.*(?:CI\b|variable|adjusted|stratified)|\(?95%% ?CI\)?$|^%s$' % (_RATIO, _RATIO), re.I)
_RATIO_CELL = re.compile(r'sprintf\(\s*(?:\.\()?["\']%\.\d[fg]\s?[(\[]%\.\d[fg]\s?(?:-|,|to|\\u2013)\s?%\.\d[fg]')


def check_combined_cells():
    """"1.45 (1.10-1.92, p=0.009)" in one text cell cannot be sorted, rounded by the user's setting or exported
    ([MEDIUM], the HR and OR tables of four jsurvival analyses). Estimate, limits and p are number columns; the
    combined text may stay behind a checkbox (`visible: (option)` on the column)."""
    hits = []
    for p, name, src in _b_sources():
        tl = []
        _tables((_safe_yaml('jamovi/%s.r.yaml' % name) or {}), tl)
        bad = ['%s.%s' % (t['name'], c.get('name')) for t in tl for c in t.get('columns') or []
               if str((c or {}).get('type', '')).lower() == 'text' and not c.get('visible')
               and (_RATIO_TITLE.search(str(c.get('title') or ''))
                    or re.search(r'(?:^|_)(?:lower|upper|lcl|ucl)$', str(c.get('name')), re.I))]
        for meth, body, _ in _bodies(src):
            if any(_RATIO_CELL.search(call) for _, call in _calls(body, 'setRow|addRow|setCell')):
                bad.append(meth)
        if bad:
            hits.append((_shipped(name), '%s (%s)' % (name, ', '.join(bad))))
    _report('combined_cells', 'estimate, interval and p-value in one text cell', hits,
            'tables put an estimate and its interval into one text cell (section 32)', fail=True)


# "Median time: {median} (IQR: {q1} to {q3})", "Sensitivity: {value}": a label and its number, one line each.
_LABEL_LINE = re.compile(r'\.\(\s*["\'][A-Z{][^"\'.;]{1,45}?: \{(?!method|desc|name|format|text|label)\w+\}[^"\'.]{0,45}["\']\s*\)')


def check_number_lines():
    """The main numbers of an analysis as text lines in an Html panel ([HIGH], timeinterval summary, oddsratio
    diagnosticMetrics). check_html_number_lists reads <li> items and bold labels only; these were plain
    "Label: {value}" strings joined with <br>. Four or more in one method are a table."""
    hits = []
    for p, name, src in _b_sources():
        for meth, body, _ in _bodies(src):
            n = len(_LABEL_LINE.findall(body))
            if n >= 4 and '<br>' in body:
                hits.append((_shipped(name), '%s::%s (%d)' % (name, meth, n)))
    _report('number_lines', 'main numbers as "label: value" text lines', hits,
            'methods print four or more "label: number" lines in a panel; use a Table (section 32)', fail=True)


_HELP_PANEL = re.compile(r'explan|understand|about|guid|background|assumption|interpret|methodolog|glossar|clinical|caveat|limitation|educat|report ?sentence|copy', re.I)


def check_always_panels():
    """A help or interpretation panel that no checkbox controls stands around every result (2026-12-29 CPD [LOW]:
    reportcat, five panels and no options; benford, two). `visible:` names an option, default off. An option of type
    Variable(s) or Level does not count: the panel then shows as soon as there are results. Start-up help that
    leaves once the variables are chosen (`length(x) == 0`, `length(x) < 2`) passes. A panel that appears only when the
    user's data has a problem is a caution: declare it with `# data-caution: <item> <why>` in the .r.yaml."""
    hits, src = [], {name: body for _, name, body in _b_sources()}
    for p in sorted(glob.glob('jamovi/*.r.yaml')):
        name = os.path.basename(p)[:-7]
        switches = {o.get('name') for o in _options(name) if o.get('type') in ('Bool', 'List', 'NMXList')}
        raw = open(p, encoding='utf-8').read()
        for it in _html_items((_safe_yaml(p) or {}).get('items') or [], []):
            if not _HELP_PANEL.search('%s %s' % (it['name'], it.get('title') or '')):
                continue
            if re.search(r'length\(\w+\) *(?:== *0|< *[12]\b)', str(it.get('visible') or '')) or \
                    re.search(r'^\s*# data-caution: *%s\s+\S' % re.escape(it['name']), raw, re.M):
                continue
            if it.get('visible') is False and not re.search(r'results\$%s\$setVisible\(TRUE\)' % re.escape(it['name']), src.get(name, '')):
                continue
            if not switches & set(re.findall(r'[A-Za-z_]\w*', str(it.get('visible') or ''))):
                hits.append((_shipped(name), '%s.%s' % (name, it['name'])))
    _report('always_panels', 'explanation panels without a checkbox', hits,
            'explanation or interpretation panels appear with every result; put each behind a checkbox, default off (section 26)', fail=True)


_NO_EFFECT = re.compile(r'superseded|(?<!\bit )has no effect(?! *(?:on|unless|when|if|for|in|while|with)\b)|does nothing|no longer (?:used|has)|always applied|kept (?:only )?(?:for|so that) (?:backward|compat|saved|old|scripts)', re.I)


def check_dead_controls():
    """A control that changes nothing, or that another one replaced (2026-12-29 CPD [LOW]: chisqposttest `excl`, alluvial
    `orient`). Take it out of the .u.yaml and set `hidden: true`; the option stays, so scripts and saved files load."""
    hits = []
    for p in sorted(glob.glob('jamovi/*.a.yaml')):
        name = os.path.basename(p)[:-7]
        shown = {d.get('name') for d, _ in _u_walk((_safe_yaml('jamovi/%s.u.yaml' % name) or {}).get('children') or [])}
        for o in _options(name):
            if o.get('name') in shown and _NO_EFFECT.search('%s %s' % (o.get('title') or '', json.dumps(o.get('description') or ''))):
                hits.append((_shipped(name), '%s.%s' % (name, o['name'])))
    _report('dead_controls', 'controls whose own text says they do nothing', hits,
            'controls have no effect or are replaced by another one; hide them (section 12)', fail=True)


def check_cell_lists():
    """A cross-tabulation with one row per cell (2026-12-29 CPD [LOW]: chisqposttest, nine rows for a 3 x 3 table). One column
    per level of the column variable, laid out in .init(), as jmv's conttables does."""
    hits = []
    for p in sorted(glob.glob('jamovi/*.r.yaml')):
        name, tables = os.path.basename(p)[:-7], []
        _tables((_safe_yaml(p) or {}).get('items') or [], tables)
        for t in tables:
            cols = ' '.join(str(c.get('name')) for c in t.get('columns') or [] if isinstance(c, dict))
            if re.search(r'\brow_?(?:level|cat\w*|label)\b', cols, re.I) and re.search(r'\bcol(?:umn)?_?(?:level|cat\w*|label)\b', cols, re.I):
                hits.append((_shipped(name), '%s.%s' % (name, t['name'])))
    _report('cell_lists', 'cross-tabulations with one row per cell', hits,
            'tables list one cell per row; put the column categories across the top (section 26)', fail=True)


def check_finished_tags():
    """`library-audit ... DONE` records process, not code (2026-12-29 CPD [INFO], 23 comments). When the finding is answered
    keep the explanation and drop the tag: tools/strip_audit_tags.py. DEFERRED and REJECTED stay."""
    import strip_audit_tags
    hits = []
    for p in sorted(glob.glob('R/*.R') + glob.glob('jamovi/*.yaml')):
        if not p.endswith('.h.R'):
            n = strip_audit_tags.strip(open(p, encoding='utf-8', errors='replace').read())[1]
            if n:
                hits.append((True, '%s (%d)' % (p, n)))
    _report('finished_tags', 'files with finished audit tags', hits,
            'files keep finished library-audit tags; run tools/strip_audit_tags.py --write (section 14)', fail=True)


if __name__ == '__main__':
    print('RELEASE GATE  %s\n' % ROOT)
    for fn in (check_versions, check_news, check_license, check_refs, check_clearwith, check_renderfun,
               check_artifacts, check_tame, check_visible_bang, check_entities,
               check_requires_data, check_render_private_state, check_bare_set_seed, check_unused_imports, check_dead_remotes, check_collapsebox_titlecase, check_control_sentencecase, check_dotted_options, check_i18n_padding, check_todo_comments, check_i18n_splices,
               check_i18n_catalog_scope, check_i18n_umbrella_sync, check_i18n_bracket, check_i18n_braced_escape,
               check_i18n_po_formats, check_notice_title_colour, check_notice_channels, check_menu_icons, check_min_app,
               check_column_formats, check_fabricated_stats, check_state_payload,
               check_description_newlines, check_issue_urls, check_dataset_descriptions,
               check_sentinel_insert, check_init_row_structure, check_label_case,
               check_collapsebox_nested, check_forward_refs, check_review_breadcrumbs,
               check_html_tables, check_error_presentation, check_variables_first, check_level_as_string,
               check_number_list_strings, check_default_guidance, check_empty_preformatted,
               check_setnote_errors, check_uyaml_structure, check_plot_theme_option,
               check_label_notation, check_text_number_cells, check_notice_myths,
               check_untranslated_prose, check_reject_positional, check_reject_swallowed,
               check_render_state_and_data, check_option_rows_in_run, check_cleared_before_validation,
               check_generic_error_text, check_untitled_tables, check_answer_without_table, check_term_variants,
               check_boxed_status, check_run_length,
               check_inert_formats, check_percent_titles, check_text_percentages, check_joined_counts,
               check_shared_plot_state, check_typed_columns, check_twin_titles, check_panel_text,
               check_hidden_plots, check_raw_choices, check_divider_choices, check_label_repeats_control,
               check_zto_unbounded, check_html_number_lists, check_level_rows_in_run, check_warning_boxes,
               check_shared_option_titles, check_method_length,
               check_always_panels, check_dead_controls, check_cell_lists, check_finished_tags,
               check_undeclared_columns, check_combined_cells, check_number_lines):
        try:
            fn()
        except Exception as e:
            FAIL.append('%s crashed: %s' % (fn.__name__, e))
    print()
    for w in WARN:
        print('  WARN  %s' % w)
    for f in FAIL:
        print('  FAIL  %s' % f)
    debt = sum(UNSHIPPED.values())
    if debt:
        print('\n  promotion debt (unshipped analyses, would FAIL if promoted): %s'
              % ', '.join('%s %d' % kv for kv in sorted(UNSHIPPED.items()) if kv[1]))
    print('\n%d blocking, %d advisory' % (len(FAIL), len(WARN)))
    sys.exit(1 if FAIL else 0)
