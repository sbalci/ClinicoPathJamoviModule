#!/usr/bin/env python3
"""Drop the bookkeeping tag of finished library-audit comments and keep the explanation.

    python3 tools/strip_audit_tags.py [--write] [--selftest] <root> [analysis ...]

`# library-audit 2026-12-29 X [LOW] DONE (same class): the rows ...` becomes `# The rows ...`; a comment that
only says what replaced what ("native Table instead of HTML <table>") goes. DEFERRED, PARTIAL, REJECTED and
NOT_APPLICABLE stay: they tell the next reviewer why the code is as it is. Reads R/ and jamovi/*.yaml.
"""
import pathlib, re, sys

TAG = re.compile(r"^(\s*#)\s*library-audit \d{4}-\d\d-\d\d [^\[\n]*\[[A-Z]+\](?:/\[[A-Z]+\])*(?P<rest>.*)$")
OPEN = re.compile(r"\b(DEFERRED|PARTIAL|REJECTED|NOT[_ ]APPLICABLE)\b")
GUIDE = re.compile(r"\s*\((?:review )?guide\s+(?:section|§)\s*\d+[^)]*\)|\s*\(guide §\d+[^)]*\)", re.I)
HISTORY = re.compile(r"((instead of|without) (HTML|printed|layout)|scaffold fixed rows)", re.I)


def strip(text):
    out, lines, n, i = [], text.split("\n"), 0, 0
    while i < len(lines):
        m = TAG.match(lines[i])
        if not m or OPEN.search(m["rest"].split(":")[0]):
            out.append(lines[i]); i += 1; continue
        n += 1
        rest = re.sub(r"^\s*(follow-up\b)?\s*(\([^)]*\))?\s*(DONE)?\s*(\([^)]*\))?\s*(follow-up\b\s*)?(\([^)]*\))?\s*:?\s*", "", m["rest"])
        block, i = [rest], i + 1
        while i < len(lines) and re.match(r"^\s*#\s{2,}\S", lines[i]) and not TAG.match(lines[i]):
            block.append(re.sub(r"^\s*#\s+", "", lines[i])); i += 1
        whole = GUIDE.sub("", " ".join(block)).strip()
        if not whole or (HISTORY.search(whole) and len(whole) < 170):
            continue
        whole = re.sub(r"\s*\(was (?:over|about) [\d,]+ lines\)", "", whole)
        # a sentence starts with a capital; an item name ("summary has a fixed row set", "performance, ...") keeps its own
        whole = whole[0].upper() + whole[1:] if re.match(r"(?!jamovi\b)[a-z]+\b(?![._(:=,]| has a fixed)", whole) else whole
        indent, line = m[1], ""
        for word in whole.split():
            if line and len(indent) + 1 + len(line) + 1 + len(word) > 112:
                out.append(f"{indent} {line}"); line = word
            else:
                line = f"{line} {word}".strip()
        out.append(f"{indent} {line}")
    return "\n".join(out), n


def selftest():
    src = "\n".join(["    # library-audit 2026-12-29 meddecide [MEDIUM] DONE (same class): every reject() comes before the",
                     "    #   first write (guide section 5).", "    x <- 1",
                     "# library-audit 2026-10-23 meddecide [HIGH] DONE: native Table instead of HTML <table> (guide §26)",
                     "# library-audit 2026-11-20 jsurvival [LOW] DEFERRED: kept by maintainer", "# library-audit 2026-09-16 X [LOW]: `a` stays"])
    assert strip(src) == ("    # Every reject() comes before the first write.\n    x <- 1\n"
                          "# library-audit 2026-11-20 jsurvival [LOW] DEFERRED: kept by maintainer\n# `a` stays", 3), strip(src)
    print("ok")


def main(args):
    if "--selftest" in args: return selftest()
    write = "--write" in args
    args = [a for a in args if a != "--write"]
    root, wanted, total = pathlib.Path(args[0]), set(args[1:]), 0
    for f in sorted([*root.glob("R/*.R"), *root.glob("jamovi/*.yaml")]):
        if f.name.endswith(".h.R") or (wanted and f.name.split(".")[0] not in wanted): continue
        old = f.read_text(encoding="utf-8")
        new, n = strip(old)
        total += n
        if n: print(f"{n:4d} {f.relative_to(root)}")
        if n and write: f.write_text(new, encoding="utf-8")
    print(total, "finished tags", "removed" if write else "found")


if __name__ == "__main__":
    main(sys.argv[1:])
