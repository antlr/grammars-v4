#!/usr/bin/env python3
"""Lint grammars-v4 module directories.

Checks, for every directory listed as a <module> in the root pom.xml
(plus, in reverse, every directory that has a desc.xml but isn't listed):

  1. desc.xml exists and is well-formed XML with a non-empty <targets> list.
  2. The directory is registered as a <module> in the root pom.xml.
  3. The grammar's start rule (read from <entryPoint> in the directory's own
     pom.xml) ends with EOF.
  4. The directory has a README.md (any case).
  5. The directory's example-inputs folder (<exampleFiles> in its own
     pom.xml, default "examples/") has at least 10 example files.

Also checks, once per pom.xml that declares a <module> list (the root
pom.xml and every aggregator sub-pom reachable from it):

  6. The <module> entries are listed in alphabetical order.

Run from the repository root:

    python3 .claude/skills/grammars-lint/scripts/lint.py [module-dir ...]

With no arguments, every module in the root pom.xml is checked.
"""
import glob
import os
import re
import sys
import xml.etree.ElementTree as ET

ROOT = os.getcwd()


def strip_comments_and_string_literals(text):
    # Comments and string literals have to be stripped in a single
    # quote-aware, comment-aware pass: a string literal like '//' (a real
    # ANTLR token, e.g. Simula's integer-division operator) must not be
    # mistaken for the start of a line comment, and a comment must not be
    # mistaken for the start of a string literal. Stripping them with two
    # separate regexes, in either order, misreads one in terms of the other.
    out = []
    i = 0
    n = len(text)
    while i < n:
        two = text[i:i + 2]
        if two == "/*":
            end = text.find("*/", i + 2)
            i = n if end == -1 else end + 2
            out.append(" ")
            continue
        if two == "//":
            end = text.find("\n", i + 2)
            i = n if end == -1 else end
            out.append(" ")
            continue
        if text[i] == "'":
            j = i + 1
            while j < n and text[j] != "'":
                j += 2 if text[j] == "\\" else 1
            i = min(j + 1, n)
            out.append("'X'")
            continue
        if text[i] == "[":
            # an ANTLR bracket character set, e.g. ~['\\\n\r] — a bare "'"
            # inside it is just a set member, not a string-literal delimiter.
            j = i + 1
            while j < n and text[j] != "]":
                j += 2 if text[j] == "\\" else 1
            i = min(j + 1, n)
            out.append("[X]")
            continue
        out.append(text[i])
        i += 1
    return "".join(out)


def strip_actions(text):
    # action/predicate blocks can contain ';' themselves (e.g. "{this.Foo();}"),
    # which would otherwise be mistaken for the end of the enclosing rule.
    prev = None
    while prev != text:
        prev = text
        text = re.sub(r"\{[^{}]*\}", " ", text)
    return text


def read_pom_modules(pom_path):
    if not os.path.isfile(pom_path):
        return []
    with open(pom_path, "r", encoding="utf-8", errors="replace") as f:
        content = f.read()
    content = re.sub(r"<!--.*?-->", " ", content, flags=re.DOTALL)
    return re.findall(r"<module>\s*([^<\s]+)\s*</module>", content)


def is_aggregator_pom(moddir):
    pom = os.path.join(moddir, "pom.xml")
    if not os.path.isfile(pom):
        return False
    with open(pom, "r", encoding="utf-8", errors="replace") as f:
        content = f.read()
    return bool(re.search(r"<packaging>\s*pom\s*</packaging>", content))


def collect_registered_dirs():
    """Walk the <module> tree starting at the root pom.xml, following into
    each aggregator (packaging=pom) sub-pom's own <module> list (paths there
    are relative to that sub-pom's own directory). Returns the set of every
    directory (relative to ROOT) reachable this way, aggregators and leaves
    alike."""
    registered = set()
    stack = [("", m) for m in read_pom_modules(os.path.join(ROOT, "pom.xml"))]
    while stack:
        parent, rel = stack.pop()
        full_rel = os.path.normpath(os.path.join(parent, rel))
        if full_rel in registered:
            continue
        registered.add(full_rel)
        moddir = os.path.join(ROOT, full_rel)
        if is_aggregator_pom(moddir):
            for sub in read_pom_modules(os.path.join(moddir, "pom.xml")):
                stack.append((full_rel, sub))
    return registered


def collect_pom_module_lists():
    """Returns a list of (owner_rel, pom_rel, modules) for the root pom.xml and
    every aggregator sub-pom reachable from it, where `modules` is the
    <module> list in the order it's declared in that pom.xml."""
    result = []
    stack = [("", "pom.xml")]
    seen = set()
    while stack:
        owner_rel, pom_rel = stack.pop()
        if pom_rel in seen:
            continue
        seen.add(pom_rel)
        pom_path = os.path.join(ROOT, pom_rel)
        modules = read_pom_modules(pom_path)
        result.append((owner_rel, pom_rel, modules))
        for m in modules:
            full_rel = os.path.normpath(os.path.join(owner_rel, m))
            sub_dir = os.path.join(ROOT, full_rel)
            if is_aggregator_pom(sub_dir):
                stack.append((full_rel, os.path.join(full_rel, "pom.xml")))
    return result


def check_module_order(modules, errors):
    sorted_modules = sorted(modules, key=str.lower)
    if modules != sorted_modules:
        for i, (actual, expected) in enumerate(zip(modules, sorted_modules)):
            if actual != expected:
                errors.append(
                    f"<module> list is not alphabetical: '{actual}' at position {i} "
                    f"should come after sorting (expected order starting there: "
                    f"{sorted_modules[i:i + 3]}...)"
                )
                break


def read_desc_entry_point(moddir):
    # Only a <entry-point> that is a DIRECT child of <desc> is the grammar's
    # default/overall entry point. One nested inside a <test> block (e.g.
    # pl1/pli-2000's "Expressions" test) only overrides the entry point for
    # that one scoped test case's inputs, not the grammar as a whole.
    desc = os.path.join(moddir, "desc.xml")
    if not os.path.isfile(desc):
        return None
    try:
        root = ET.parse(desc).getroot()
    except ET.ParseError:
        return None
    el = root.find("entry-point")
    return (el.text or "").strip() if el is not None and (el.text or "").strip() else None


def read_entry_point(moddir):
    # desc.xml's <entry-point> (used by the cross-target Trash toolkit) takes
    # priority over pom.xml's <entryPoint> (used only by the Maven/Java test):
    # a grammar can deliberately point its Maven test at a convenience
    # sub-rule (e.g. lua's Maven entryPoint is `chunk`, a reusable rule with
    # no EOF of its own, while desc.xml's real top-level entry point `start_`
    # already wraps it with EOF) — checking the Maven entryPoint for EOF in
    # that case is a false positive.
    desc_entry = read_desc_entry_point(moddir)
    if desc_entry:
        return desc_entry, None
    pom = os.path.join(moddir, "pom.xml")
    if not os.path.isfile(pom):
        return None, "no pom.xml in module directory"
    with open(pom, "r", encoding="utf-8", errors="replace") as f:
        content = f.read()
    m = re.search(r"<entryPoint>\s*([^<\s]+)\s*</entryPoint>", content)
    if not m:
        return None, "no <entryPoint> in pom.xml"
    return m.group(1), None


def read_grammar_name(moddir):
    pom = os.path.join(moddir, "pom.xml")
    if not os.path.isfile(pom):
        return None
    with open(pom, "r", encoding="utf-8", errors="replace") as f:
        content = f.read()
    m = re.search(r"<grammarName>\s*([^<\s]+)\s*</grammarName>", content)
    return m.group(1) if m else None


def check_desc_xml(moddir, errors, warnings):
    desc = os.path.join(moddir, "desc.xml")
    if not os.path.isfile(desc):
        errors.append("missing desc.xml")
        return
    try:
        tree = ET.parse(desc)
    except ET.ParseError as e:
        errors.append(f"desc.xml is not well-formed XML: {e}")
        return
    root = tree.getroot()
    if root.tag != "desc":
        errors.append(f"desc.xml root element is <{root.tag}>, expected <desc>")
    targets_el = root.find("targets")
    if targets_el is None or not (targets_el.text or "").strip():
        errors.append("desc.xml has no non-empty <targets> element")


def check_readme(moddir, errors):
    if not glob.glob(os.path.join(moddir, "[Rr][Ee][Aa][Dd][Mm][Ee].[Mm][Dd]")):
        errors.append("missing README.md")


def read_example_files_dir(moddir):
    pom = os.path.join(moddir, "pom.xml")
    if not os.path.isfile(pom):
        return "examples/"
    with open(pom, "r", encoding="utf-8", errors="replace") as f:
        content = f.read()
    m = re.search(r"<exampleFiles>\s*([^<\s]+)\s*</exampleFiles>", content)
    return m.group(1) if m else "examples/"


EXAMPLE_IGNORED_EXTENSIONS = {".errors", ".tree", ".trq"}


def count_example_files(examples_dir):
    count = 0
    for _, _, files in os.walk(examples_dir):
        for name in files:
            if os.path.splitext(name)[1] in EXAMPLE_IGNORED_EXTENSIONS:
                continue
            count += 1
    return count


def check_examples(moddir, errors):
    examples_dir = os.path.join(moddir, read_example_files_dir(moddir))
    if not os.path.isdir(examples_dir):
        errors.append(f"example-inputs directory '{os.path.relpath(examples_dir, moddir)}' does not exist")
        return
    count = count_example_files(examples_dir)
    if count < 10:
        errors.append(
            f"only {count} example file(s) in '{os.path.relpath(examples_dir, moddir)}', need at least 10"
        )


def check_registered(moddir, registered_dirs, errors):
    rel = os.path.relpath(moddir, ROOT)
    if rel not in registered_dirs:
        errors.append(
            f"directory not reachable from root pom.xml's <module> tree (looked for '{rel}')"
        )


def find_rule_body(g4_text, rule_name):
    text = strip_actions(strip_comments_and_string_literals(g4_text))
    m = re.search(r"(?<![\w])" + re.escape(rule_name) + r"\s*:(.*?);", text, flags=re.DOTALL)
    if not m:
        return None
    return m.group(1)


def rule_ends_with_eof(g4_files, rule_name, _depth=0):
    """True if `rule_name`'s last top-level alternative ends with EOF/ENDMARKER,
    or — one level of indirection — is a single bare call to another rule that
    itself does (e.g. protobuf3's `twoPassParse: {action} proto;`, where `proto`
    is the one that actually ends in EOF)."""
    if _depth > 3:
        return None
    for path in g4_files:
        with open(path, "r", encoding="utf-8", errors="replace") as f:
            text = f.read()
        body = find_rule_body(text, rule_name)
        if body is None:
            continue
        last_alt = body.split("|")[-1].strip()
        last_alt = re.sub(r"#\s*\w+\s*$", "", last_alt).strip()
        if re.search(r"\b(EOF|ENDMARKER)\b\s*$", last_alt):
            return True
        if re.fullmatch(r"[A-Za-z_]\w*", last_alt) and last_alt != rule_name:
            nested = rule_ends_with_eof(g4_files, last_alt, _depth + 1)
            if nested is not None:
                return nested
        return False
    return None


def check_start_rule_eof(moddir, entry_point, grammar_name, errors, warnings):
    g4_files = sorted(glob.glob(os.path.join(moddir, "*.g4")))
    if not g4_files:
        warnings.append("no .g4 files found directly in module directory (skipping EOF check)")
        return
    if grammar_name:
        # when <grammarName> picks a specific Lexer/Parser pair, a directory can
        # hold other, unrelated .g4 files (older/newer grammar versions, helper
        # sub-grammars) that happen to define a same-named rule but are never
        # the class antlr4test-maven-plugin actually instantiates for testing.
        # Match the exact "<grammarName>Parser.g4"/"<grammarName>Lexer.g4"
        # convention rather than a bare prefix, since e.g. grammarName "GLSL"
        # is itself a prefix of the unrelated "GLSLPreParser.g4".
        exact = {f"{grammar_name}Parser.g4", f"{grammar_name}Lexer.g4", f"{grammar_name}.g4"}
        named = [p for p in g4_files if os.path.basename(p) in exact]
        if named:
            g4_files = named
    found_any = False
    for path in g4_files:
        with open(path, "r", encoding="utf-8", errors="replace") as f:
            text = f.read()
        body = find_rule_body(text, entry_point)
        if body is None:
            continue
        found_any = True
        # ENDMARKER is a hand-maintained synonym for EOF in grammars translated
        # from CPython's own grammar file (e.g. python/python2's Python2.g4,
        # which injects it via lexer action code, not the literal EOF token).
        if rule_ends_with_eof(g4_files, entry_point) is False:
            last_alt = body.split("|")[-1].strip()
            last_alt = re.sub(r"#\s*\w+\s*$", "", last_alt).strip()
            errors.append(
                f"start rule '{entry_point}' in {os.path.basename(path)} does not appear to "
                f"end with EOF: '...{last_alt[-60:]}'"
            )
    if not found_any:
        warnings.append(f"could not find rule '{entry_point}' (entryPoint) in any .g4 file to check for EOF")


def lint_module(moddir, registered_dirs):
    errors = []
    warnings = []
    check_registered(moddir, registered_dirs, errors)
    if is_aggregator_pom(moddir):
        # a parent/aggregator pom (packaging=pom) groups sub-modules under it;
        # it has no grammar of its own, so desc.xml/entryPoint checks don't apply.
        return errors, warnings
    check_desc_xml(moddir, errors, warnings)
    check_readme(moddir, errors)
    check_examples(moddir, errors)
    entry_point, err = read_entry_point(moddir)
    if err:
        warnings.append(err)
    else:
        check_start_rule_eof(moddir, entry_point, read_grammar_name(moddir), errors, warnings)
    return errors, warnings


def main():
    registered_dirs = collect_registered_dirs()
    if len(sys.argv) > 1:
        targets = sys.argv[1:]
    else:
        targets = list(registered_dirs)
        # also check directories that have a desc.xml but aren't registered at all
        for desc in glob.glob("**/desc.xml", recursive=True):
            d = os.path.relpath(os.path.dirname(desc), ROOT)
            parts = d.split(os.sep)
            if "Generated" in d or "target" in parts or ".git" in parts:
                continue
            if d not in registered_dirs and d not in targets:
                targets.append(d)
        targets.sort()

    total_errors = 0
    for owner_rel, pom_rel, modules in collect_pom_module_lists():
        errors = []
        check_module_order(modules, errors)
        for e in errors:
            print(f"[{pom_rel}] ERROR: {e}")
        total_errors += len(errors)

    for rel in targets:
        moddir = os.path.join(ROOT, rel)
        if not os.path.isdir(moddir):
            print(f"[{rel}] ERROR: directory does not exist")
            total_errors += 1
            continue
        errors, warnings = lint_module(moddir, registered_dirs)
        for e in errors:
            print(f"[{rel}] ERROR: {e}")
        for w in warnings:
            print(f"[{rel}] WARN: {w}")
        total_errors += len(errors)

    print(f"\nChecked {len(targets)} module directories, {total_errors} error(s).")
    sys.exit(1 if total_errors else 0)


if __name__ == "__main__":
    main()
