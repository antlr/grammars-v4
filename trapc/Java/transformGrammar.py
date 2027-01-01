import os
import re

def rename(path, replacements):
    """Apply a sequence of (old, new) renames to a file, using placeholders
    to prevent double-substitution of already-correct names."""
    with open(path, 'r', encoding='utf-8') as f:
        content = f.read()
    # First pass: protect already-correct names with placeholders
    for i, (old, new) in enumerate(replacements):
        content = content.replace(new, f'__PH{i}__')
    # Second pass: rename old -> new (via placeholder)
    for i, (old, new) in enumerate(replacements):
        content = content.replace(old, f'__PH{i}__')
    # Third pass: resolve all placeholders to their final names
    for i, (old, new) in enumerate(replacements):
        content = content.replace(f'__PH{i}__', new)
    with open(path, 'w', encoding='utf-8') as f:
        f.write(content)

def rename_or_discard(src, dst, replacements):
    """Rename src to dst after patching its contents, unless dst already
    exists — this grammar ships its own hand-written dst (needed by the
    Maven build, which never runs this script), and trash gen copies both
    this script's static sibling files AND the imported grammar's files
    into the same output directory, so src and dst can both be present
    already. In that case dst is the authoritative version; just drop src."""
    if os.path.exists(dst):
        os.remove(src)
        return
    rename(src, replacements)
    os.rename(src, dst)

rename_or_discard('CLexerBase.java', 'TrapCLexerBase.java', [
    ('CLexerBase', 'TrapCLexerBase'),
])

rename_or_discard('CParserBase.java', 'TrapCParserBase.java', [
    ('CParserBase', 'TrapCParserBase'),
    ('CParser',     'TrapCParser'),
    ('CLexer',      'TrapCLexer'),
])

rename('ErrorListener.java', [
    ('CLexer', 'TrapCLexer'),
])
