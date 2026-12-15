import re
import sys
import tarfile


def _glob_regex(pattern):
    pattern = pattern.replace('\\', '/')
    parts = ['^']
    i = 0
    while i < len(pattern):
        if pattern.startswith('**/', i):
            parts.append('(?:[^/]+/)*')
            i += 3
        elif pattern.startswith('**', i):
            parts.append('.*')
            i += 2
        elif pattern[i] == '*':
            parts.append('[^/]*')
            i += 1
        elif pattern[i] == '?':
            parts.append('[^/]')
            i += 1
        else:
            parts.append(re.escape(pattern[i]))
            i += 1
    parts.append(r'\Z')
    return re.compile(''.join(parts))


def read_bundle(pattern, stop_after=None, encoding='utf-8'):
    if not pattern:
        raise ValueError('--bundle-glob requires a nonempty pattern')
    matcher = _glob_regex(pattern)
    if stop_after is not None:
        stop_after = stop_after.replace('\\', '/')
    with tarfile.open(fileobj=sys.stdin.buffer, mode='r|*') as archive:
        for member in archive:
            if not member.isfile() or not matcher.match(member.name):
                continue
            source = archive.extractfile(member)
            if source is None:
                continue
            name = member.name.replace('\\', '/')
            yield name, source.read().decode(encoding)
            if name == stop_after:
                return
