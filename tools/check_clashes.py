#!/usr/bin/env python3
"""Check rename mapping for clashes, ignoring comments and strings.

Checks two things per top-level item:
1. old+new co-occurrence in code (shadowing risk)
2. two Spanish identifiers mapping to the same English target (semantic corruption)
"""
import re
import sys

from rename_identifiers import RENAMES

IDENT = re.compile(r"[A-Za-z_][A-Za-z0-9_']*")
DEF_START = re.compile(r"^(let|type|exception)\b")


def strip_comments_and_strings(text):
    """Remove (* ... *) comments (nested) and "..." / `...` literals."""
    out = []
    i = 0
    depth = 0
    while i < len(text):
        if text[i] == '"' and depth == 0:
            j = i + 1
            while j < len(text) and text[j] != '"':
                j += 1
            out.append(" " * (j - i + 1))
            i = j + 1
            continue
        if text[i] == '`' and depth == 0:
            j = i + 1
            while j < len(text) and text[j] != '`':
                j += 1
            out.append(" " * (j - i + 1))
            i = j + 1
            continue
        if text[i:i + 2] == '(*':
            depth += 1
            out.append('  ')
            i += 2
            continue
        if text[i:i + 2] == '*)' and depth > 0:
            depth -= 1
            out.append('  ')
            i += 2
            continue
        out.append(' ' if depth > 0 else text[i])
        i += 1
    return ''.join(out)


def top_level_items(lines):
    items = []
    current = []
    start = 0
    for i, line in enumerate(lines, 1):
        if DEF_START.match(line) and current:
            items.append((start, i - 1, current))
            current = []
            start = i
        current.append(line)
        if i == len(lines):
            items.append((start, i, current))
    return items


def item_names(text):
    names = []
    for m in re.finditer(r"^(?:let|and)\s+(?:rec\s+)?([A-Za-z_][A-Za-z0-9_']*)", text, re.M):
        names.append(m.group(1))
    return names


def main():
    path = sys.argv[1]
    with open(path) as f:
        lines = f.read().split("\n")

    mapping = RENAMES

    items = top_level_items(lines)
    problems = []
    for start, end, text in items:
        code = strip_comments_and_strings("\n".join(text))
        idents = set(IDENT.findall(code))
        label = ", ".join(item_names("\n".join(text))) or f"lines {start}-{end}"
        # 1. old+new co-occurrence
        for old, new in mapping.items():
            if old == new:
                continue
            if old in idents and new in idents:
                olines = [start + j for j, l in enumerate(code.split("\n"))
                          if re.search(rf"\b{re.escape(old)}\b", l)]
                nlines = [start + j for j, l in enumerate(code.split("\n"))
                          if re.search(rf"\b{re.escape(new)}\b", l)]
                problems.append(f"CO-OCCUR [{old}->{new}] in {label}: old@{olines} new@{nlines}")
        # 2. two Spanish ids -> same target
        targets = {}
        for old, new in mapping.items():
            if old in idents:
                targets.setdefault(new, []).append(old)
        for new, olds in targets.items():
            if len(olds) > 1:
                problems.append(f"SAME-TARGET {new} <- {olds} in {label}")

    if problems:
        print("\n".join(problems))
    else:
        print("no clashes")


if __name__ == "__main__":
    main()
