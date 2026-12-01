#!/usr/bin/env python3
"""Map every top-level definition to the identifiers it uses.

Caml Light top-level items start at column 0 with let/type/exception.
Splits the file into items, then records which identifiers appear in each,
so rename clashes can be checked before applying them.
"""
import re
import sys

IDENT = re.compile(r"[A-Za-z_][A-Za-z0-9_']*")
DEF_START = re.compile(r"^(let|type|exception)\b")


def top_level_items(lines):
    """Yield (start_line, end_line, text) for each top-level item."""
    items = []
    current = []
    start = 0
    for i, line in enumerate(lines, 1):
        if DEF_START.match(line) and current:
            items.append((start, i - 1, current))
            current = []
            start = i
        if not current:
            start = i
        current.append(line)
    if current:
        items.append((start, len(lines), current))
    return items


def item_names(text):
    """Names bound at top level: let f, let rec f, type t, and f ..."""
    names = []
    for m in re.finditer(r"^(?:let|and)\s+(?:rec\s+)?([A-Za-z_][A-Za-z0-9_']*)", text, re.M):
        names.append(m.group(1))
    for m in re.finditer(r"^(?:type|and)\s+([A-Za-z_][A-Za-z0-9_']*)", text, re.M):
        names.append(m.group(1))
    return names


def main():
    path = sys.argv[1]
    with open(path) as f:
        lines = f.read().split("\n")
    items = top_level_items(lines)
    print(f"{len(items)} top-level items")
    for start, end, text in items:
        body = "\n".join(text)
        names = item_names(body)
        idents = set(IDENT.findall(body))
        label = ", ".join(names) if names else "?"
        print(f"\n--- lines {start}-{end}: {label}")
        print("    " + " ".join(sorted(idents)))


if __name__ == "__main__":
    main()
