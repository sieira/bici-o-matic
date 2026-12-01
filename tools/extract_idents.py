#!/usr/bin/env python3
"""List every identifier in code regions (outside strings and comments)."""
import sys
import re

path = sys.argv[1]
text = open(path).read()

# Split into regions: code, string, comment (caml light nested comments)
regions = []  # (start, end, kind)
i, n = 0, len(text)
while i < n:
    c = text[i]
    if c == '"':
        j = i + 1
        while j < n:
            if text[j] == '\\':
                j += 2
                continue
            if text[j] == '"':
                break
            j += 1
        regions.append((i, j + 1, 'string'))
        i = j + 1
    elif c == '(' and i + 1 < n and text[i + 1] == '*':
        depth = 1
        j = i + 2
        while j < n and depth > 0:
            if text[j] == '*' and j + 1 < n and text[j + 1] == ')':
                depth -= 1
                j += 2
            elif text[j] == '(' and j + 1 < n and text[j + 1] == '*':
                depth += 1
                j += 2
            else:
                j += 1
        regions.append((i, j, 'comment'))
        i = j
    else:
        i += 1

# Build code text with non-code regions blanked
buf = list(text)
for start, end, kind in regions:
    for k in range(start, end):
        buf[k] = ' '
code = ''.join(buf)

idents = sorted(set(re.findall(r"[A-Za-z_][A-Za-z0-9_']*", code)))
print('\n'.join(idents))
