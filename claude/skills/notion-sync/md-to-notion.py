#!/usr/bin/env python3
"""Prints the Notion body for an Obsidian design doc.

Usage: python3 -I md-to-notion.py DOC.md

Keeps the first '## ' heading up to the first '## Appendix', which drops the title, frontmatter,
and preamble. Removes the M/D/I claim labels and turns Obsidian in-doc links into plain text,
since Notion cannot follow them.
"""
import re
import sys

CLAIM = r'\*\*[DIM]\*\*'


def convert(text):
    lines = text.split('\n')
    start = next(i for i, line in enumerate(lines) if line.startswith('## '))
    end = next((i for i, line in enumerate(lines) if line.startswith('## Appendix')), len(lines))
    body = '\n'.join(lines[start:end]).rstrip() + '\n'
    body = re.sub(rf' \({CLAIM} throughout this section\)', '', body)
    body = re.sub(rf'\({CLAIM}: ', '(', body)
    body = re.sub(rf' \({CLAIM}\)', '', body)
    body = re.sub(r'\[([^\]]+)\]\(#[^)]*\)', r'\1', body)
    body = re.sub(r'(?m)^(\|.*\|)$', lambda m: re.sub(r' {2,}\|', ' |', m.group(1)), body)
    body = re.sub(r'(?m)^\|(?: *:?-+:? *\|)+$', lambda m: '|' + ' --- |' * (m.group(0).count('|') - 1), body)
    return body


def check(body):
    if re.search(CLAIM, body):
        sys.exit('unhandled claim label: ' + re.search(rf'.{{0,40}}{CLAIM}.{{0,40}}', body).group(0))
    # Notion-flavored markdown reads $...$ outside code as inline math.
    prose = re.sub(r'`[^`\n]*`', '', re.sub(r'(?ms)^```.*?^```', '', body))
    if '$' in prose:
        sys.exit('"$" outside code would render as math: ' + re.search(r'.{0,40}\$.{0,40}', prose).group(0))


if __name__ == '__main__':
    body = convert(open(sys.argv[1]).read())
    check(body)
    print(body, end='')
