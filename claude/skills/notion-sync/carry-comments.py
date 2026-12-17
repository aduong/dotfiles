#!/usr/bin/env python3
"""Carries Notion comment anchors from a fetched page into a new body so that replacing the page keeps them.

Usage: python3 -I carry-comments.py FETCHED.md BODY.md --out OUT.md

FETCHED.md is the <content> of a notion-fetch of the page; BODY.md is md-to-notion.py's output.
Notion keeps an inline comment through replace_content only if its <span discussion-urls="..."> wraps
text in the new content. Each span is re-applied around the same text in BODY.md.

Prints a report on stdout. Exits 1 if any comment would be lost or is at risk, else 0.
"""
import argparse
import re
import sys

SPAN = re.compile(r'<span ([^>]*discussion-urls="([^"]*)"[^>]*)>(.*?)</span>', re.S)
TAG = re.compile(r'</?span[^>]*>')
# Longest-first context lengths used to place a phrase that occurs more than once.
CONTEXT_LENGTHS = (60, 40, 25, 15, 8)


def line_at(text, pos):
    start = text.rfind('\n', 0, pos) + 1
    end = text.find('\n', pos)
    return text[start:end if end != -1 else len(text)]


def occurrences(body, phrase):
    return [m.start() for m in re.finditer(re.escape(phrase), body)]


def place(body, phrase, before, after, taken):
    free = [p for p in occurrences(body, phrase) if not any(s < p + len(phrase) and p < e for s, e in taken)]
    if len(free) <= 1:
        return free
    for n in CONTEXT_LENGTHS:
        matches = [p for p in free
                   if body[max(0, p - n):p].endswith(before[-n:]) and body[p + len(phrase):p + len(phrase) + n].startswith(after[:n])]
        if len(matches) == 1:
            return matches
    return free


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('fetched')
    parser.add_argument('body')
    parser.add_argument('--out', required=True)
    args = parser.parse_args()
    fetched = open(args.fetched).read()
    body = open(args.body).read()
    plain_fetched = TAG.sub('', fetched)

    inserts, carried, lost, ambiguous, at_risk = [], [], [], [], []
    for m in SPAN.finditer(fetched):
        attrs, urls, phrase = m.group(1), m.group(2), m.group(3)
        before = TAG.sub('', fetched[:m.start()])
        after = TAG.sub('', fetched[m.end():])
        found = place(body, phrase, before, after, [(s, e) for s, e, _ in inserts])
        if not found:
            lost.append((urls, phrase))
            continue
        if len(found) > 1:
            ambiguous.append((urls, phrase, len(found)))
            continue
        pos = found[0]
        inserts.append((pos, pos + len(phrase), attrs))
        carried.append(urls)
        old_line = line_at(plain_fetched, len(before))
        new_line = line_at(body, pos)
        if old_line.lstrip().startswith('|') and old_line.strip() != new_line.strip():
            at_risk.append((urls, phrase))

    for start, end, attrs in sorted(inserts, reverse=True):
        body = f'{body[:start]}<span {attrs}>{body[start:end]}</span>{body[end:]}'
    open(args.out, 'w').write(body)

    print(f'carried: {len(carried)} anchors ({len(set(carried))} discussions)')
    for urls, phrase in lost:
        print(f'LOST (phrase no longer in body): {urls} "{phrase}"')
    for urls, phrase, n in ambiguous:
        print(f'AMBIGUOUS (phrase occurs {n} times; not carried): {urls} "{phrase}"')
    for urls, phrase in at_risk:
        print(f'AT RISK (table row changed; Notion recreates the row): {urls} "{phrase}"')
    sys.exit(1 if lost or ambiguous or at_risk else 0)


if __name__ == '__main__':
    main()
