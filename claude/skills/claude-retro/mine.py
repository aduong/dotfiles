"""Digests Claude Code transcripts for a retro.

Usage: python3 -I mine.py --since YYYY-MM-DD --out DIR

Writes DIR/stats.md (usage, friction, repeated phrases) and DIR/messages/<project>.txt
(the user's own messages, noise removed, forked replays dropped).
"""
import argparse
import collections
import datetime
import glob
import json
import os
import re

PROJECTS = os.path.expanduser('~/.claude/projects')
NOISE_PREFIXES = (
    'Another Claude session sent', '<task-notification', 'The fork runs', '## Context Usage',
    'This session is being continued', 'Base directory for this skill', '<local-command',
    '<system-reminder', 'Caveat:', '[Request interrupted',
)
# Claude opens a trial check-in with this phrase (see the Trials section of CLAUDE.md); the user's next message is the verdict.
CHECK_PHRASE = 'pstack check:'
# Messages shorter than this ("yes", "go ahead") repeat legitimately, so they are never treated as fork replays.
MIN_REPLAY_LEN = 30
MAX_MESSAGE_CHARS = 600
FILLER_WORDS = set(
    "i i'd i'm we we're you it it's a an the to of in on for and or but is are be do does did can could should "
    "would will what's what how why this that these those there here me my our us let's lets so if then with "
    "about need want like tell more go ahead yes no ok okay sure just not need".split()
)


def project_name(path):
    name = os.path.basename(os.path.dirname(path))
    return re.sub(r'^-home-[^-]+-(workspace-)?', '', name).lstrip('-') or name


def text_blocks(content):
    if isinstance(content, str):
        return [content]
    return [b.get('text', '') for b in content if isinstance(b, dict) and b.get('type') == 'text']


def describe(block):
    if block.get('type') == 'tool_use':
        return f"{block['name']} {json.dumps(block.get('input'))[:200]}"
    return 'text: ' + block.get('text', '')[:200].replace('\n', ' ')


def load_sessions(since):
    sessions = []
    for path in glob.glob(f'{PROJECTS}/*/*.jsonl'):
        if datetime.date.fromtimestamp(os.path.getmtime(path)) < since:
            continue
        entries = []
        for line in open(path, errors='replace'):
            try:
                entry = json.loads(line)
            except json.JSONDecodeError:
                continue
            if not entry.get('isSidechain'):
                entries.append(entry)
        first = next((e.get('timestamp') for e in entries if e.get('timestamp')), '')
        sessions.append((first, path, entries))
    return sorted(sessions)


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('--since', required=True, type=datetime.date.fromisoformat)
    parser.add_argument('--out', required=True)
    args = parser.parse_args()
    os.makedirs(f'{args.out}/messages', exist_ok=True)

    counts = {k: collections.Counter() for k in ('tools', 'skills', 'agents', 'slash', 'errors', 'projects')}
    noise = collections.Counter()
    friction = []
    verdicts = []
    seen_messages = set()
    shingle_sessions = collections.defaultdict(set)
    per_project = collections.defaultdict(list)
    total_human = 0

    for first, path, entries in load_sessions(args.since):
        project = project_name(path)
        session = os.path.basename(path)[:8]
        counts['projects'][project] += 1
        lines = []
        last_action = None
        last_skill = None
        pending_check = None
        for entry in entries:
            message = entry.get('message') or {}
            content = message.get('content')
            if content is None:
                continue
            if entry.get('type') == 'assistant' and isinstance(content, list):
                for block in content:
                    if block.get('type') == 'tool_use':
                        name, tool_input = block['name'], block.get('input') or {}
                        counts['tools'][name] += 1
                        if name == 'Skill':
                            counts['skills'][tool_input.get('skill')] += 1
                            last_skill = tool_input.get('skill')
                        elif name in ('Agent', 'Task'):
                            counts['agents'][tool_input.get('subagent_type') or 'default'] += 1
                    last_action = describe(block)
                    if block.get('type') == 'text' and CHECK_PHRASE in block.get('text', '').lower():
                        pending_check = last_skill or '?'
                continue
            if entry.get('type') != 'user':
                continue
            if isinstance(content, list):
                for block in content:
                    if block.get('type') != 'tool_result':
                        continue
                    result = block.get('content')
                    result = result if isinstance(result, str) else json.dumps(result)
                    if 'auto mode classifier' in result:
                        reason = re.search(r'Reason: ([^.]*)', result)
                        friction.append(('denied', project, session, last_action, reason.group(1) if reason else ''))
                    elif "doesn't want to proceed" in result:
                        friction.append(('rejected', project, session, last_action, ''))
                    elif block.get('is_error'):
                        counts['errors'][result.split('\n')[0][:90]] += 1
            for text in text_blocks(content):
                if '[Request interrupted' in text:
                    friction.append(('interrupted', project, session, last_action, ''))
                    continue
                command = re.search(r'<command-name>(/[^<]+)</command-name>', text)
                if command:
                    counts['slash'][command.group(1)] += 1
                    args_match = re.search(r'<command-args>([^<]*)</command-args>', text)
                    text = command.group(1) + (' ' + args_match.group(1) if args_match and args_match.group(1) else '')
                elif text.startswith(NOISE_PREFIXES) or text.startswith('<command-'):
                    noise[text[:30]] += 1
                    continue
                text = text.strip()
                if not text:
                    continue
                if len(text) >= MIN_REPLAY_LEN:
                    if text in seen_messages:
                        noise['(forked replay)'] += 1
                        continue
                    seen_messages.add(text)
                    words = re.findall(r"[a-z0-9@/._'-]+", text.lower())
                    for i in range(len(words) - 3):
                        shingle = words[i:i + 4]
                        if sum(w in FILLER_WORDS for w in shingle) <= 2:
                            shingle_sessions[' '.join(shingle)].add(session)
                if pending_check:
                    verdicts.append((pending_check, project, session, text[:300].replace('\n', ' ')))
                    pending_check = None
                total_human += 1
                lines.append(text[:MAX_MESSAGE_CHARS].replace('\n', ' ⏎ '))
        if lines:
            per_project[project].append(f'## {session} {first[:10]}\n' + '\n'.join(f'- {l}' for l in lines))

    for project, blocks in per_project.items():
        with open(f'{args.out}/messages/{project}.txt', 'w') as f:
            f.write('\n\n'.join(blocks) + '\n')

    repeated = sorted(((len(s), p) for p, s in shingle_sessions.items() if len(s) >= 3), reverse=True)
    with open(f'{args.out}/stats.md', 'w') as f:
        w = lambda s='': f.write(s + '\n')
        w(f'# Retro digest since {args.since}\n')
        w(f"Sessions: {sum(counts['projects'].values())}. Human messages kept: {total_human}.\n")
        for key in ('projects', 'tools', 'skills', 'slash', 'agents'):
            w(f'## {key}\n')
            w('\n'.join(f'- {v} {k}' for k, v in counts[key].most_common(25)) or '- none')
            w()
        w('## Noise removed\n')
        w('\n'.join(f'- {v} {k!r}' for k, v in noise.most_common(15)))
        w('\n## Friction (interrupt, denial, rejection) with the action just before\n')
        unique = {}
        for kind, proj, sess, action, reason in friction:
            unique.setdefault((kind, action, reason), (proj, sess))
        w('\n'.join(f'- {kind} [{proj} {sess}] {reason + " | " if reason else ""}{action}' for (kind, action, reason), (proj, sess) in unique.items()))
        w('\n## Trial verdicts (reply to "pstack check:")\n')
        w('\n'.join(f'- {skill} [{proj} {sess}] {reply}' for skill, proj, sess, reply in verdicts) or '- none')
        w('\n## Top tool errors\n')
        w('\n'.join(f'- {v} {k}' for k, v in counts['errors'].most_common(15)))
        w('\n## Phrases repeated across 3+ sessions (4-word shingles, by session count)\n')
        w('\n'.join(f'- {n} {p}' for n, p in repeated[:60]))


if __name__ == '__main__':
    main()
