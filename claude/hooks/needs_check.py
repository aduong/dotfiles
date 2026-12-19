"""Stop hook: lets an interactive session stop once it has run `needs` since its last stop.

Marks the session's ~/.claude/needs/<session id> record with stopped_at. Without a fresh record it blocks
the stop once with `needs` usage; on the retry it records kind `?` and lets the stop through. Sessions without
a ~/.claude/sessions/<pid>.json, such as `claude -p` runs, are left alone.
"""
import glob
import json
import os
import subprocess
import sys
import time

CLAUDE = os.path.expanduser('~/.claude')


def is_interactive_session(session_id):
    for path in glob.glob(os.path.join(CLAUDE, 'sessions', '*.json')):
        try:
            with open(path) as f:
                if json.load(f).get('sessionId') == session_id:
                    return True
        except (OSError, json.JSONDecodeError):
            continue
    return False


def write(path, record):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path + '.tmp', 'w') as f:
        json.dump(record, f)
    os.replace(path + '.tmp', path)


def main():
    event = json.load(sys.stdin)
    session_id = event['session_id']
    if not is_interactive_session(session_id):
        return
    path = os.path.join(CLAUDE, 'needs', session_id)
    try:
        with open(path) as f:
            record = json.load(f)
    except FileNotFoundError:
        record = None
    now = int(time.time() * 1000)
    if record and record.get('stopped_at') is None:
        write(path, {**record, 'stopped_at': now})
        return
    if event.get('stop_hook_active'):
        write(path, {'kind': '?', 'ask': '', 'at': now, 'stopped_at': now})
        return
    usage = subprocess.run(['needs'], capture_output=True, text=True).stderr
    print(json.dumps({'decision': 'block', 'reason':
                      'Before ending your turn, run `needs` to record what you need from Adrian, then end it again.\n' + usage}))


if __name__ == '__main__':
    main()
