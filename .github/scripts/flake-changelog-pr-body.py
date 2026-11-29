"""Preserve the updater's PR description and replace its generated changelog."""

import json
import sys
from pathlib import Path

START = "<!-- flake-changelog:start -->"
END = "<!-- flake-changelog:end -->"


def update_body(body, changelog):
    original, start, previous = body.partition(START)
    if start:
        _, end, trailing = previous.partition(END)
        if not end:
            raise ValueError("existing changelog block is missing its end marker")
        body = original.rstrip() + trailing
    return (
        f"{body.rstrip()}\n\n{START}\n## AI-generated changelog\n\n"
        f"{changelog.strip()}\n\n"
        "_Review against the lockfile diff and upstream history before merging._\n"
        f"{END}\n"
    )


if __name__ == "__main__":
    changelog = Path(sys.argv[1]).read_text(encoding="utf-8")
    print(json.dumps({"body": update_body(json.load(sys.stdin) or "", changelog)}))
