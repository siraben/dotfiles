"""Enrich the Nix lockfile summary in the generated PR body with commit subjects."""

import html
import json
import re
import subprocess
import sys
import time
from pathlib import Path

# Nix reports a revision update as an old ref followed by an arrow and a new ref.
GITHUB_REF = r"'github:([A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+)/([0-9a-f]{7,40})(?:\?[^'\n]*)?'"
UPDATE = re.compile(rf"{GITHUB_REF}[^\n]*\n\s*→\s*{GITHUB_REF}")
PAGE_SIZE = 100
# Leave room in Sonnet 5.5's 1M-token context for package evidence and the answer.
# Bound bytes (not estimated tokens), API requests, and time independently.
MAX_SUBJECT_BYTES = 900_000
MAX_PAGES = 150
MAX_FETCH_SECONDS = 300


def compare_page(repo, old, new, page, timeout):
    result = subprocess.run(
        ["gh", "api", "--method", "GET", f"repos/{repo}/compare/{old}...{new}",
         "-f", f"per_page={PAGE_SIZE}", "-f", f"page={page}", "--jq",
         "{status, total_commits, subjects: [.commits[].commit.message | split(\"\\n\")[0]]}"],
        capture_output=True, text=True, timeout=timeout, check=True,
    )
    return json.loads(result.stdout)


def print_evidence(body):
    # The action renders the Nix commit message through Handlebars.
    body = html.unescape(body.split("<!-- flake-changelog:start -->", 1)[0])
    # Prefer the updater's fenced Nix summary to unrelated PR boilerplate.
    summary = re.search(r"^```[^\n]*\n(Flake lock file updates:\n.*?)^```", body, re.MULTILINE | re.DOTALL)
    if summary:
        body = summary.group(1).rstrip()
    print("## Nix lockfile update\n")
    print(body[:16_000])
    if len(body) > 16_000:
        print("\n[Original summary truncated]")
    print("\n## Upstream GitHub commit subjects\n")
    ranges = list(dict.fromkeys(
        (repo, old, new)
        for repo, old, new_repo, new in UPDATE.findall(body)
        if repo.lower() == new_repo.lower() and old != new
        and all(part not in {".", ".."} for part in repo.split("/"))
    ))
    if not ranges:
        print("No comparable GitHub revision ranges found; only lockfile metadata is available.")
    deadline = time.monotonic() + MAX_FETCH_SECONDS
    pages_left = MAX_PAGES
    bytes_left = MAX_SUBJECT_BYTES
    for repo, old, new in ranges:
        print(f"\n### {repo}: {old[:12]} → {new[:12]}")
        received = 0
        total = None
        page = 1
        reason = "fetch budget exhausted"
        while pages_left > 0 and bytes_left > 0 and time.monotonic() < deadline:
            pages_left -= 1
            try:
                result = compare_page(repo, old, new, page, min(20, deadline - time.monotonic()))
            except (subprocess.SubprocessError, OSError, ValueError):
                reason = "GitHub comparison request failed"
                break
            total = result["total_commits"]
            if page == 1 and result["status"] != "ahead":
                print(f"Compare status: {result['status']}; subjects describe the new revision's side only.")
            subjects = result["subjects"]
            for subject in subjects:
                line = f"- {' '.join(subject.split())[:250]}"
                cost = len(line.encode("utf-8")) + 1
                if cost > bytes_left:
                    bytes_left = 0
                    break
                bytes_left -= cost
                received += 1
                print(line)
            if received >= total or len(subjects) < PAGE_SIZE:
                if received < total and bytes_left:
                    reason = "GitHub returned fewer commits than reported"
                break
            page += 1
        if total is None:
            print(f"Coverage: no commit subjects ({reason}).")
        elif received < total:
            print(f"Coverage: incomplete, {received} of {total} commit subjects ({reason}).")
        else:
            print(f"Coverage: complete, {received} commit subjects.")


if __name__ == "__main__":
    print_evidence(Path(sys.argv[1]).read_text(encoding="utf-8"))
