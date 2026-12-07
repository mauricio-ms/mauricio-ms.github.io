#!/usr/bin/env python3
"""Compare the narration of a post with its transcript, ignoring added structure.

    python3 -I check_narration.py <transcript.org> <post.org>

Both files are reduced to their prose: blank lines, headings, keywords,
comments, blocks, tables and image links are skipped, and list markers are
removed. Every remaining difference is printed. Lines the post moved into a
code block, list or table show up as removed; anything else is a change to the
narration.
"""
import difflib
import re
import sys
from pathlib import Path


def prose(path):
    lines, in_block = [], False
    for line in Path(path).read_text().split("\n"):
        stripped = line.strip()
        lower = stripped.lower()
        if lower.startswith("#+begin_"):
            in_block = True
        elif lower.startswith("#+end_"):
            in_block = False
        elif in_block or not stripped or re.match(r"\*+ ", line):
            continue
        elif stripped.startswith(("#", "|", "[[file:")) or re.match(r"^\[[^\[\]]+\]$", stripped):
            continue
        else:
            lines.append(stripped[2:] if stripped.startswith("- ") else stripped)
    return lines


def main():
    if len(sys.argv) != 3:
        raise SystemExit("usage: check_narration.py <transcript.org> <post.org>")
    diff = [line for line in difflib.unified_diff(
                prose(sys.argv[1]), prose(sys.argv[2]),
                "transcript", "post", lineterm="", n=0)
            if not line.startswith("@@")]
    if not diff:
        print("Narration unchanged.")
        return
    print("\n".join(diff))
    raise SystemExit(1)


if __name__ == "__main__":
    main()
