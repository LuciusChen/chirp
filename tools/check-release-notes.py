"""Compare documented key actions and the newest release notes in two Git trees."""
import argparse
import re
import subprocess
from pathlib import Path


def content(revision, path):
    if revision is None:
        file = Path(path)
        return file.read_text() if file.exists() else ""
    # An added or deleted document is an empty side of the comparison.
    if not git("ls-tree", revision, "--", path):
        return ""
    return git("show", f"{revision}:{path}")


def git(*args):
    return subprocess.check_output(["git", *args], text=True)


def key_actions(readme):
    sections = {}
    section = None
    for line in readme.splitlines():
        if line.startswith("#"):
            section = line if line in ("### Browsing", "### Composing") else None
        elif section and line.startswith("| `"):
            key, action = line.strip("|").split("|", 1)
            sections[section, key.strip()] = " ".join(action.split())
    return sections


def newest_notes(changelog):
    sections = re.split(r"^## (.+)$", changelog, flags=re.MULTILINE)
    for title, body in zip(sections[1::2], sections[2::2]):
        if body.strip():
            return title.strip(), body.strip()
    return None


def main():
    args = argparse.ArgumentParser(description=__doc__)
    args.add_argument("base")
    args.add_argument("head", nargs="?", help="defaults to the working tree")
    revisions = args.parse_args()
    before, after = revisions.base, revisions.head
    if key_actions(content(before, "README.md")) != key_actions(content(after, "README.md")):
        new = newest_notes(content(after, "CHANGELOG.md"))
        if not new or new == newest_notes(content(before, "CHANGELOG.md")):
            raise SystemExit("Document the changed browsing or compose key action in the newest changelog section.")


if __name__ == "__main__":
    main()
