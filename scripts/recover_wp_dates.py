"""Recover candidate lastmod dates from a trusted, pre-migration WordPress WXR.

python scripts/recover_wp_dates.py export.xml --notes ~/repos/notes
Review each candidate against the old post and intervening edits. WordPress
also records administrative saves. Repeat with --apply SLUG [SLUG ...] for
reviewed entries only. Inspect the notes diff before exporting as usual.
Requires the April seed commit locally. Never substitutes publication dates
for absent modification dates. Run separately for each WordPress installation.
"""
import argparse
from datetime import datetime
from pathlib import Path
import re
import subprocess
import xml.etree.ElementTree as ET

SEED = "6ee9f3360ca3a4ca53bf00dc23a3aac8ae403827"
LAST = re.compile(r"^#\+lastmod:[ \t]*(\S+)", re.I | re.M)


def field(text, name):
    matches = re.findall(rf"^[ \t]*:{name}:[ \t]*(.+?)\s*$", text, re.M | re.I)
    return matches[0] if len(matches) == 1 else ""


def records(xml):
    result = {}
    for item in ET.parse(xml).iterfind("./channel/item"):
        if item.findtext("{*}post_type") not in ("post", "page"):
            continue
        if item.findtext("{*}status") != "publish":
            continue
        key = item.findtext("{*}post_id")
        # Ambiguous IDs must never select a winner by iteration order.
        result[key] = None if key in result else item
    return result


def candidate(text, original, posts):
    matches = LAST.findall(text)
    if len(matches) != 1 or matches != LAST.findall(original):
        return None
    # Permit the move to public/ plus base directory and topic case changes.
    def comparable(source):
        source = re.sub(r"^[ \t]*:TOPICS:.*$", lambda m: m[0].casefold(), source, flags=re.M | re.I)
        return re.sub(r"^#\+hugo_base_dir:.*$", "", source, flags=re.M | re.I)

    if comparable(text) != comparable(original):
        return None
    item = posts.get(field(text, "POSTID"))
    if item is None:
        return None
    try:
        published = datetime.fromisoformat(item.findtext("{*}post_date") or "")
        modified = datetime.fromisoformat(item.findtext("{*}post_modified") or "")
        seeded = datetime.fromisoformat(matches[0])
        if not published <= modified < seeded:
            return None
    except (ValueError, TypeError):
        return None
    if field(text, "EXPORT_DATE") != published.date().isoformat():
        return None
    if not field(text, "POST_DATE").startswith(published.strftime("[%Y-%m-%d ")):
        return None
    return modified.isoformat()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("xml", type=Path)
    parser.add_argument("--notes", type=Path, required=True)
    parser.add_argument("--apply", nargs="+", default=[])
    args = parser.parse_args()
    posts = records(args.xml)

    def git(*params):
        return subprocess.check_output(["git", *params], cwd=args.notes).decode()

    old_paths = set(git("ls-tree", "-r", "--name-only", SEED, "pablos-miscellany").splitlines())
    public = args.notes / "public"
    proposals = {}
    for folder in (public, public / "unlisted"):
        for path in sorted(folder.glob("*.org")):
            old = "pablos-miscellany/" + path.name
            if old not in old_paths or path.is_symlink():
                continue
            text = path.read_bytes().decode()
            if not field(text, "POSTID"):
                continue
            original = git("show", f"{SEED}:{old}")
            date = candidate(text, original, posts)
            if not date:
                print("Review manually:", path.name)
                continue
            if path.stem in proposals:
                parser.error(f"Duplicate filename: {path.name}")
            proposals[path.stem] = (path, text, date)
            print(path.stem, LAST.search(text)[1], "->", date)
    selected = set(args.apply)
    if selected - proposals.keys():
        parser.error(f"No safe match for {sorted(selected - proposals.keys())}")
    for slug in selected:
        path, text, date = proposals[slug]
        if path.read_bytes() != text.encode():
            parser.error(f"File changed: {path}")
        start, end = LAST.search(text).span(1)
        path.write_bytes((text[:start] + date + text[end:]).encode())


if __name__ == "__main__":
    main()
