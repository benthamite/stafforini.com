#!/usr/bin/env python3
"""Generate Hugo work pages and post-process exported quote markdown files.

Creates or updates work pages under content/works/ from BibTeX data for
every entry across all bib files. Re-running after a BibTeX change
will update any existing work pages whose data has changed.

Usage:
    python generate-work-pages.py                    # Full run
    python generate-work-pages.py --dry-run          # Preview without writing
    python generate-work-pages.py --limit 10         # Process first 10
    python generate-work-pages.py --skip-postprocess # Skip citation stripping
    python generate-work-pages.py --skip-works       # Skip work page generation
"""

import argparse
import json
import re
import urllib.request
from pathlib import Path

from lib import (
    BIB_FILES,
    TLON_DB_BIB,
    atomic_write_json,
    atomic_write_text,
    cite_key_to_slug,
    escape_yaml_string,
    load_excluded_works,
    parse_bib_entries,
    safe_remove,
)

# === Constants ===

SCRIPTS_DIR = Path(__file__).parent
HUGO_ROOT = SCRIPTS_DIR.parent
QUOTES_DIR = HUGO_ROOT / "content" / "quotes"
WORKS_DIR = HUGO_ROOT / "content" / "works"
WORK_METADATA_PATH = HUGO_ROOT / "data" / "works.json"
COLLECTION_LIKE_TYPES = frozenset({"collection", "proceedings"})


# === Bib file parsing ===


def _parse_bib_entries_for_works(bib_path: Path) -> list[dict]:
    """Parse bib entries with extra fields needed for work page generation."""
    return parse_bib_entries(
        bib_path,
        strip_braces=False,
        extra_fields=[
            "location", "booktitle", "journaltitle",
            "volume", "number", "pages", "bookauthor", "crossref", "abstract",
            "url", "date", "shorttitle",
        ],
        field_fallbacks={"location": "address", "journaltitle": "journal"},
    )


def resolve_crossrefs(bib_by_key: dict) -> None:
    """Resolve crossref fields: inherit missing fields from parent entries.

    Runs multiple passes to handle chained crossrefs (e.g. A → B → C),
    stopping when no further changes occur.
    """
    inherit_fields = ["booktitle", "journaltitle", "location", "editor", "volume", "number"]
    changed = True
    while changed:
        changed = False
        for entry in bib_by_key.values():
            crossref_key = entry.get("crossref", "")
            if not crossref_key:
                continue
            parent = bib_by_key.get(crossref_key)
            if not parent:
                continue
            for field in inherit_fields:
                if not entry.get(field) and parent.get(field):
                    entry[field] = parent[field]
                    changed = True
            if not entry.get("booktitle") and parent.get("title"):
                entry["booktitle"] = parent["title"]
                changed = True
            if not entry.get("title") and parent.get("title"):
                entry["title"] = parent["title"]
                changed = True
            if not entry.get("author") and parent.get("author"):
                entry["author"] = parent["author"]
                changed = True
            if not entry.get("year") and parent.get("year"):
                entry["year"] = parent["year"]
                changed = True
            if not entry.get("editor") and parent.get("editor") and entry.get("author"):
                entry["editor"] = parent["editor"]
                changed = True
            # Capture parent's author as bookauthor for chapter-like entries
            # whose parent is the containing book (e.g. an inbook with its own
            # author, crossref'd to the @book). Only kicks in when the parent
            # has a different author -- if they match, the bookauthor is
            # redundant with the section author.
            if (
                entry.get("entry_type") in ("inbook", "incollection", "inproceedings")
                and entry.get("author")
                and not entry.get("bookauthor")
                and parent.get("author")
                and parent["author"] != entry["author"]
            ):
                entry["bookauthor"] = parent["author"]
                changed = True


# === Author formatting ===


def bib_author_to_display(value: str) -> str:
    """Convert bib author field to 'First Last' display format.

    Handles:
    - 'Last, First' -> 'First Last'
    - 'Last, First and Last2, First2' -> 'First Last and First2 Last2'
    - Brace-protected names like '{World Health Organization}'
    - Multi-word names like 'de Tocqueville, Alexis' -> 'Alexis de Tocqueville'
    """
    if not value.strip():
        return ""

    # Strip outer braces
    value = value.replace("{", "").replace("}", "")

    authors = []
    for a in re.split(r"\s+and\s+", value):
        a = a.strip()
        if not a:
            continue
        if "," in a:
            parts = re.split(r"\s*,\s*", a, maxsplit=1)
            surname = parts[0].strip()
            given = parts[1].strip() if len(parts) > 1 else ""
            if given:
                authors.append(f"{given} {surname}")
            else:
                authors.append(surname)
        else:
            authors.append(a)

    n = len(authors)
    if n == 0:
        return ""
    elif n == 1:
        return authors[0]
    elif n == 2:
        return f"{authors[0]} and {authors[1]}"
    elif n == 3:
        return f"{authors[0]}, {authors[1]}, and {authors[2]}"
    else:
        return f"{authors[0]} et al."


# === Citation stripping ===


def strip_citation_from_content(text: str) -> str:
    """Strip the CSL citation line that ox-hugo appends after blockquotes.

    ox-hugo renders org-cite references as a plain-text citation line below the
    blockquote (e.g. "(Author, Year, p. XX)").  Hugo's cite shortcode system
    replaces this with a richer citation, so we strip the ox-hugo version to
    avoid duplication.

    The exported markdown looks like:
        > Quote text here.
        >
        > More quote text.

        (??, ????, p. XX)

    or sometimes with actual CSL-rendered citation text. We strip everything
    after the last blockquote line.
    """
    lines = text.split("\n")

    # Find the last line that starts with '>'
    last_blockquote_idx = -1
    for i, line in enumerate(lines):
        if line.startswith(">"):
            last_blockquote_idx = i

    if last_blockquote_idx == -1:
        # No blockquote found, return as-is
        return text

    # Keep everything up to and including the last blockquote line
    result_lines = lines[:last_blockquote_idx + 1]

    # Scan remaining lines for a Topics line to preserve
    for line in lines[last_blockquote_idx + 1:]:
        if line.startswith("Topics:"):
            result_lines.append("")
            result_lines.append(line)
            break

    # Ensure the file ends with a single newline
    return "\n".join(result_lines) + "\n"


def _work_slug_from_front_matter(front_matter: str) -> str:
    """Extract the ``work`` slug from a quote markdown file's front matter."""
    m = re.search(r'^work\s*[=:]\s*"([^"]+)"', front_matter, re.MULTILINE)
    return m.group(1) if m else ""


def postprocess_quotes(dry_run: bool = False) -> dict:
    """Strip citation placeholders and remove takedown-blocked quotes.

    Also removes any quote markdown whose ``work`` front matter points at
    a slug in the takedown blocklist.  This runs regardless of which pipeline
    generated the quote (diary export vs. non-diary extraction), so adding a
    cite key to ``data/excluded-works.json`` and re-running this script is
    enough to pull the quotes offline even without a full re-export.
    """
    stats = {
        "processed": 0, "modified": 0, "skipped_no_blockquote": 0,
        "already_clean": 0, "excluded_removed": 0,
    }

    if not QUOTES_DIR.exists():
        print(f"  WARNING: {QUOTES_DIR} does not exist")
        return stats

    excluded_slugs = {cite_key_to_slug(k) for k in load_excluded_works().keys()}

    md_files = sorted(QUOTES_DIR.glob("*.md"))
    for md_file in md_files:
        if md_file.name == "_index.md":
            continue

        content = md_file.read_text()
        stats["processed"] += 1

        # Split front matter from content using regex to correctly handle
        # delimiters that may also appear in the body content.
        fm_match = re.match(
            r"(\+\+\+\n.*?\n\+\+\+|\-\-\-\n.*?\n\-\-\-)(.*)",
            content, re.DOTALL,
        )
        if not fm_match:
            continue
        front_matter = fm_match.group(1)
        body = fm_match.group(2)

        # Takedown: drop any quote whose work is excluded.
        work_slug = _work_slug_from_front_matter(front_matter)
        if work_slug and work_slug in excluded_slugs:
            stats["excluded_removed"] += 1
            if dry_run:
                print(f"  [EXCLUDE] {md_file.name} (work={work_slug})")
            else:
                safe_remove(md_file)
            continue

        # Check if body has a blockquote
        if ">" not in body:
            stats["skipped_no_blockquote"] += 1
            continue

        # ox-hugo-exported quotes are diary quotes unless they were extracted
        # separately by extract-non-diary-quotes.py, which writes diary = false
        # explicitly. Missing diary metadata should therefore default to true.
        front_matter = ensure_diary_flag(front_matter, is_toml=content.startswith("+++"))

        cleaned_body = strip_citation_from_content(body.lstrip("\n"))
        new_content = front_matter + "\n" + cleaned_body

        if new_content == content:
            stats["already_clean"] += 1
            continue

        stats["modified"] += 1
        if not dry_run:
            atomic_write_text(md_file, new_content)

    return stats


# === Work page generation ===


# LaTeX text-symbol commands that BibTeX exporters emit for characters
# which would otherwise be markup. Stripping braces alone leaves the
# command name itself in the prose, so these are resolved first — before
# brace removal, while the `{}` argument marker is still there to absorb.
LATEX_TEXT_COMMANDS = {
    "textbackslash": "\\",
    "textasciitilde": "~",
    "textasciicircum": "^",
    "textquotedblleft": "“",
    "textquotedblright": "”",
    "textquotesingle": "'",
    "textellipsis": "…",
    "textemdash": "—",
    "textendash": "–",
    "textgreater": ">",
    "textless": "<",
    "textbullet": "•",
    "textdegree": "°",
    "textbar": "|",
}
# Longest first so no command name is a prefix of another at substitution time.
_LATEX_TEXT_RE = [
    (re.compile(r"\\" + name + r"(?:\{\})?"), char)
    for name, char in sorted(LATEX_TEXT_COMMANDS.items(), key=lambda kv: -len(kv[0]))
]


_HAS_SCHEME_RE = re.compile(r"^[a-zA-Z][a-zA-Z0-9+.-]*:")
# A bare hostname: dot-separated labels ending in an alphabetic TLD. The
# alphabetic requirement keeps bare DOIs ("10.1234/foo") from being read
# as hosts.
_BARE_HOST_RE = re.compile(r"^[\w-]+(?:\.[\w-]+)*\.[A-Za-z]{2,}(?:[/?#]|$)")


def normalize_external_url(value: str) -> str:
    """Return an absolute URL for a bib ``url`` field, or "" if unusable.

    Bib entries collect three kinds of junk here: hostnames that lost
    their scheme ("www.reddit.com/r/emacs/..."), paths scraped from
    another site without its host ("/文章/..."), and values that are not
    URLs at all (an ISBN, a cite key, a bare "#"). All three render as
    same-site links — a browser resolves a scheme-less href relative to
    the current page — so each one became a broken link on the work page.
    """
    value = value.replace("{", "").replace("}", "").strip()
    if not value:
        return ""
    if _HAS_SCHEME_RE.match(value):
        return value
    if value.startswith("//"):
        return "https:" + value
    if _BARE_HOST_RE.match(value):
        return "https://" + value
    return ""


def clean_work_field(value: str) -> str:
    """Strip BibTeX braces, unescape special chars, and convert org italic."""
    for pattern, char in _LATEX_TEXT_RE:
        # A lambda, not the bare string: some replacements are a single
        # backslash, which re would read as a template escape.
        value = pattern.sub(lambda _m, c=char: c, value)
    # Zero-width characters picked up when an abstract was scraped from a
    # web page. Invisible in the rendering but they break search matching.
    value = value.translate({0x200B: None, 0x200C: None, 0x200D: None, 0xFEFF: None})
    value = value.replace("{", "").replace("}", "")
    # Convert BibTeX escape sequences to plain characters
    value = value.replace("\\&", "&")
    value = value.replace("\\%", "%")
    value = value.replace("\\$", "$")
    value = value.replace("\\_", "_")
    value = value.replace("\\#", "#")
    # Convert org-mode /italic/ markup to HTML <em>.
    # Require at least 2 chars between slashes to avoid matching URL path segments.
    return re.sub(r'(?<!\w)/([^/\n]{2,})/(?!\w)', r'<em>\1</em>', value)


# Tlön's database (babel-refs db.bib) gives a translation its URL before
# the translation is published, and the URL answers 404 until then (40
# such links on 2026-12-04, reported by Leo's agent). db.bib carries no
# publication status, so each run asks Tlön's API which entries are live:
# "production" (published on a Tlön site) and "80k" (published on
# 80000hours.global). Any other status (unpublished, testing) gets no link.
# Only db.bib's entries are covered: the "database = {Tlön}" entries of
# stable.bib are originals the status API does not know.
TLON_LIVE_STATUSES = ("production", "80k")
TLON_STATUS_LIST_URL = "https://ea.international/api/publication_status/list/{status}"
TLON_DB_FIELD = "_tlon_db"
TLON_LIVE_FIELD = "_tlon_live"


def fetch_tlon_live_keys() -> frozenset[str]:
    """Return the cite keys of Tlön entries whose translation is live.

    A failed request stops the run: linking without the status would
    bring back the 404 links, and dropping every Tlön link would remove
    the live ones.
    """
    keys = set()
    for status in TLON_LIVE_STATUSES:
        url = TLON_STATUS_LIST_URL.format(status=status)
        request = urllib.request.Request(url, headers={"Accept": "application/json"})
        try:
            with urllib.request.urlopen(request, timeout=60) as response:
                rows = json.load(response)
        except (OSError, ValueError) as exc:
            raise SystemExit(
                f"  ERROR: could not read Tlön publication statuses from {url}: {exc}\n"
                "  Work pages link a Tlön translation only once it is published, "
                "so the run stops rather than guess."
            ) from exc
        keys.update(row["id"] for row in rows)
    return frozenset(keys)


def mark_tlon_publication(bib_by_key: dict, live_keys: frozenset[str]) -> int:
    """Record on each db.bib entry whether it is live; return how many are not."""
    unpublished = 0
    for key, entry in bib_by_key.items():
        if entry.get(TLON_DB_FIELD):
            entry[TLON_LIVE_FIELD] = key in live_keys
            unpublished += not entry[TLON_LIVE_FIELD]
    return unpublished


def work_external_url(entry: dict) -> str:
    """Return the off-site URL a work page links to, or "" for none."""
    if entry.get(TLON_DB_FIELD):
        if TLON_LIVE_FIELD not in entry:
            raise ValueError(f"{entry['cite_key']}: Tlön publication status not loaded "
                             "(call mark_tlon_publication first)")
        if not entry[TLON_LIVE_FIELD]:
            return ""
    return normalize_external_url(entry.get("url", ""))


def work_metadata(entry: dict, *, excluded: bool = False,
                  excluded_reason: str = "") -> dict:
    """Return template-facing metadata for a BibTeX entry.

    When *excluded* is True, sets ``excluded = true`` in the output so
    Hugo templates can render the citation text without a hyperlink.
    ``external_url`` is suppressed for excluded entries (no off-site link either).
    """
    title = clean_work_field(entry["title"])
    shorttitle = clean_work_field(entry.get("shorttitle", ""))
    if not shorttitle and title and ":" in title:
        shorttitle = title.split(":")[0].strip()

    author_raw = entry["author"] or entry["editor"]
    editor_raw = entry.get("editor", "")
    raw_date = entry.get("date", "")
    pub_date = raw_date[:10] if re.match(r"\d{4}-\d{2}-\d{2}", raw_date) else ""

    external_url = "" if excluded else work_external_url(entry)

    bookauthor_raw = entry.get("bookauthor", "")
    meta = {
        "title": title,
        "author": bib_author_to_display(author_raw),
        "entry_type": entry.get("entry_type", "book"),
        "shorttitle": shorttitle,
        "year": entry.get("year", ""),
        "location": clean_work_field(entry.get("location", "")),
        "booktitle": clean_work_field(entry.get("booktitle", "")),
        "journaltitle": clean_work_field(entry.get("journaltitle", "")),
        "volume": clean_work_field(entry.get("volume", "")),
        "number": clean_work_field(entry.get("number", "")),
        "pages": clean_work_field(entry.get("pages", "")),
        "editor": bib_author_to_display(editor_raw) if editor_raw else "",
        "bookauthor": bib_author_to_display(bookauthor_raw) if bookauthor_raw else "",
        "external_url": external_url,
        "pub_date": pub_date,
    }
    if excluded:
        meta["excluded"] = True
        if excluded_reason:
            meta["excluded_reason"] = excluded_reason
    return meta


def generate_work_page(entry: dict, canonical: str = "") -> str:
    """Generate YAML front matter for a work page.

    ``canonical`` names another work slug that this page duplicates. It is
    emitted as a ``canonical`` param, which head.html turns into a
    ``<link rel="canonical">`` and sitemap.xml uses to skip the page.
    """
    title = clean_work_field(entry["title"])
    # Compute short title: use BibTeX shorttitle if present, otherwise
    # truncate at the first colon (the standard subtitle separator)
    shorttitle = clean_work_field(entry.get("shorttitle", ""))
    if not shorttitle and title and ":" in title:
        shorttitle = title.split(":")[0].strip()
    author_raw = entry["author"] or entry["editor"]
    author = bib_author_to_display(author_raw)
    year = entry["year"]
    location = clean_work_field(entry.get("location", ""))
    entry_type = entry.get("entry_type", "book")
    booktitle = clean_work_field(entry.get("booktitle", ""))
    journaltitle = clean_work_field(entry.get("journaltitle", ""))
    volume = clean_work_field(entry.get("volume", ""))
    number = clean_work_field(entry.get("number", ""))
    pages = clean_work_field(entry.get("pages", ""))
    editor_raw = entry.get("editor", "")
    editor = bib_author_to_display(editor_raw) if editor_raw else ""
    bookauthor_raw = entry.get("bookauthor", "")
    bookauthor = bib_author_to_display(bookauthor_raw) if bookauthor_raw else ""
    url = work_external_url(entry)
    # Extract full date (YYYY-MM-DD) for rich formatting; year-only handled by 'year'
    raw_date = entry.get("date", "")
    pub_date = ""
    if re.match(r"\d{4}-\d{2}-\d{2}", raw_date):
        pub_date = raw_date[:10]

    lines = [
        "---",
        f'title: "{escape_yaml_string(title)}"',
        f'author: "{escape_yaml_string(author)}"',
        f'entry_type: "{entry_type}"',
    ]
    if shorttitle:
        lines.append(f'shorttitle: "{escape_yaml_string(shorttitle)}"')
    if year:
        lines.append(f'year: "{escape_yaml_string(year)}"')
    if location:
        lines.append(f'location: "{escape_yaml_string(location)}"')
    if booktitle:
        lines.append(f'booktitle: "{escape_yaml_string(booktitle)}"')
    if journaltitle:
        lines.append(f'journaltitle: "{escape_yaml_string(journaltitle)}"')
    if volume:
        lines.append(f'volume: "{escape_yaml_string(volume)}"')
    if number:
        lines.append(f'number: "{escape_yaml_string(number)}"')
    if pages:
        lines.append(f'pages: "{escape_yaml_string(pages)}"')
    if editor:
        lines.append(f'editor: "{escape_yaml_string(editor)}"')
    if bookauthor:
        lines.append(f'bookauthor: "{escape_yaml_string(bookauthor)}"')
    if url:
        lines.append(f'external_url: "{escape_yaml_string(url)}"')
    if pub_date:
        lines.append(f'pub_date: "{pub_date}"')
    if canonical:
        lines.append(f'canonical: "/works/{canonical}/"')
    lines.append("---")
    lines.append("")

    # Add abstract as page body content if available
    abstract = clean_work_field(entry.get("abstract", "")).strip()
    if abstract:
        lines.append(abstract)
        lines.append("")

    return "\n".join(lines)


def ensure_diary_flag(front_matter: str, *, is_toml: bool) -> str:
    """Ensure exported quote front matter has an explicit diary = true flag."""
    diary_re = r"^diary\s*=" if is_toml else r"^diary\s*:"
    if re.search(diary_re, front_matter, re.MULTILINE):
        return front_matter

    suffix = "\n+++" if is_toml else "\n---"
    diary_line = "diary = true" if is_toml else "diary: true"
    if not front_matter.endswith(suffix):
        return front_matter
    return front_matter[:-len(suffix)] + f"\n{diary_line}{suffix}"


def _work_entry_preference(entry: dict) -> tuple:
    """Return a tuple ranking competing bib entries for the same work slug."""
    populated_fields = sum(
        bool(entry.get(field))
        for field in (
            "author",
            "editor",
            "shorttitle",
            "location",
            "booktitle",
            "journaltitle",
            "volume",
            "number",
            "pages",
            "url",
            "date",
            "abstract",
        )
    )
    return (
        int(entry.get("entry_type") in COLLECTION_LIKE_TYPES and bool(entry.get("editor"))),
        int(bool(entry.get("author"))),
        int(bool(entry.get("editor"))),
        populated_fields,
        len(entry.get("title", "")),
        entry.get("_source_index", -1),
        entry.get("cite_key", ""),
    )


def select_canonical_work_entry(entries: list[dict], work_path: Path | None = None) -> dict:
    """Choose the canonical entry for a slug shared by multiple cite keys."""
    if work_path and work_path.exists():
        existing_text = work_path.read_text()
        for entry in entries:
            if generate_work_page(entry) == existing_text:
                return entry
    return max(entries, key=_work_entry_preference)


def _duplicate_primary_slug(slugs: list[str]) -> str:
    """Pick which of several identical work pages is the real one.

    Most duplicates are a cite key re-imported under a disambiguator
    letter (``Guzey2022ThesesSleep`` / ``Guzey2022ThesesSleepb``); there
    the undecorated slug wins. Otherwise the longest slug wins, since it
    carries the most description — ``godwin-1793-enquiry-concerning-political``
    is a better canonical than a bare ``godwin-1793``.
    """
    def undecorated(slug: str) -> str:
        if len(slug) > 1 and slug[-1].isalpha():
            slug = slug[:-1]
        return slug.rstrip("-")

    ordered = sorted(slugs)
    for slug in ordered:
        if any(other != slug and undecorated(other) == slug for other in ordered):
            return slug
    return max(ordered, key=len)


def assign_duplicate_canonicals(slugs: list[str], slug_to_entry: dict) -> dict[str, str]:
    """Map each redundant work slug to the slug it duplicates.

    Separate cite keys sometimes render byte-identical pages — the same
    work imported twice. Google files those under "Duplicate, Google chose
    different canonical than user" and picks a winner itself. Naming the
    winner explicitly is the fix; deleting the extra bib entry is not,
    since most of them live in a shared bibliography and some are cited.
    """
    by_content: dict[str, list[str]] = {}
    for slug in slugs:
        page = generate_work_page(slug_to_entry[slug])
        by_content.setdefault(page, []).append(slug)

    canonicals = {}
    for group in by_content.values():
        if len(group) < 2:
            continue
        primary = _duplicate_primary_slug(group)
        for slug in group:
            if slug != primary:
                canonicals[slug] = primary
    return canonicals


def build_work_entry_map(bib_by_key: dict) -> tuple[dict[str, dict], dict[str, list[str]]]:
    """Collapse cite-key aliases that normalize to the same work slug."""
    grouped = {}
    for entry in bib_by_key.values():
        slug = cite_key_to_slug(entry["cite_key"])
        grouped.setdefault(slug, []).append(entry)

    slug_to_entry = {}
    collisions = {}
    for slug, entries in sorted(grouped.items()):
        work_path = WORKS_DIR / f"{slug}.md"
        slug_to_entry[slug] = select_canonical_work_entry(entries, work_path)
        if len(entries) > 1:
            collisions[slug] = sorted(entry["cite_key"] for entry in entries)

    return slug_to_entry, collisions


def generate_work_pages(bib_by_key: dict, dry_run: bool = False, limit: int = 0) -> dict:
    """Generate or update work pages for every bib entry.

    Cite keys listed in ``data/excluded-works.json`` are treated as under
    takedown: their work pages are never written (and any existing page is
    removed), though their metadata is still emitted to ``data/works.json``
    with ``excluded = true`` so citation templates can render the reference
    text without a hyperlink.
    """
    stats = {"created": 0, "updated": 0, "unchanged": 0, "excluded_removed": 0}

    if not WORKS_DIR.exists():
        WORKS_DIR.mkdir(parents=True, exist_ok=True)

    excluded = load_excluded_works()
    excluded_slug_to_entry = {
        cite_key_to_slug(key): {"cite_key": key, "reason": info.get("reason", "")}
        for key, info in excluded.items()
    }

    slug_to_entry, collisions = build_work_entry_map(bib_by_key)
    excluded_slugs_present = {
        slug for slug in slug_to_entry
        if slug_to_entry[slug]["cite_key"] in excluded
    }
    all_slugs = set(slug_to_entry.keys())
    publishable_slugs = sorted(all_slugs - excluded_slugs_present)
    print(f"  {len(all_slugs)} unique slugs from bib files")
    if excluded_slugs_present:
        print(f"  {len(excluded_slugs_present)} slug(s) withheld by takedown blocklist")
    if collisions:
        print(f"  Resolved {len(collisions)} slug collision(s) via canonical entry selection")
        for slug, keys in list(collisions.items())[:10]:
            chosen = slug_to_entry[slug]["cite_key"]
            aliases = ", ".join(key for key in keys if key != chosen)
            print(f"    {slug}: {chosen}" + (f" (aliases: {aliases})" if aliases else ""))

    if not limit:
        metadata = {}
        for slug, entry in sorted(slug_to_entry.items()):
            is_excluded = slug in excluded_slugs_present
            reason = (
                excluded_slug_to_entry.get(slug, {}).get("reason", "")
                if is_excluded else ""
            )
            metadata[slug] = work_metadata(entry, excluded=is_excluded,
                                           excluded_reason=reason)
        if dry_run:
            print(f"  [DRY RUN] Would write {len(metadata)} work metadata entries")
        else:
            WORK_METADATA_PATH.parent.mkdir(parents=True, exist_ok=True)
            atomic_write_json(WORK_METADATA_PATH, metadata, ensure_ascii=False)
            print(f"  Wrote {len(metadata)} work metadata entries to data/works.json")

    duplicate_canonicals = assign_duplicate_canonicals(publishable_slugs, slug_to_entry)
    if duplicate_canonicals:
        print(f"  {len(duplicate_canonicals)} duplicate page(s) pointed at a canonical")
        for slug, primary in sorted(duplicate_canonicals.items())[:10]:
            print(f"    {slug} -> {primary}")

    processed = 0
    for slug in publishable_slugs:
        if limit and processed >= limit:
            break

        work_path = WORKS_DIR / f"{slug}.md"
        entry = slug_to_entry[slug]
        page_content = generate_work_page(entry, duplicate_canonicals.get(slug, ""))

        if work_path.exists():
            if work_path.read_text() == page_content:
                stats["unchanged"] += 1
                continue
            stats["updated"] += 1
            if dry_run:
                if processed < 5:
                    print(f"  [UPDATE] {slug}.md")
            else:
                atomic_write_text(work_path, page_content)
        else:
            stats["created"] += 1
            if dry_run:
                if processed < 5:
                    print(f"  [CREATE] {slug}.md")
            else:
                atomic_write_text(work_path, page_content)

        processed += 1

        if processed % 2000 == 0:
            print(f"  ... {processed} work pages processed")

    # Remove any existing work page for a newly-excluded slug.  Runs under
    # --limit too so takedowns always take effect on the next run.
    if WORKS_DIR.exists():
        for slug in sorted(excluded_slugs_present):
            work_path = WORKS_DIR / f"{slug}.md"
            if work_path.exists():
                stats["excluded_removed"] += 1
                if dry_run:
                    print(f"  [EXCLUDE] {slug}.md (takedown)")
                else:
                    safe_remove(work_path)

    # Remove stale work pages with no matching bib entry
    stats["removed"] = 0
    if WORKS_DIR.exists() and not limit:
        for work_file in sorted(WORKS_DIR.glob("*.md")):
            if work_file.name == "_index.md":
                continue
            slug = work_file.stem
            if slug not in all_slugs:
                stats["removed"] += 1
                if dry_run:
                    if stats["removed"] <= 5:
                        print(f"  [REMOVE] {slug}.md")
                else:
                    safe_remove(work_file)

    return stats


# === Main ===


def main():
    parser = argparse.ArgumentParser(
        description="Generate work pages and post-process quote markdown"
    )
    parser.add_argument("--dry-run", action="store_true", help="Preview without writing")
    parser.add_argument("--limit", type=int, default=0, help="Limit work pages to generate")
    parser.add_argument("--skip-postprocess", action="store_true", help="Skip citation stripping")
    parser.add_argument("--skip-works", action="store_true", help="Skip work page generation")
    args = parser.parse_args()

    # Step 1: Post-process quotes (strip citations)
    if not args.skip_postprocess:
        print("=" * 60)
        print("STEP 1: Post-processing quote markdown files")
        print("=" * 60)
        pp_stats = postprocess_quotes(dry_run=args.dry_run)
        print(f"  Files processed:  {pp_stats['processed']}")
        print(f"  Files modified:   {pp_stats['modified']}")
        print(f"  Already clean:    {pp_stats['already_clean']}")
        print(f"  No blockquote:    {pp_stats['skipped_no_blockquote']}")
        print(f"  Takedown removed: {pp_stats['excluded_removed']}")
        if args.dry_run:
            print("  *** DRY RUN — no files modified ***")
        print()

    # Step 2: Generate work pages
    if not args.skip_works:
        print("=" * 60)
        print("STEP 2: Generating work pages")
        print("=" * 60)

        # Parse all bib files
        print("\n  Parsing bib files...")
        bib_by_key = {}
        missing = [p for p in BIB_FILES if not p.exists()]
        if missing:
            # Skipping a missing source is never safe here: every work page
            # sourced from it becomes stale and is deleted on this run, and
            # the next deploy removes it from production. A moved or unmounted
            # bibliography must stop the run, not quietly shrink the site.
            raise SystemExit(
                "  ERROR: bibliography source(s) missing, refusing to run:\n"
                + "\n".join(f"    {p}" for p in missing)
                + "\n  Fix the paths in scripts/lib.py:BIB_FILES, or restore the files."
            )
        for source_index, bib_path in enumerate(BIB_FILES):
            entries = _parse_bib_entries_for_works(bib_path)
            for entry in entries:
                entry["_source_index"] = source_index
                entry[TLON_DB_FIELD] = bib_path == TLON_DB_BIB
                bib_by_key[entry["cite_key"]] = entry
            print(f"    {bib_path.name}: {len(entries)} entries")
        print(f"  Total unique keys: {len(bib_by_key)}")

        # Resolve crossref inheritance
        resolve_crossrefs(bib_by_key)
        print("  Crossrefs resolved")

        unpublished = mark_tlon_publication(bib_by_key, fetch_tlon_live_keys())
        print(f"  Tlön translations not yet published (no link): {unpublished}")

        wp_stats = generate_work_pages(bib_by_key, dry_run=args.dry_run, limit=args.limit)
        print(f"\n  Work pages created:    {wp_stats['created']}")
        print(f"  Work pages updated:    {wp_stats['updated']}")
        print(f"  Unchanged:             {wp_stats['unchanged']}")
        print(f"  Stale pages removed:   {wp_stats['removed']}")
        print(f"  Takedown pages removed:{wp_stats['excluded_removed']}")
        if args.dry_run:
            print("  *** DRY RUN — no files created ***")

    print("\nDone.")


if __name__ == "__main__":
    main()
