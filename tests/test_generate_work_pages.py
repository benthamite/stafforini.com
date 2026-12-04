"""Tests for scripts/generate-work-pages.py — work page generation.

Covers: bib_author_to_display, strip_citation_from_content, resolve_crossrefs,
generate_work_page (YAML front matter generation), diary flag injection,
and slug-collision handling.
"""

import re
import sys
from pathlib import Path

# Import the module under test
sys.path.insert(0, str(Path(__file__).parent.parent / "scripts"))

# We need to handle the module's top-level imports that reference paths
# that may not exist in the test environment. Import individual functions.
import importlib
import importlib.util

_SCRIPT = Path(__file__).parent.parent / "scripts" / "generate-work-pages.py"
_spec = importlib.util.spec_from_file_location("generate_work_pages", _SCRIPT)
_mod = importlib.util.module_from_spec(_spec)

# Patch constants that reference filesystem paths before executing the module
import types
_mod.HUGO_ROOT = Path("/tmp/fake-hugo")
_mod.QUOTES_DIR = Path("/tmp/fake-quotes")

_spec.loader.exec_module(_mod)

bib_author_to_display = _mod.bib_author_to_display
strip_citation_from_content = _mod.strip_citation_from_content
resolve_crossrefs = _mod.resolve_crossrefs
generate_work_page = _mod.generate_work_page
ensure_diary_flag = _mod.ensure_diary_flag
select_canonical_work_entry = _mod.select_canonical_work_entry
generate_work_pages_for_test = _mod.generate_work_pages


def test_standard_journal_field_reaches_page_and_metadata(tmp_bib):
    path = tmp_bib('''@article{Example2020,
 title = {Example},
 author = {Author, Alice},
 journal = {Legal Theory},
 year = {2020},
}''')
    entry = _mod._parse_bib_entries_for_works(path)[0]
    assert 'journaltitle: "Legal Theory"' in generate_work_page(entry)
    assert _mod.work_metadata(entry)["journaltitle"] == "Legal Theory"


def test_journaltitle_takes_precedence_over_journal(tmp_bib):
    path = tmp_bib('''@article{Example2020,
 title = {Example},
 journaltitle = {Current Journal},
 journal = {Old Journal},
}''')
    entry = _mod._parse_bib_entries_for_works(path)[0]
    assert _mod.work_metadata(entry)["journaltitle"] == "Current Journal"


# ---------------------------------------------------------------------------
# bib_author_to_display
# ---------------------------------------------------------------------------

class TestBibAuthorToDisplay:
    def test_single_author_last_first(self):
        assert bib_author_to_display("Smith, John") == "John Smith"

    def test_two_authors(self):
        result = bib_author_to_display("Smith, John and Doe, Jane")
        assert result == "John Smith and Jane Doe"

    def test_three_authors(self):
        result = bib_author_to_display("A, X and B, Y and C, Z")
        assert result == "X A, Y B, and Z C"

    def test_four_authors_et_al(self):
        result = bib_author_to_display("A, W and B, X and C, Y and D, Z")
        assert result == "W A et al."

    def test_braces_stripped(self):
        result = bib_author_to_display("{World Health Organization}")
        assert result == "World Health Organization"

    def test_multi_word_surname(self):
        result = bib_author_to_display("de Tocqueville, Alexis")
        assert result == "Alexis de Tocqueville"

    def test_no_comma_passthrough(self):
        # Names without commas are used as-is (e.g., organizational names)
        result = bib_author_to_display("World Health Organization")
        assert result == "World Health Organization"

    def test_empty_string(self):
        assert bib_author_to_display("") == ""

    def test_whitespace_only(self):
        assert bib_author_to_display("   ") == ""

    def test_surname_only(self):
        # "Surname," with trailing comma but no given name
        result = bib_author_to_display("Aristotle,")
        assert result == "Aristotle"

    def test_preserves_particles(self):
        result = bib_author_to_display("van Gogh, Vincent")
        assert result == "Vincent van Gogh"


# ---------------------------------------------------------------------------
# strip_citation_from_content
# ---------------------------------------------------------------------------

class TestStripCitationFromContent:
    def test_strips_citation_after_blockquote(self):
        text = "> Quote text here.\n\n(Author, 2020, p. 42)\n"
        result = strip_citation_from_content(text)
        assert "> Quote text here." in result
        assert "Author, 2020" not in result

    def test_preserves_full_blockquote(self):
        text = "> Line 1\n> Line 2\n>\n> Line 3\n\n(Citation)\n"
        result = strip_citation_from_content(text)
        assert "> Line 1" in result
        assert "> Line 2" in result
        assert "> Line 3" in result

    def test_preserves_topics_line(self):
        text = "> Quote.\n\n(Citation)\n\nTopics: philosophy, ethics\n"
        result = strip_citation_from_content(text)
        assert "Topics: philosophy, ethics" in result

    def test_no_blockquote_returns_unchanged(self):
        text = "No blockquote here.\n"
        result = strip_citation_from_content(text)
        assert result == text

    def test_ends_with_single_newline(self):
        text = "> Quote.\n\n(Citation)\n"
        result = strip_citation_from_content(text)
        assert result.endswith("\n")
        assert not result.endswith("\n\n")

    def test_multiline_blockquote(self):
        text = "> First paragraph.\n>\n> Second paragraph.\n\n(Author, Year)\n"
        result = strip_citation_from_content(text)
        assert "> Second paragraph." in result
        assert "Author, Year" not in result


# ---------------------------------------------------------------------------
# ensure_diary_flag
# ---------------------------------------------------------------------------

class TestEnsureDiaryFlag:
    def test_injects_true_for_toml_front_matter(self):
        front_matter = '+++\ntitle = "Quote"\ndate = 2026-04-09\n+++'
        result = ensure_diary_flag(front_matter, is_toml=True)
        assert "diary = true" in result

    def test_preserves_existing_false_flag(self):
        front_matter = '+++\ntitle = "Quote"\ndiary = false\n+++'
        result = ensure_diary_flag(front_matter, is_toml=True)
        assert result == front_matter


# ---------------------------------------------------------------------------
# resolve_crossrefs
# ---------------------------------------------------------------------------

class TestResolveCrossrefs:
    def test_inherits_booktitle_from_parent(self):
        bib = {
            "child": {"cite_key": "child", "crossref": "parent", "booktitle": "", "title": "Chapter"},
            "parent": {"cite_key": "parent", "crossref": "", "title": "The Book", "booktitle": ""},
        }
        resolve_crossrefs(bib)
        # booktitle should fall back to parent's title
        assert bib["child"]["booktitle"] == "The Book"

    def test_inherits_year_from_parent(self):
        bib = {
            "child": {"cite_key": "child", "crossref": "parent", "year": ""},
            "parent": {"cite_key": "parent", "crossref": "", "year": "2020"},
        }
        resolve_crossrefs(bib)
        assert bib["child"]["year"] == "2020"

    def test_does_not_overwrite_existing_field(self):
        bib = {
            "child": {"cite_key": "child", "crossref": "parent", "year": "2019", "location": "London"},
            "parent": {"cite_key": "parent", "crossref": "", "year": "2020", "location": "New York"},
        }
        resolve_crossrefs(bib)
        assert bib["child"]["year"] == "2019"
        assert bib["child"]["location"] == "London"

    def test_missing_parent_no_crash(self):
        bib = {
            "child": {"cite_key": "child", "crossref": "nonexistent"},
        }
        resolve_crossrefs(bib)  # Should not raise

    def test_inherits_editor_when_child_has_author(self):
        bib = {
            "child": {"cite_key": "child", "crossref": "parent", "author": "Writer", "editor": ""},
            "parent": {"cite_key": "parent", "crossref": "", "editor": "Editor Person", "author": ""},
        }
        resolve_crossrefs(bib)
        assert bib["child"]["editor"] == "Editor Person"


# ---------------------------------------------------------------------------
# generate_work_page
# ---------------------------------------------------------------------------

class TestGenerateWorkPage:
    def test_basic_book(self):
        entry = {
            "title": "The Art of War",
            "author": "Tzu, Sun",
            "editor": "",
            "year": "500",
            "entry_type": "book",
            "shorttitle": "",
            "location": "",
            "booktitle": "",
            "journaltitle": "",
            "volume": "",
            "number": "",
            "pages": "",
            "url": "",
            "date": "",
            "abstract": "",
        }
        result = generate_work_page(entry)
        assert '---' in result
        assert 'title: "The Art of War"' in result
        assert 'author: "Sun Tzu"' in result
        assert 'entry_type: "book"' in result

    def test_shorttitle_from_colon(self):
        entry = {
            "title": "Main Title: A Subtitle",
            "author": "Smith, John",
            "editor": "",
            "year": "2020",
            "entry_type": "book",
            "shorttitle": "",
            "location": "",
            "booktitle": "",
            "journaltitle": "",
            "volume": "",
            "number": "",
            "pages": "",
            "url": "",
            "date": "",
            "abstract": "",
        }
        result = generate_work_page(entry)
        assert 'shorttitle: "Main Title"' in result

    def test_bibtex_escapes_cleaned(self):
        entry = {
            "title": "R\\&D in the 21st Century",
            "author": "Smith, John",
            "editor": "",
            "year": "2020",
            "entry_type": "article",
            "shorttitle": "",
            "location": "",
            "booktitle": "",
            "journaltitle": "",
            "volume": "",
            "number": "",
            "pages": "",
            "url": "",
            "date": "",
            "abstract": "",
        }
        result = generate_work_page(entry)
        assert "R&D" in result
        assert "R\\&D" not in result

    def test_braces_stripped_from_title(self):
        entry = {
            "title": "A {LaTeX} Title",
            "author": "A, B",
            "editor": "",
            "year": "2020",
            "entry_type": "article",
            "shorttitle": "",
            "location": "",
            "booktitle": "",
            "journaltitle": "",
            "volume": "",
            "number": "",
            "pages": "",
            "url": "",
            "date": "",
            "abstract": "",
        }
        result = generate_work_page(entry)
        assert "A LaTeX Title" in result
        assert "{" not in result.split("---")[1]  # No braces in front matter

    def test_pub_date_included_when_full_date(self):
        entry = {
            "title": "T",
            "author": "A, B",
            "editor": "",
            "year": "2020",
            "entry_type": "article",
            "shorttitle": "",
            "location": "",
            "booktitle": "",
            "journaltitle": "",
            "volume": "",
            "number": "",
            "pages": "",
            "url": "",
            "date": "2020-05-15",
            "abstract": "",
        }
        result = generate_work_page(entry)
        assert 'pub_date: "2020-05-15"' in result

    def test_pub_date_omitted_for_year_only(self):
        entry = {
            "title": "T",
            "author": "A, B",
            "editor": "",
            "year": "2020",
            "entry_type": "article",
            "shorttitle": "",
            "location": "",
            "booktitle": "",
            "journaltitle": "",
            "volume": "",
            "number": "",
            "pages": "",
            "url": "",
            "date": "2020",
            "abstract": "",
        }
        result = generate_work_page(entry)
        assert "pub_date" not in result

    def test_abstract_in_body(self):
        entry = {
            "title": "T",
            "author": "A, B",
            "editor": "",
            "year": "2020",
            "entry_type": "article",
            "shorttitle": "",
            "location": "",
            "booktitle": "",
            "journaltitle": "",
            "volume": "",
            "number": "",
            "pages": "",
            "url": "",
            "date": "",
            "abstract": "This is the abstract.",
        }
        result = generate_work_page(entry)
        # Abstract should appear after the closing ---
        parts = result.split("---")
        body = parts[-1]
        assert "This is the abstract." in body

    def test_editor_as_author_fallback(self):
        entry = {
            "title": "T",
            "author": "",
            "editor": "Editor, A",
            "year": "2020",
            "entry_type": "collection",
            "shorttitle": "",
            "location": "",
            "booktitle": "",
            "journaltitle": "",
            "volume": "",
            "number": "",
            "pages": "",
            "url": "",
            "date": "",
            "abstract": "",
        }
        result = generate_work_page(entry)
        assert 'author: "A Editor"' in result


# ---------------------------------------------------------------------------
# slug-collision handling
# ---------------------------------------------------------------------------

class TestWorkSlugCollisions:
    def test_prefers_existing_page_match(self, tmp_path):
        entry_book = {
            "cite_key": "Shafer-Landau2006OxfordStudiesMetaethics",
            "entry_type": "book",
            "author": "Shafer-Landau, Russ",
            "editor": "",
            "title": "Oxford studies in metaethics",
            "year": "2006",
            "shorttitle": "",
            "location": "Oxford",
            "booktitle": "",
            "journaltitle": "",
            "volume": "1",
            "number": "",
            "pages": "",
            "url": "",
            "date": "",
            "abstract": "",
            "_source_index": 1,
        }
        entry_collection = {
            **entry_book,
            "cite_key": "ShaferLandau2006OxfordStudiesMetaethics",
            "entry_type": "collection",
            "author": "",
            "editor": "Shafer-Landau, Russ",
        }
        work_path = tmp_path / "shafer-landau-2006-oxford-studies-metaethics.md"
        work_path.write_text(generate_work_page(entry_book))

        chosen = select_canonical_work_entry([entry_collection, entry_book], work_path)
        assert chosen["cite_key"] == "Shafer-Landau2006OxfordStudiesMetaethics"

    def test_generate_work_pages_does_not_raise_on_collisions(self, tmp_path):
        works_dir = tmp_path / "works"
        original = _mod.WORKS_DIR
        original_metadata = _mod.WORK_METADATA_PATH
        _mod.WORKS_DIR = works_dir
        _mod.WORK_METADATA_PATH = tmp_path / "data" / "works.json"
        try:
            stats = generate_work_pages_for_test({
                "KabatZinn1991FullCatastropheLiving": {
                    "cite_key": "KabatZinn1991FullCatastropheLiving",
                    "entry_type": "book",
                    "author": "Kabat Zinn, Jon",
                    "editor": "",
                    "title": "Full catastrophe living: Using wisdom of your body and mind to face stress, pain, and illness",
                    "year": "1991",
                    "shorttitle": "",
                    "location": "New York",
                    "booktitle": "",
                    "journaltitle": "",
                    "volume": "",
                    "number": "",
                    "pages": "",
                    "url": "",
                    "date": "",
                    "abstract": "",
                    "_source_index": 0,
                },
                "Kabat-Zinn1991FullCatastropheLiving": {
                    "cite_key": "Kabat-Zinn1991FullCatastropheLiving",
                    "entry_type": "book",
                    "author": "Kabat-Zinn, Jon",
                    "editor": "",
                    "title": "Full Catastrophe Living: Using the Wisdom of Your Body and Mind to Face Stress, Pain, and Illness",
                    "year": "1991",
                    "shorttitle": "",
                    "location": "New York",
                    "booktitle": "",
                    "journaltitle": "",
                    "volume": "",
                    "number": "",
                    "pages": "",
                    "url": "",
                    "date": "",
                    "abstract": "",
                    "_source_index": 5,
                },
            })
        finally:
            _mod.WORKS_DIR = original
            _mod.WORK_METADATA_PATH = original_metadata

        assert stats["created"] == 1
        work_path = works_dir / "kabat-zinn-1991-full-catastrophe-living.md"
        assert work_path.exists()
        assert "Using the Wisdom of Your Body and Mind" in work_path.read_text()
        assert (_mod.WORK_METADATA_PATH == original_metadata)


# ---------------------------------------------------------------------------
# clean_work_field: LaTeX text commands and invisible characters
# ---------------------------------------------------------------------------

clean_work_field = _mod.clean_work_field


class TestCleanWorkFieldLatex:
    def test_resolves_textbar_with_brace_argument(self):
        assert clean_work_field(r"1h 2m \textbar{} TV-MA.") == "1h 2m | TV-MA."

    def test_resolves_command_touching_following_text(self):
        assert clean_work_field(r"up by \textasciitilde9\%") == "up by ~9%"

    def test_resolves_backslash_command(self):
        # The replacement is itself a backslash, which must not be read as
        # a regex template escape.
        assert clean_work_field(r"a \textbackslash{} b") == "a \\ b"

    def test_resolves_angle_bracket_commands(self):
        assert clean_work_field(r"x \textgreater y, p \textless 0.05") == (
            "x > y, p < 0.05")

    def test_longer_command_name_wins_over_shorter_prefix(self):
        assert clean_work_field(r"\textasciicircum{}2") == "^2"

    def test_leaves_ordinary_text_alone(self):
        assert clean_work_field("plain text & stuff") == "plain text & stuff"

    def test_still_strips_braces_and_unescapes(self):
        assert clean_work_field(r"{The} 50\% case") == "The 50% case"

    def test_strips_zero_width_characters(self):
        assert clean_work_field("a​b‌‍c﻿d") == "abcd"


# ---------------------------------------------------------------------------
# Duplicate work pages: canonical assignment
# ---------------------------------------------------------------------------

_duplicate_primary_slug = _mod._duplicate_primary_slug
assign_duplicate_canonicals = _mod.assign_duplicate_canonicals


class TestDuplicatePrimarySlug:
    def test_prefers_slug_without_disambiguator_letter(self):
        assert _duplicate_primary_slug(
            ["guzey-2022-theses-sleep", "guzey-2022-theses-sleepb"]
        ) == "guzey-2022-theses-sleep"

    def test_handles_disambiguator_separated_by_hyphen(self):
        assert _duplicate_primary_slug(
            ["evans-2022-extropias-children-7", "evans-2022-extropias-children-7-b"]
        ) == "evans-2022-extropias-children-7"

    def test_prefers_more_descriptive_slug_when_neither_is_decorated(self):
        assert _duplicate_primary_slug(
            ["godwin-1793", "godwin-1793-enquiry-concerning-political"]
        ) == "godwin-1793-enquiry-concerning-political"

    def test_is_deterministic_when_both_are_decorated(self):
        group = ["leffler-2010-cambridge-history-coldb",
                 "leffler-2010-cambridge-history-colda"]
        assert (_duplicate_primary_slug(group)
                == _duplicate_primary_slug(list(reversed(group)))
                == "leffler-2010-cambridge-history-colda")


def _entry(cite_key, title, abstract=""):
    return {
        "cite_key": cite_key, "entry_type": "online", "author": "Doe, Jane",
        "editor": "", "title": title, "year": "2022", "shorttitle": "",
        "location": "", "booktitle": "", "journaltitle": "", "volume": "",
        "number": "", "pages": "", "url": "", "date": "", "abstract": abstract,
        "_source_index": 0,
    }


class TestAssignDuplicateCanonicals:
    def test_identical_pages_get_a_canonical(self):
        slug_to_entry = {
            "doe-2022-thing": _entry("Doe2022Thing", "A thing"),
            "doe-2022-thingb": _entry("Doe2022Thingb", "A thing"),
        }
        assert assign_duplicate_canonicals(
            list(slug_to_entry), slug_to_entry
        ) == {"doe-2022-thingb": "doe-2022-thing"}

    def test_pages_that_differ_are_left_alone(self):
        slug_to_entry = {
            "doe-2022-thing": _entry("Doe2022Thing", "A thing"),
            "doe-2022-other": _entry("Doe2022Other", "Another thing"),
        }
        assert assign_duplicate_canonicals(list(slug_to_entry), slug_to_entry) == {}

    def test_canonical_is_emitted_in_front_matter(self):
        page = generate_work_page(_entry("Doe2022Thing", "A thing"),
                                  "doe-2022-thing")
        assert 'canonical: "/works/doe-2022-thing/"' in page

    def test_no_canonical_key_when_page_is_its_own_canonical(self):
        assert "canonical:" not in generate_work_page(
            _entry("Doe2022Thing", "A thing"))


# ---------------------------------------------------------------------------
# normalize_external_url
# ---------------------------------------------------------------------------

normalize_external_url = _mod.normalize_external_url


class TestNormalizeExternalUrl:
    def test_absolute_url_is_kept(self):
        assert normalize_external_url("https://x.com/a") == "https://x.com/a"

    def test_non_http_scheme_is_kept(self):
        assert normalize_external_url("mailto:a@b.com") == "mailto:a@b.com"

    def test_bare_host_gains_a_scheme(self):
        # Without this, the browser resolves the href relative to the work
        # page and the link 404s.
        assert normalize_external_url("www.reddit.com/r/emacs/x") == (
            "https://www.reddit.com/r/emacs/x")

    def test_host_without_path_gains_a_scheme(self):
        assert normalize_external_url("www.covid-19-mc.ca") == (
            "https://www.covid-19-mc.ca")

    def test_protocol_relative_url_gains_a_scheme(self):
        assert normalize_external_url("//cdn.example.com/a") == (
            "https://cdn.example.com/a")

    def test_foreign_site_relative_path_is_dropped(self):
        # Scraped from another site without its host; unusable here.
        assert normalize_external_url("/文章/关于ai未来的未决辩论") == ""

    def test_bare_doi_is_not_mistaken_for_a_host(self):
        assert normalize_external_url("10.1234/journal.pone") == ""

    def test_non_url_junk_is_dropped(self):
        for junk in ("9789505330188", "#", "MetaPress", "Pett1974Pacific"):
            assert normalize_external_url(junk) == ""

    def test_empty_stays_empty(self):
        assert normalize_external_url("") == ""

    def test_braces_are_stripped_before_inspection(self):
        assert normalize_external_url("{https://x.com/a}") == "https://x.com/a"

    def test_dropped_url_produces_no_front_matter_key(self):
        entry = _entry("Doe2022Thing", "A thing")
        entry["url"] = "/文章/关于ai"
        assert "external_url" not in generate_work_page(entry)



class TestTlonPublicationStatus:
    """A Tlön translation is linked only once Tlön's API lists it as live."""

    URL = "https://altruismoeficaz.net/articulos/el-rey-y-el-golem"
    KEY = "Animations2024KingAndGolemEs"

    def _entries(self, tmp_bib, from_db=True):
        # main() marks the entries parsed from lib.TLON_DB_BIB.
        path = tmp_bib(f'''@online{{{self.KEY},
 langid = {{spanish}},
 title = {{El rey y el gólem}},
 author = {{Rational Animations}},
 date = {{2026-06-06}},
 url = {{{self.URL}}},
 database = {{Tlön}}
}}''')
        entries = {e["cite_key"]: e for e in _mod._parse_bib_entries_for_works(path)}
        for entry in entries.values():
            entry[_mod.TLON_DB_FIELD] = from_db
        return entries

    def test_unpublished_translation_gets_no_link(self, tmp_bib):
        entries = self._entries(tmp_bib)
        assert _mod.mark_tlon_publication(entries, frozenset()) == 1
        entry = entries[self.KEY]
        assert "external_url" not in generate_work_page(entry)
        assert _mod.work_metadata(entry)["external_url"] == ""

    def test_published_translation_keeps_its_link(self, tmp_bib):
        entries = self._entries(tmp_bib)
        assert _mod.mark_tlon_publication(entries, frozenset({self.KEY})) == 0
        entry = entries[self.KEY]
        assert f'external_url: "{self.URL}"' in generate_work_page(entry)
        assert _mod.work_metadata(entry)["external_url"] == self.URL

    def test_tlon_entry_without_status_is_an_error(self, tmp_bib):
        import pytest
        entry = self._entries(tmp_bib)[self.KEY]
        with pytest.raises(ValueError, match="publication status not loaded"):
            generate_work_page(entry)

    def test_tlon_entries_outside_db_bib_need_no_status(self, tmp_bib):
        # stable.bib's Tlön originals are unknown to the status API.
        entries = self._entries(tmp_bib, from_db=False)
        assert _mod.mark_tlon_publication(entries, frozenset()) == 0
        assert _mod.work_metadata(entries[self.KEY])["external_url"] == self.URL

    def test_failed_status_request_stops_the_run(self, monkeypatch):
        import pytest
        def refuse(*args, **kwargs):
            raise OSError("connection refused")
        monkeypatch.setattr(_mod.urllib.request, "urlopen", refuse)
        with pytest.raises(SystemExit, match="could not read Tlön publication statuses"):
            _mod.fetch_tlon_live_keys()
