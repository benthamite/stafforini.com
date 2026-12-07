#!/usr/bin/env python3
"""Acquire PDFs for existing bibliography entries that lack one.

The job reads every bibliography file named in download-missing-pdfs.json and
runs two phases, each bounded and serial:

- Papers (articles, chapters): `paper-fetch get` by DOI or title, which checks
  that the file matches the work; a job it leaves for a browser runs through
  `paper-fetch browse`. No agent reviews them.
- Books (books, edited volumes): one agent worker per book acquires, reviews
  and selects a PDF. The driver runs Anna's Archive search for it beforehand,
  because the worker's sandbox cannot launch a browser.

Both stop at `staged`: nothing here touches the bibliography or Pablo's
running Emacs. Emacs attaches staged PDFs itself (`ebib-extras-pdf-queue-drain'
in dotfiles), pulling work from this job's state directory.

paper-fetch is the only downloader. A broken tool, a missing browser or a
lapsed membership fails the run; only its `unavailable` status records a gap.
"""

from __future__ import annotations

import argparse
import collections
import fcntl
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import time

sys.dont_write_bytecode = True
SCRIPT_DIR = Path(__file__).resolve().parent
DEFAULT_STATE = Path.home() / ".local/state/download-missing-pdfs"
CONFIG_FILE = SCRIPT_DIR / "download-missing-pdfs.json"
PAPER_FETCH = str(Path.home() / "repos/dotfiles/bin/paper-fetch")
# paper-fetch's quota ledger lives here; a worker that stages a book writes it.
PAPER_FETCH_STATE = Path.home() / ".local/state/paper-fetch"
FIX_LIST = "fix-list.org"
DAY = 86400
CODEX = str(Path.home() / "repos/dotfiles/bin/codex-runtime")
OP_SANDBOX_HELPER = Path.home() / "repos/dotfiles/bin/op_automations_sandbox.py"
ACCOUNT_HOME = Path.home() / "repos/dotfiles/bin/agent-account-home"
QUEUE_LIBRARY = Path.home() / "repos/dotfiles/lib/python/pdf_queue_state.py"
IDENTITY_FIELDS = ("title", "edition", "date", "isbn", "language")
CONFIG_TYPES = {"bibliographies": list, "book_types": list, "paper_types": list,
                "codex_account": str, "budget_group": str, "book_limit": int,
                "paper_limit": int, "paper_seconds": int, "run_seconds": int,
                "retry_days": dict, "prune": bool, "library": str}


def load_config(path=CONFIG_FILE):
    """Read the job's configuration; every key is required and typed."""
    config = json.loads(Path(path).read_text())
    if not isinstance(config, dict) or set(config) != set(CONFIG_TYPES):
        raise ValueError(f"{path} must define exactly: {', '.join(sorted(CONFIG_TYPES))}")
    for name, kind in CONFIG_TYPES.items():
        if not isinstance(config[name], kind) or (kind is int and isinstance(config[name], bool)):
            raise ValueError(f"{path}: {name} must be a {kind.__name__}")
    if not config["bibliographies"] or set(config["book_types"]) & set(config["paper_types"]):
        raise ValueError(f"{path}: name at least one bibliography, and no type twice")
    if not re.fullmatch(r"[A-Za-z0-9_-]+", config["codex_account"]):
        raise ValueError(f"{path}: invalid Codex account name")
    if set(config["retry_days"]) != {"unavailable", "needs-person"}:
        raise ValueError(f"{path}: retry_days needs unavailable and needs-person")
    return config


def adapter():
    spec = importlib.util.spec_from_file_location(
        "missing_pdf_inventory", SCRIPT_DIR / "missing_pdf_inventory.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def queue_state():
    """The ledger rules shared with the Emacs drain (dotfiles pdf_queue_state)."""
    module = sys.modules.get("pdf_queue_state")
    if module is None:
        spec = importlib.util.spec_from_file_location("pdf_queue_state", QUEUE_LIBRARY)
        if spec is None or spec.loader is None:
            raise ValueError(f"Cannot load the PDF queue ledger library: {QUEUE_LIBRARY}")
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
        sys.modules["pdf_queue_state"] = module
    return module


def read_state(path):
    if not path.exists():
        return {"version": 1, "books": {}}
    return queue_state().validate(json.loads(path.read_text()), str(path))


def save_record(args, state, key, record):
    """Write KEY's record (None deletes it) without touching other records.

    The drain changes staged records concurrently, so the ledger is re-read
    under its shared lock and only KEY changes. STATE is refreshed in place.
    """
    if record is None:
        fresh = queue_state().update_record(args.state_dir, key, delete=True)
    else:
        fresh = queue_state().update_record(args.state_dir, key, record=record)
    state["books"] = fresh["books"]
    if record is not None:
        state["books"][key] = record


def write_json(path, value):
    """Replace one private state file atomically on its own filesystem."""
    temporary = None
    try:
        with tempfile.NamedTemporaryFile("w", dir=path.parent, delete=False) as handle:
            temporary = Path(handle.name)
            json.dump(value, handle, indent=2)
            handle.write("\n")
            handle.flush()
            os.fsync(handle.fileno())
        temporary.replace(path)
    finally:
        if temporary is not None and temporary.exists():
            temporary.unlink()


def parked(record, work, now):
    """Whether RECORD keeps WORK out of tonight's attempts.

    An entry whose metadata must be corrected waits until its identity
    changes. So does an entry with no working PDF link while a PDF named for
    it already sits in the library: acquiring another copy would collide with
    that file at attachment, and whether it belongs there is Pablo's call. A confirmed gap or a step that needs a person waits until its
    `retry_after` time.
    """
    if work.get("library_pdf"):
        return True
    if record.get("outcome") == "metadata":
        return record.get("identity") == identity(work)
    return record.get("retry_after", 0) > now


def select_works(works, state, limit, only="", now=None):
    """Choose the least recently attempted works the drain does not own.

    Staged, claimed (attaching) and attach-error records wait for Emacs or for
    Pablo; acquiring them again would duplicate a reviewed PDF. Parked records
    are skipped unless ONLY names the work.
    """
    now = time.time() if now is None else now
    records = state["books"]
    owned = queue_state().DRAIN_OWNED
    selected = [work for work in works if (not only or work["key"] == only)
                and records.get(work["key"], {}).get("status") not in owned
                and (only or not parked(records.get(work["key"], {}), work, now))]
    return sorted(selected, key=lambda work: (
        records.get(work["key"], {}).get("last_attempt", 0), work["key"]))[:limit]


def library_pdf(work, inspection, library):
    """The PDF already in LIBRARY under WORK's key or its broken link's name, or ''."""
    folder = Path(library).expanduser()
    linked = inspection.extract_pdf_path(work.get("file") or "")
    for name in (f"{work['key']}.pdf", linked.name if linked else ""):
        if name and (folder / name).is_file():
            return str(folder / name)
    return ""


def configured_kinds(config):
    return {**{name: "paper" for name in config["paper_types"]},
            **{name: "book" for name in config["book_types"]}}


def inventory(args, inspection):
    """Every configured entry that lacks a PDF, as (papers, books).

    A key that recurs across bibliography files is taken from the first file
    and reported: the ledger and the drain identify a work by its key alone.
    """
    config = args.config
    kinds = configured_kinds(config)
    seen, works, repeated = set(), {"paper": [], "book": []}, []
    for bib in args.bibs:
        entries = inspection.parse_bib_works(bib, set(kinds))
        for work in inspection.books_missing_pdf(entries, include_broken=True):
            if work["key"] in seen:
                repeated.append(work["key"])
                continue
            seen.add(work["key"])
            work["library_pdf"] = library_pdf(work, inspection, config["library"])
            works[kinds[work.get("type") or "book"]].append(work)
    if repeated:
        print("Skipped keys that recur across bibliography files: " + ", ".join(sorted(repeated)),
              file=sys.stderr)
    return works["paper"], works["book"]


def agent_environment(account, environ=None):
    """The worker's environment, pinned to the Codex account named ACCOUNT.

    The job belongs to one account whichever account Pablo's sessions use, so
    neither ~/.codex-current-account nor an inherited CODEX_HOME is consulted.
    ACCOUNT must be a plain account: pool routing needs the running Emacs,
    which an unattended job must not consult.
    """
    env = dict(os.environ if environ is None else environ)
    for name in list(env):
        if name.endswith("_BUFFER_NAME") or name in {
            "CODEX_THREAD_ID", "CODEX_SESSION_ID", "CLAUDE_SESSION_ID",
            "CLAUDECODE", "CODEX_INTERNAL_ORIGINATOR_OVERRIDE",
        }:
            env.pop(name, None)
    if not re.fullmatch(r"[A-Za-z0-9_-]+", account):
        raise ValueError("Invalid Codex account selector")
    completed = subprocess.run(
        [sys.executable, str(ACCOUNT_HOME), "codex", account],
        capture_output=True, text=True, timeout=20, env=env)
    if completed.returncode:
        detail = completed.stderr.strip() or completed.stdout.strip() or "no diagnostic output"
        raise ValueError(
            f"Could not resolve Codex account {account} "
            f"(exit {completed.returncode}): {detail[:2000]}")
    lines = completed.stdout.splitlines()
    if len(lines) != 1 or not lines[0]:
        raise ValueError("Codex account has no configured home")
    selected = Path(lines[0])
    if not selected.is_absolute() or not selected.is_dir():
        raise ValueError(f"Selected Codex account directory is missing: {selected}")
    env["CODEX_HOME"] = str(selected)
    return env


def worker_permission_flags():
    """Compose the broker's app-data denial with the worker's write limits.

    macOS refuses nested Seatbelt initialization. The broker can reuse this
    sandbox only after its own policy checker confirms all container denials.
    Discover those paths through the broker's maintained implementation.
    """
    spec = importlib.util.spec_from_file_location("pdf_broker_sandbox", OP_SANDBOX_HELPER)
    if spec is None or spec.loader is None:
        raise ValueError("Cannot load the credential broker's sandbox policy")
    policy = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(policy)
    filesystem = {":root": "read", ":workspace_roots": "write",
                  ":tmpdir": "write", ":slash_tmp": "write"}
    filesystem.update({str(path): "deny" for path in policy.container_paths(Path.home())})
    rules = ",".join(f"{json.dumps(path)}={json.dumps(access)}"
                     for path, access in filesystem.items())
    return ["-c", 'default_permissions="pdf_acquisition"',
            "-c", f"permissions.pdf_acquisition.filesystem={{{rules}}}",
            "-c", "permissions.pdf_acquisition.network.enabled=true"]


def run_agent(command, prompt, attempt, timeout, env):
    """Bound the owned child group; never signal the persistent Emacs server."""
    with (attempt / "events.jsonl").open("w") as stdout, (attempt / "stderr.log").open("w") as stderr:
        process = subprocess.Popen(command, stdin=subprocess.PIPE, stdout=stdout,
                                   stderr=stderr, cwd=attempt, env=env,
                                   start_new_session=True, text=True)
        try:
            process.communicate(prompt, timeout=timeout)
        except BaseException as exc:
            # Only this process group was created by this invocation. The
            # caller records the book as an error; its attempt is retained.
            try:
                os.killpg(process.pid, signal.SIGTERM)
            except ProcessLookupError:
                pass
            try:
                process.wait(timeout=5)
            except subprocess.TimeoutExpired:
                pass
            # The leader exiting does not prove its tools exited. Kill any
            # remaining members of this owned group, including TERM-ignoring
            # descendants, before releasing the batch lock.
            try:
                os.killpg(process.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            process.wait()
            if isinstance(exc, subprocess.TimeoutExpired):
                raise RuntimeError(f"Agent timed out after {timeout}s") from exc
            raise
    if process.returncode:
        raise RuntimeError(f"Agent exited {process.returncode}; see {attempt / 'stderr.log'}")


def artifact_path(value, attempt):
    if not isinstance(value, str) or not value:
        raise ValueError("Review artifact path is missing")
    path = Path(value)
    if (not path.is_absolute() or not path.resolve().is_relative_to(attempt.resolve())
            or not path.is_file()):
        raise ValueError("Review artifact must be a real file inside this attempt")
    return path


def identity(book):
    """The bibliographic identity a staged PDF was reviewed against.

    The drain compares it with the entry before attaching, so an entry edited
    in the meantime is not given a PDF reviewed for different metadata.
    """
    fields = {name: " ".join(str(book.get(name) or "").split()) for name in IDENTITY_FIELDS}
    return {"key": book["key"], "type": book.get("type") or "book", **fields}


def validate_review(result, attempt, inspection, book):
    """Recheck retained byte-bound review structure, not semantic judgments."""
    evidence = json.loads(artifact_path(result["evidence"], attempt).read_text())
    if not isinstance(evidence, dict):
        raise ValueError("Review evidence must be a JSON object")
    for name, expected in (("staged_file", result["file"]),
                           ("staged_sha256", result["sha256"])):
        if evidence.get(name) != expected:
            raise ValueError(f"Review evidence disagrees with result: {name}")
    inventory_path = artifact_path(evidence.get("inventory"), attempt)
    reviews_path = artifact_path(evidence.get("reviews"), attempt)
    selection_path = artifact_path(evidence.get("selection"), attempt)
    reviews = json.loads(reviews_path.read_text())
    selection = json.loads(selection_path.read_text())
    if (not isinstance(selection, dict) or selection.get("status") != "ok"
            or not isinstance(selection.get("selected"), dict)):
        raise ValueError("Saved book selection is not successful")
    selected = selection["selected"]
    original = artifact_path(selected.get("file"), attempt)
    if original.resolve() == Path(result["file"]).resolve():
        raise ValueError("Staged copy must be separate from the reviewed original")
    if selected.get("sha256") != result["sha256"]:
        raise ValueError("Staged copy is not byte-identical to the selected PDF")
    if selection.get("identity") != identity(book):
        raise ValueError("Saved selection identity does not match the entry it was reviewed for")
    language = selection.get("language")
    if not isinstance(language, str) or not re.fullmatch(r"[a-z][a-z-]*", language):
        raise ValueError("Saved selection lacks the verified document language")
    library = inspection.paper_fetch
    try:
        inventory = library.read_book_candidates(inventory_path)
        # Shared selection validates matching targets, all required verified
        # checks, and each candidate's retained PDF against its review hashes.
        actual = library.select_book_candidate(inventory, reviews)
    except library.PaperFetchError as exc:
        raise ValueError(f"Invalid retained book review: {exc}") from exc
    if actual.get("status") != "ok" or not actual.get("selected"):
        raise ValueError("Retained reviews no longer select an eligible PDF")
    for name in ("md5", "sha256", "size_bytes", "file"):
        if name not in selected or selected[name] != actual["selected"].get(name):
            raise ValueError(f"Saved selection disagrees with retained reviewed PDF: {name}")


# The task prompt separates per-book outcomes from systemic failures, but
# workers blur them, so the driver applies the rule to the reason. A refused
# acquisition route is a deferral, so one book cannot stop the queue. A missing
# or challenged browser is not such a route: the driver runs the browser step
# itself and fails the run when it breaks, so a worker error that only names
# the browser stays an error. A reason naming a systemic failure (credentials,
# Emacs, a crash, the runtime, the agent's own guard or sandbox) is an error
# even when the worker said "deferred", so a broken credential path fails the
# job visibly. A reason naming both is an error. Systemic terms are phrased
# narrowly enough that bibliographic text such as "Sidney Hook" or "The Crash
# of 1929" does not match.
ROUTE_REFUSAL_RE = re.compile(
    r"security policy|access (?:was )?(?:denied|refused|rejected|blocked)"
    r"|(?:denied|refused|rejected|blocked)\b[^.]*\baccess"
    r"|http 403|required approval|approval forbidden", re.I)
# What a worker may say about a deferral: the entry itself must be corrected
# before any PDF can be matched to it (`metadata`), or nothing in particular.
WORKER_CATEGORIES = {"", "metadata"}
SYSTEMIC_FAILURE_RE = re.compile(
    r"credential|secret key|member key|api key|authentication|1password|\bemacs\b|traceback"
    r"|\bcrashed\b|\b(?:import|worker|agent|process|helper|tool|hook) crash|runtime|agent-guard"
    r"|tool calls?\b|security-hook|\bhooks? (?:crash|fail|error|denied|blocked)|sandbox|permission profile",
    re.I)


def outcome_status(result):
    """The ledger status for a validated worker result."""
    reason = result["reason"]
    if result["status"] == "deferred" and SYSTEMIC_FAILURE_RE.search(reason):
        return "error"
    if (result["status"] == "error" and not result["operation_id"] and not result["file"]
            and ROUTE_REFUSAL_RE.search(reason) and not SYSTEMIC_FAILURE_RE.search(reason)):
        return "deferred"
    return result["status"]


def validate_result(result, book, attempt, inspection):
    fields = {"status", "key", "reason", "category", "file", "sha256", "operation_id", "evidence"}
    if (not isinstance(result, dict) or set(result) != fields
            or any(not isinstance(result[field], str) for field in fields)):
        raise ValueError("Agent result has invalid fields")
    if result["key"] != book["key"] or result["status"] not in {"staged", "deferred", "error"}:
        raise ValueError("Agent result has wrong key or status")
    if not result["reason"].strip():
        raise ValueError("Agent result requires an explicit reason")
    if result["category"] not in WORKER_CATEGORIES or (
            result["category"] and result["status"] != "deferred"):
        raise ValueError("Agent result has an invalid category")
    evidence = Path(result["evidence"])
    if not evidence.is_absolute() or not evidence.resolve().is_relative_to(attempt.resolve()) or not evidence.is_file():
        raise ValueError("Agent evidence must be a real file inside this attempt")
    if result["status"] != "staged":
        return
    if result["operation_id"]:
        raise ValueError("A staged result must not start an Ebib operation")
    pdf = Path(result["file"])
    if (not pdf.is_absolute() or pdf.suffix.lower() != ".pdf" or not pdf.is_file()
            or pdf.stat().st_size == 0 or not pdf.resolve().is_relative_to(attempt.resolve())):
        raise ValueError("Staged copy is not a nonempty PDF inside this attempt")
    with pdf.open("rb") as handle:
        if handle.read(5) != b"%PDF-":
            raise ValueError("Staged copy lacks a PDF header")
        handle.seek(0)
        digest = hashlib.file_digest(handle, "sha256").hexdigest()
    if digest != result["sha256"]:
        raise ValueError("Staged copy SHA-256 does not match the reported hash")
    validate_review(result, attempt, inspection, book)


# Events a worker emits when its turn fails before the model acts: the session
# opens, the connection is retried and the turn fails. Any other event (a
# message, a command, a tool call, a file change) means work may have begun.
IDLE_EVENTS = {"thread.started", "turn.started", "error", "turn.failed"}


def attempt_never_acted(record):
    """Whether a running record's saved events prove its worker did nothing.

    A worker that cannot reach the model exits nonzero without running a tool,
    so no Ebib operation can be pending. Anything unreadable, unexpected or
    absent leaves the record unfinished.
    """
    if record.get("operation_id") or not isinstance(record.get("attempt"), str):
        return False
    attempt = Path(record["attempt"])
    if (attempt / "result.json").exists():
        return False
    try:
        events = [json.loads(line) for line in (attempt / "events.jsonl").read_text().splitlines()]
    except (OSError, ValueError):
        return False
    failed = False
    for event in events:
        if not isinstance(event, dict):
            return False
        kind = event.get("type")
        if kind in {"item.started", "item.completed"}:
            item = event.get("item")
            if not isinstance(item, dict) or item.get("type") != "error":
                return False
        elif kind not in IDLE_EVENTS:
            return False
        failed = failed or kind == "turn.failed"
    return failed


def recover(args, state):
    """Settle records a previous batch left `running`, before any new attempt."""
    # A turn that failed before acting must not block every later batch. The
    # released book returns to the front of the queue as unattempted.
    released = [key for key, record in state["books"].items()
                if record.get("status") == "running" and attempt_never_acted(record)]
    if released:
        print("Released attempts that failed before the worker acted: " + ", ".join(released),
              file=sys.stderr)
    for key in released:
        if args.dry_run:
            del state["books"][key]
        else:
            save_record(args, state, key, None)
    # Any other running record without an operation is an attempt whose batch
    # ended without a result (a timeout, a crash, a killed batch). The batch
    # lock proves no worker still owns it, and workers only write their attempt
    # directory, so no Ebib operation can be pending: record the attempt as a
    # per-book error (it rotates to the back of the queue) and go on. A record
    # that names an operation still blocks until reconciled.
    interrupted = [key for key, record in state["books"].items()
                   if record.get("status") == "running" and not record.get("operation_id")]
    if interrupted:
        print("Recorded interrupted attempts as errors: " + ", ".join(interrupted),
              file=sys.stderr)
    for key in interrupted:
        record = {**state["books"][key], "status": "error",
                  "reason": "Attempt ended without a worker result; attempt directory retained"}
        if args.dry_run:
            state["books"][key] = record
        else:
            save_record(args, state, key, record)
    unfinished = [key for key, record in state["books"].items()
                  if record.get("status") == "running"
                  or (record.get("status") in {"error", "deferred"} and record.get("operation_id"))]
    if unfinished:
        raise RuntimeError("Incomplete prior attempt; reconcile evidence and pending Ebib operations before retry: " + ", ".join(unfinished))


def paper_fetch(arguments, timeout):
    """Run one paper-fetch command that prints JSON; return (exit code, JSON).

    Output that is not a JSON object means the tool itself failed (a missing
    runtime, a browser that cannot start), which is never a per-work outcome.
    """
    completed = subprocess.run([PAPER_FETCH, *map(str, arguments)], capture_output=True,
                               text=True, timeout=timeout)
    try:
        outcome = json.loads(completed.stdout)
    except ValueError:
        outcome = None
    if not isinstance(outcome, dict):
        detail = (completed.stderr.strip() or completed.stdout.strip() or "no output")[-1500:]
        raise RuntimeError(f"paper-fetch {arguments[0]} failed (exit {completed.returncode}): {detail}")
    return completed.returncode, outcome


def plain(value):
    """A BibTeX field value as plain text."""
    return " ".join(str(value or "").replace("{", "").replace("}", "").split())


def first_surname(author):
    """The first author's surname from a BibTeX name list, or an empty string."""
    first = re.split(r"\s+and\s+", plain(author))[0]
    if "," in first:
        return first.split(",")[0].strip()
    return first.split()[-1] if first.split() else ""


# Function words that mark each language and are rare in the others. Only
# languages listed here can be detected; any other entry needs its langid set.
LANGUAGE_WORDS = {
    "english": "the and of that with which this from are was have not".split(),
    "spanish": "el los las del y que por una con como pero más".split(),
    "french": "le les des et est dans une pour qui du pas sur avec".split(),
    "german": "der die und das ist nicht den von zu mit sich auf".split(),
    "italian": "il di che è per non della gli sono nel alla anche".split(),
    "portuguese": "do da dos das em não uma os são pelo ao também".split(),
}


def detect_language(text):
    """The langid of TEXT when its function words settle it clearly, else ''."""
    words = re.findall(r"[^\W\d_]+", text.lower())[:30000]
    if len(words) < 300:
        return ""
    counts = collections.Counter(words)
    scores = sorted(((sum(counts[word] for word in marks), name)
                     for name, marks in LANGUAGE_WORDS.items()), reverse=True)
    (best, name), (second, _) = scores[0], scores[1]
    return name if best >= 0.06 * len(words) and best >= 1.5 * second else ""


def paper_outcome(args, inspection, paper, attempt):
    """Fetch PAPER into ATTEMPT; return (tool status, reason, file).

    A job paper-fetch leaves for a browser, including the slow copy offered
    when the fast downloads are spent, runs at once in its own browser.
    """
    download = attempt / "download"
    doi = re.sub(r"^https?://(?:dx\.)?doi\.org/", "", plain(paper.get("doi")), flags=re.I)
    command = ["get", doi or plain(paper["title"]), "--out", download, "--jobs", attempt / "jobs",
               "--name", paper["key"], "--budget-group", args.config["budget_group"], "--json"]
    surname = first_surname(paper.get("author"))
    if not doi and surname:
        command += ["--author", surname]
    _, outcome = paper_fetch(command, 600)
    write_json(attempt / "get.json", outcome)
    status, reason, file = outcome.get("status"), outcome.get("reason") or "", outcome.get("file") or ""
    job = (outcome.get("browser_job") or {}).get("path")
    if status in {"needs-browser", "quota"} and job:
        _, report = paper_fetch(["browse", job, "--out", download, "--name", paper["key"],
                                 "--lock-wait", 600, "--json"], 1500)
        write_json(attempt / "browse.json", report)
        entries = report.get("jobs") or []
        if entries:
            status, file = entries[0].get("status"), entries[0].get("file") or ""
            reason = f"Browser job: {status}" + (f"; before it, {reason}" if reason else "")
        elif status == "needs-browser":
            status, reason = "transient", report.get("message") or "The browser job did not run"
    return status, reason or str(status), file


def stage_paper(inspection, paper, attempt, file, reason):
    """Write the files the Emacs drain reads for a fetched PAPER.

    Return the result, or None when the document's language is unknown: the
    drain attaches only a PDF whose language is settled.
    """
    pdf = Path(file)
    language = plain(paper.get("language")).lower()
    if not language:
        language = detect_language(inspection.paper_fetch.pdf_text(pdf))
    if not language:
        return None
    with pdf.open("rb") as handle:
        digest = hashlib.file_digest(handle, "sha256").hexdigest()
    write_json(attempt / "selection.json", {"status": "ok", "identity": identity(paper),
                                            "language": language})
    result = {"status": "staged", "key": paper["key"], "reason": reason, "category": "",
              "file": str(pdf), "sha256": digest, "operation_id": "",
              "evidence": str(attempt / "get.json")}
    write_json(attempt / "result.json", result)
    return result


def existing_attachment(inspection, work):
    """Read the saved entry again before handing a reviewed copy to Emacs."""
    for current in inspection.parse_bib_works(Path(work["bibliography"]), {work["type"]}):
        if current["key"] == work["key"]:
            pdf = inspection.extract_pdf_path(current.get("file") or "")
            return pdf if pdf and pdf.is_file() else None
    return None


def fetch_papers(args, inspection, state, papers, deadline):
    """Fetch each of PAPERS; return 1 when the tool failed on any of them."""
    retry_days = args.config["retry_days"]
    failures = 0
    for paper in papers:
        if time.time() >= deadline:
            print("Paper phase stopped at its time limit", file=sys.stderr)
            break
        key = paper["key"]
        previous = state["books"].get(key)
        attempt = Path(tempfile.mkdtemp(prefix="attempt-", dir=args.state_dir))
        write_json(attempt / "input.json", {"entry": paper, "identity": identity(paper),
                                            "bibliography": paper["bibliography"],
                                            "attempt": str(attempt)})
        record = {"last_attempt": time.time(), "status": "running", "attempt": str(attempt),
                  "kind": "paper"}
        save_record(args, state, key, record)
        try:
            status, reason, file = paper_outcome(args, inspection, paper, attempt)
        except Exception as exc:
            record.update(status="error", reason=f"paper-fetch failed: {exc}"[:2000])
            save_record(args, state, key, record)
            raise
        if status in {"blocked", "quota"}:
            # Not an attempt at this paper: it keeps its place in the queue.
            save_record(args, state, key, previous)
            shutil.rmtree(attempt)
            if status == "blocked":
                raise RuntimeError(f"paper-fetch is blocked and needs Pablo: {reason}")
            print(json.dumps({"key": key, "status": "quota", "reason": reason}), flush=True)
            continue
        record["reason"] = reason
        if status == "ok" and file:
            if stage_paper(inspection, paper, attempt, file, reason):
                if attached := existing_attachment(inspection, paper):
                    record.update(status="deferred", reason=f"Already attached during acquisition: {attached}")
                else:
                    record.update(status="staged", operation_id="")
            else:
                record.update(status="deferred", outcome="metadata", identity=identity(paper),
                              reason="A verified PDF was fetched, but its language could not be "
                                     "determined; set the entry's langid")
        elif status in {"unavailable", "mismatch", "no-downloads"}:
            record.update(status="deferred", outcome="unavailable",
                          retry_after=time.time() + retry_days["unavailable"] * DAY)
        elif status == "needs-person":
            record.update(status="deferred", outcome="needs-person",
                          retry_after=time.time() + retry_days["needs-person"] * DAY)
        elif status in {"transient", "needs-browser"}:
            record.update(status="deferred", outcome="transient")
        else:
            record.update(status="error", reason=f"paper-fetch reported {status}: {reason}"[:2000])
            failures += 1
        save_record(args, state, key, record)
        print(json.dumps({"key": key, "kind": "paper", "status": record["status"],
                          "outcome": record.get("outcome", ""), "reason": record["reason"]}),
              flush=True)
        if failures >= 3:
            print("Paper phase stopped after three tool failures", file=sys.stderr)
            break
    return 1 if failures else 0


def annas_search(book, attempt):
    """Save Anna's Archive search page for BOOK in paper-fetch's own browser.

    The worker's sandbox cannot launch a browser, so the driver runs this step
    and names the page and its exact query in the worker's input. A browser
    that cannot run raises, which fails the batch. A CAPTCHA or a slow site is
    this book's limitation and is passed on as such.
    """
    isbn = re.sub(r"[^0-9Xx]", "", plain(book.get("isbn")).split(",")[0].split(" ")[0])
    query = isbn or " ".join(filter(None, (plain(book.get("title")), first_surname(book.get("author")))))
    _, report = paper_fetch(["browse", "--annas-search", query, "--out", attempt / "annas-search",
                             "--lock-wait", 600, "--json"], 900)
    searches = report.get("searches") or []
    entry = searches[0] if searches else {"status": report.get("status") or "transient"}
    if searches and entry.get("status") not in {"ok", "needs-person", "transient", "quota"}:
        raise RuntimeError(f"Anna's Archive search failed in the browser: {json.dumps(entry)[:1000]}")
    return {"query": query, "status": entry.get("status") if searches else "transient",
            "html": entry.get("file") or "", "results": entry.get("results"),
            "incomplete": entry.get("incomplete")}


def keep_member_key_cached(seconds):
    """Let a sandboxed worker read the Anna's Archive key for SECONDS.

    paper-fetch reads that key through the credential cache. A read of an
    expired entry writes the cache, which the worker's sandbox forbids, so the
    worker's download fails and the run with it (1 Dec 2026). The driver, which
    is not sandboxed, has paper-fetch refresh an entry that would expire while
    the worker runs. A failure here is only reported: a book that needs no
    member download is unaffected, and one that does still fails visibly.
    """
    try:
        code, report = paper_fetch(["annas-key", "--cached-for", int(seconds)], 60)
        problem = report.get("reason") or f"exit {code}" if code else ""
    except Exception as exc:
        problem = str(exc)
    if problem:
        print(f"Anna's Archive key may be unreadable in the worker: {problem[:500]}", file=sys.stderr)


def review_books(args, inspection, state, books, deadline):
    """Run one worker per book; stop at the first error."""
    env = agent_environment(args.config["codex_account"])
    permission_flags = worker_permission_flags()
    template = (SCRIPT_DIR / "download-missing-pdfs-task.md").read_text()
    for book in books:
        if time.time() >= deadline:
            print("Book phase stopped at the run's time limit", file=sys.stderr)
            break
        attempt = Path(tempfile.mkdtemp(prefix="attempt-", dir=args.state_dir))
        record = {"last_attempt": time.time(), "status": "running", "attempt": str(attempt),
                  "kind": "book"}
        save_record(args, state, book["key"], record)
        prompt = template + "\n\nRead the exact job input at: " + str(attempt / "input.json") + "\n"
        # The worker writes only its attempt directory and paper-fetch's quota
        # ledger: attachment, and with it every bibliography and library
        # write, belongs to the Emacs drain.
        command = [CODEX, "exec", *permission_flags, "-c", 'approval_policy="never"',
                   "--skip-git-repo-check",
                   "--cd", str(attempt), "--add-dir", str(args.state_dir),
                   "--add-dir", str(PAPER_FETCH_STATE),
                   "--json", "--output-schema", str(SCRIPT_DIR / "download-missing-pdfs-result.schema.json"),
                   "--output-last-message", str(attempt / "result.json"), "-"]
        result = None
        try:
            write_json(attempt / "input.json", {
                "book": book, "identity": identity(book),
                "bibliography": book.get("bibliography") or str(args.bibs[0]),
                "attempt": str(attempt), "budget_group": args.config["budget_group"],
                "annas_search": annas_search(book, attempt)})
            (attempt / "prompt.md").write_text(prompt)
            keep_member_key_cached(args.timeout + 600)
            run_agent(command, prompt, attempt, args.timeout, env)
            result = json.loads((attempt / "result.json").read_text())
            validate_result(result, book, attempt, inspection)
        except Exception as exc:
            # The worker failed or its output is unusable: a per-book error
            # that must not block later batches, while this run still fails
            # visibly. A result that claims an operation keeps blocking.
            operation = result.get("operation_id") if isinstance(result, dict) else None
            if operation:
                record.update(operation_id=str(operation), reason=f"Invalid result: {exc}"[:2000])
            else:
                record.update(status="error", reason=f"Worker failed: {exc}"[:2000])
            save_record(args, state, book["key"], record)
            raise
        if result["operation_id"]:
            record.update(operation_id=result["operation_id"], reason=result["reason"])
            save_record(args, state, book["key"], record)
            raise RuntimeError(f"Unexpected Ebib operation for {book['key']}; reconcile {attempt}")
        status = outcome_status(result)
        if status == "staged" and (attached := existing_attachment(inspection, book)):
            status = "deferred"
            result = {**result, "reason": f"Already attached during acquisition: {attached}"}
        if status != result["status"]:
            record["worker_status"] = result["status"]
            result = {**result, "status": status, "worker_status": record["worker_status"]}
        record.update(status=status, reason=result["reason"], operation_id=result["operation_id"])
        if status == "deferred" and result["category"] == "metadata":
            record.update(outcome="metadata", identity=identity(book))
        save_record(args, state, book["key"], record)
        print(json.dumps(result), flush=True)
        if result["status"] == "error":
            return 1
    return 0


def fix_list(state, works):
    """The entries whose metadata must be corrected, as Org text.

    Only records whose entry is still unchanged and still lacks its PDF.
    """
    by_file = collections.defaultdict(list)
    for work in works:
        record = state["books"].get(work["key"], {})
        if work.get("library_pdf"):
            by_file[work.get("bibliography", "")].append((work, {
                "reason": f"The entry links no existing PDF, but the library already holds "
                          f"{work['library_pdf']}: link it or remove it"}))
        elif record.get("outcome") == "metadata" and record.get("identity") == identity(work):
            by_file[work.get("bibliography", "")].append((work, record))
    lines = ["#+title: Bibliography entries to correct before a PDF can be attached", "",
             "The nightly PDF job skips each entry below until the entry changes.", ""]
    for bib in sorted(by_file):
        lines.append(f"* {Path(bib).name} ({len(by_file[bib])})")
        for work, record in sorted(by_file[bib], key=lambda pair: pair[0]["key"]):
            lines.append(f"- {work['key']} ({work.get('type') or 'book'}) :: {plain(record.get('reason'))}")
        lines.append("")
    return "\n".join(lines), sum(map(len, by_file.values()))


# Small text files are the retained evidence of a closed attempt.
EVIDENCE_SUFFIXES = {".json", ".jsonl", ".md", ".log", ".txt"}


def prune(args, state):
    """Free the space of attempts that no longer need their files.

    An attempt no record names was superseded by a later one and goes whole.
    An attached, deferred or failed attempt keeps its evidence text and loses
    its PDFs and rendered pages. Attempts the drain owns are left alone.
    Return (attempts touched, bytes freed); with --dry-run nothing is removed.
    """
    statuses = {Path(record["attempt"]).name: record.get("status")
                for record in state["books"].values() if isinstance(record.get("attempt"), str)}
    touched = freed = 0
    for attempt in sorted(args.state_dir.glob("attempt-*")):
        if not attempt.is_dir() or attempt.is_symlink():
            continue
        status = statuses.get(attempt.name)
        if status is None:
            doomed = [attempt]
        elif status in {"attached", "deferred", "error"}:
            doomed = [path for path in attempt.rglob("*")
                      if path.is_file() and not path.is_symlink()
                      and path.suffix.lower() not in EVIDENCE_SUFFIXES]
        else:
            continue
        size = sum(path.stat().st_size for item in doomed
                   for path in ([item] if item.is_file() else item.rglob("*"))
                   if path.is_file() and not path.is_symlink())
        if not doomed:
            continue
        touched, freed = touched + 1, freed + size
        if args.dry_run:
            continue
        for item in doomed:
            shutil.rmtree(item) if item.is_dir() else item.unlink()
    return touched, freed


def execute(args, inspection, state):
    recover(args, state)
    papers, books = inventory(args, inspection)
    paper_queue = [] if args.kind == "book" else select_works(
        papers, state, args.paper_limit, args.only)
    book_queue = [] if args.kind == "paper" else select_works(books, state, args.limit, args.only)
    if args.dry_run:
        touched, freed = prune(args, state)
        print(json.dumps({"papers": paper_queue, "books": book_queue,
                          "fix_list": fix_list(state, papers + books)[1],
                          "prune": {"attempts": touched, "megabytes": round(freed / 1e6)}}, indent=2))
        return 0
    start = time.time()
    code = 0
    try:
        code = fetch_papers(args, inspection, state, paper_queue,
                            start + args.config["paper_seconds"])
        code = max(code, review_books(args, inspection, state, book_queue,
                                      start + args.config["run_seconds"]))
    finally:
        # The report and the cleanup describe the ledger as the run left it,
        # including a run that failed.
        text, count = fix_list(state, papers + books)
        (args.state_dir / FIX_LIST).write_text(text)
        print(f"Entries to correct: {count} ({args.state_dir / FIX_LIST})", file=sys.stderr)
        if args.config["prune"]:
            touched, freed = prune(args, state)
            print(f"Pruned {touched} attempts, {round(freed / 1e6)} MB", file=sys.stderr)
    return code


def new_entry_queue(path, works):
    """Remember every eligible key, including entries that already have a PDF.

    Store additions before acquisition. A pending key carries the time of the
    preceding scan, so a nightly attempt since then also satisfies the request.
    """
    if path.exists():
        queue = json.loads(path.read_text())
        known = set(queue["known"])
        if known == works.keys():
            return queue
        queue["pending"] = {key: since for key, since in queue["pending"].items() if key in works}
        for key in works:
            if key not in known:
                queue["pending"][key] = queue["observed_at"]
    else:
        queue = {"pending": {}}
    queue.update(known=sorted(works), observed_at=time.time())
    write_json(path, queue)
    return queue


def acquire_new_entries(args, inspection):
    """Run the existing acquisition path for keys added since the last save.

    Recheck the files between downloads, including edits made while a fetch
    was running. Release the shared acquisition lock after each entry so the
    nightly batch can start during an import.
    """
    path = args.state_dir / "new-entries.json"
    kinds = configured_kinds(args.config)
    last_versions = None
    works = {}
    code = 0

    def versions():
        return [(st.st_ino, st.st_mtime_ns, st.st_size)
                for st in (bib.stat() for bib in args.bibs)]

    while True:
        with (args.state_dir / "lock").open("a") as lock:
            fcntl.flock(lock, fcntl.LOCK_EX)
            current = versions()
            if current != last_versions:
                works = {}
                for bib in args.bibs:
                    for work in inspection.parse_bib_works(bib, set(kinds)):
                        works.setdefault(work["key"], work)
                if versions() != current:
                    continue
                last_versions = current
            queue = new_entry_queue(path, works)
            # An editor may save the key before filling in its metadata. Keep
            # it pending until a later save supplies something to search for.
            for key, since in queue["pending"].items():
                work = works[key]
                identifier = "doi" if kinds[work["type"]] == "paper" else "isbn"
                if plain(work.get("title")) or plain(work.get(identifier)):
                    break
            else:
                return code
            state = read_state(args.state_dir / "state.json")
            recover(args, state)
            record = state["books"].get(key, {})
            if (record.get("last_attempt", 0) < since
                    and inspection.books_missing_pdf([work], include_broken=True)):
                work["library_pdf"] = library_pdf(work, inspection, args.config["library"])
                if select_works([work], state, 1):
                    if kinds[work["type"]] == "paper":
                        result = fetch_papers(args, inspection, state, [work],
                                              time.time() + args.config["paper_seconds"])
                    else:
                        result = review_books(args, inspection, state, [work],
                                              time.time() + args.config["run_seconds"])
                    code = max(code, result)
            del queue["pending"][key]
            write_json(path, queue)


def preflight(args):
    """Resolve everything a run needs without starting a worker or writing.

    Imports the inventory and paper-fetch modules, reads the bibliographies
    and ledger, resolves the pinned Codex account and runtime, composes the
    worker's sandbox policy and asks paper-fetch whether its own browser is
    installed and its credential broker can run. Exit 0 when ready.
    """
    inspection = adapter()
    papers, books = inventory(args, inspection)
    state = read_state(args.state_dir / "state.json")
    env = agent_environment(args.config["codex_account"])
    for program in (CODEX, PAPER_FETCH):
        if not os.access(program, os.X_OK):
            raise ValueError(f"Not executable: {program}")
    code, browser = paper_fetch(["browse", "--preflight"], 30)
    if code:
        raise ValueError(f"paper-fetch's browser is not ready: {browser.get('problems')}")
    code, key = paper_fetch(["annas-key", "--preflight"], 30)
    if code:
        raise ValueError(f"paper-fetch cannot read the Anna's Archive key: {key.get('problems')}")
    worker_permission_flags()
    for name in ("download-missing-pdfs-task.md", "download-missing-pdfs-result.schema.json"):
        if not (SCRIPT_DIR / name).is_file():
            raise ValueError(f"Missing worker input: {SCRIPT_DIR / name}")
    print(json.dumps({"ready": True, "bibliographies": [str(bib) for bib in args.bibs],
                      "missing_papers": len(papers), "missing_books": len(books),
                      "eligible_papers": len(select_works(papers, state, len(papers) or 1)),
                      "eligible_books": len(select_works(books, state, len(books) or 1)),
                      "codex_home": env.get("CODEX_HOME", ""),
                      "python": sys.executable}))
    return 0


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--config", type=Path, default=CONFIG_FILE)
    parser.add_argument("--bib", type=Path, action="append",
                        help="read this bibliography file, not the configured ones (repeatable)")
    parser.add_argument("--state-dir", type=Path, default=DEFAULT_STATE)
    parser.add_argument("--limit", type=int, help="books per run (default: the config's book_limit)")
    parser.add_argument("--paper-limit", type=int,
                        help="papers per run (default: the config's paper_limit)")
    parser.add_argument("--kind", choices=("all", "paper", "book"), default="all")
    parser.add_argument("--only", default="")
    parser.add_argument("--new-entries", action="store_true",
                        help="remember eligible keys and acquire newly saved entries only")
    parser.add_argument("--timeout", type=float, default=1200)
    parser.add_argument("--dry-run", action="store_true")
    parser.add_argument("--preflight", action="store_true",
                        help="check the runtime without starting a worker or writing state")
    args = parser.parse_args(argv)
    if args.new_entries and (args.kind != "all" or args.only or args.dry_run
                             or args.limit is not None or args.paper_limit is not None):
        parser.error("--new-entries processes all new eligible keys and cannot filter or dry-run")
    try:
        args.config = load_config(args.config)
    except (OSError, ValueError) as exc:
        print(f"PDF batch failed: {exc}", file=sys.stderr)
        return 1
    args.limit = args.config["book_limit"] if args.limit is None else args.limit
    args.paper_limit = args.config["paper_limit"] if args.paper_limit is None else args.paper_limit
    if args.limit < 1 or args.paper_limit < 1 or args.timeout <= 0:
        parser.error("--limit, --paper-limit and --timeout must be positive")
    args.bibs = [Path(bib).expanduser().resolve()
                 for bib in (args.bib or args.config["bibliographies"])]
    args.state_dir = args.state_dir.expanduser().resolve()
    if args.state_dir.is_relative_to((Path.home() / "My Drive").resolve()):
        parser.error("--state-dir must be outside Google Drive")
    try:
        if args.preflight:
            return preflight(args)
        inspection = adapter()
        if args.dry_run:
            return execute(args, inspection, read_state(args.state_dir / "state.json"))
        os.umask(0o077)
        args.state_dir.mkdir(parents=True, exist_ok=True, mode=0o700)
        if args.new_entries:
            return acquire_new_entries(args, inspection)
        with (args.state_dir / "batch.lock").open("a") as lock:
            try:
                fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
            except BlockingIOError:
                print("Another PDF acquisition batch is already running")
                return 0
            with (args.state_dir / "lock").open("a") as acquisition:
                fcntl.flock(acquisition, fcntl.LOCK_EX)
                return execute(args, inspection, read_state(args.state_dir / "state.json"))
    except (OSError, ValueError, RuntimeError, subprocess.SubprocessError) as exc:
        print(f"PDF batch failed: {exc}", file=sys.stderr)
        return 1


if __name__ == "__main__":
    raise SystemExit(main())
