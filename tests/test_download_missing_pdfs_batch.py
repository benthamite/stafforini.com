"""Scheduler safety contracts; worker doubles do not verify acquisition or Ebib."""

import fcntl
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import time
import tomllib
from types import SimpleNamespace

import pytest


SCRIPT = Path(__file__).resolve().parents[1] / "scripts" / "download-missing-pdfs-batch.py"
_spec = importlib.util.spec_from_file_location("download_missing_pdfs_batch", SCRIPT)
batch = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(batch)
_real_adapter = batch.adapter


def resolver_reply(returncode=0, stdout="", stderr=""):
    return lambda command, **kwargs: SimpleNamespace(returncode=returncode, stdout=stdout, stderr=stderr)


def test_pinned_account_resolves_through_shared_account_file_not_emacs(tmp_path, monkeypatch):
    # Neither the session's current account nor an inherited home is consulted.
    (tmp_path / ".codex-current-account").write_text("forethought\n")
    selected = tmp_path / "configured-account"
    selected.mkdir()
    calls = []

    def resolver(command, **kwargs):
        calls.append((command, kwargs))
        return SimpleNamespace(returncode=0, stdout=f"{selected}\n", stderr="")

    monkeypatch.setattr(batch.subprocess, "run", resolver)
    env = batch.agent_environment("personal", {"HOME": str(tmp_path), "CODEX_BUFFER_NAME": "parent",
                                               "CODEX_HOME": str(tmp_path / "inherited")})
    assert env["CODEX_HOME"] == str(selected)
    assert "CODEX_BUFFER_NAME" not in env
    command = calls[0][0]
    assert command[1:] == [str(batch.ACCOUNT_HOME), "codex", "personal"]
    assert not any("emacs" in part.lower() for part in command)
    assert "CODEX_BUFFER_NAME" not in calls[0][1]["env"]


def test_job_config_pins_the_personal_account_and_budget_group():
    config = batch.load_config()
    assert config["codex_account"] == "personal"
    assert config["budget_group"] == "personal"
    assert len(config["bibliographies"]) > 1


@pytest.mark.parametrize("stdout,stderr,expected", [
    ("", "agent-account-home: Unknown codex account: x", "Unknown codex account"),
    ("", "", "no diagnostic output"),
])
def test_account_resolution_retains_failure_cause(tmp_path, monkeypatch, stdout, stderr, expected):
    monkeypatch.setattr(batch.subprocess, "run", resolver_reply(1, stdout, stderr))
    with pytest.raises(ValueError, match="exit 1") as failure:
        batch.agent_environment("x", {"HOME": str(tmp_path)})
    assert expected in str(failure.value)


@pytest.mark.parametrize("stdout", ["", "relative\n", "/nonexistent-account-home\n", "/tmp\n/tmp\n"])
def test_account_resolution_fails_closed(tmp_path, monkeypatch, stdout):
    monkeypatch.setattr(batch.subprocess, "run", resolver_reply(0, stdout))
    with pytest.raises(ValueError):
        batch.agent_environment("personal", {"HOME": str(tmp_path)})


@pytest.fixture
def job(tmp_path, monkeypatch):
    """Isolate account selection, bibliography and worker effects from real data."""
    bib = tmp_path / "fixture.bib"
    bib.write_text("Synthetic bibliography, never passed to a live worker.\n")
    state_dir = tmp_path / "state"
    state_dir.mkdir()
    books = [{"key": key, "type": "book", "file": "", "bibliography": str(bib)}
             for key in ("Alpha", "Beta", "Gamma")]
    papers = [{"key": key, "type": "article", "file": "", "title": f"On {key}", "doi": "",
               "author": "Doe, Jane", "language": "english", "bibliography": str(bib)}
              for key in ("Paper1", "Paper2")]
    inspection = SimpleNamespace(
        paper_fetch=_real_adapter().paper_fetch,
        papers=papers,
        parse_bib_works=lambda path, types: [
            work for work in books + papers if work["type"] in types],
        books_missing_pdf=lambda entries, *, include_broken: [
            entry for entry in entries
            if not entry["file"] or not Path(entry["file"]).is_file()
        ],
        extract_pdf_path=lambda value: Path(value) if value else None,
    )
    monkeypatch.setattr(batch, "adapter", lambda: inspection)
    monkeypatch.setattr(batch, "agent_environment", lambda account: {})
    monkeypatch.setattr(batch, "annas_search", lambda book, attempt: {
        "query": book["key"], "status": "ok", "html": str(attempt / "search.html")})
    monkeypatch.setattr(batch, "keep_member_key_cached", lambda seconds: None)
    # No test reaches the real downloader or its browser.
    monkeypatch.setattr(batch, "paper_fetch", lambda *a, **kw: pytest.fail("paper-fetch called"))
    config = {**batch.load_config(), "prune": False}
    args = SimpleNamespace(bibs=[bib], state_dir=state_dir, limit=1, paper_limit=5, only="",
                           kind="book", timeout=1, dry_run=False, config=config)
    return args, inspection, {"version": 1, "books": {}}


def result_for(attempt, key="Alpha", status="deferred"):
    evidence = attempt / "review.md"
    evidence.write_text("Fixture evidence: no acceptable candidate found.\n")
    return {"status": status, "key": key, "reason": "No acceptable candidate", "category": "",
            "file": "", "sha256": "", "operation_id": "", "evidence": str(evidence)}


def cli_args(args):
    return ["--bib", str(args.bibs[0]), "--state-dir", str(args.state_dir), "--kind", "book",
            "--limit", str(args.limit)]


def test_repeated_batches_rotate_past_deferred_books(job, monkeypatch):
    args, inspection, state = job
    visited = []

    def worker(command, prompt, attempt, timeout, env):
        key = json.loads((attempt / "input.json").read_text())["book"]["key"]
        visited.append(key)
        batch.write_json(attempt / "result.json", result_for(attempt, key))

    monkeypatch.setattr(batch, "run_agent", worker)
    for _ in range(4):
        assert batch.execute(args, inspection, state) == 0
        state = batch.read_state(args.state_dir / "state.json")
    assert visited == ["Alpha", "Beta", "Gamma", "Alpha"]


def test_attached_history_does_not_hide_missing_disk_pdf(job, monkeypatch):
    args, inspection, state = job
    args.dry_run = True
    args.only = "Alpha"
    book = inspection.parse_bib_works(args.bibs[0], {"book"})[0]
    book["file"] = str(args.state_dir / "missing.pdf")
    state["books"]["Alpha"] = {"last_attempt": 1, "status": "attached"}
    selected = []
    real_select = batch.select_works

    def select(books, state, limit, only=""):
        selected.extend(real_select(books, state, limit, only))
        return selected

    monkeypatch.setattr(batch, "select_works", select)
    assert batch.execute(args, inspection, state) == 0
    assert [entry["key"] for entry in selected] == ["Alpha"]
    assert not (args.state_dir / "state.json").exists()


@pytest.mark.parametrize("payload", ["not JSON", "null", "42", "[]", "{}", '{"status":"attached"}'])
def test_incomplete_worker_output_stops_and_records_a_book_error(job, monkeypatch, payload):
    args, inspection, state = job
    args.limit = 3
    visited = []

    def worker(command, prompt, attempt, timeout, env):
        visited.append(attempt)
        (attempt / "result.json").write_text(payload)

    monkeypatch.setattr(batch, "run_agent", worker)
    assert batch.main(cli_args(args)) == 1
    assert len(visited) == 1
    saved = batch.read_state(args.state_dir / "state.json")
    assert saved["books"]["Alpha"]["status"] == "error"
    assert Path(saved["books"]["Alpha"]["attempt"]) == visited[0]
    assert (visited[0] / "result.json").read_text() == payload
    assert (visited[0] / "input.json").exists()
    assert (visited[0] / "prompt.md").exists()
    # Workers cannot start Ebib operations, so the failed book does not block
    # the next batch, which starts with the books not yet attempted.
    monkeypatch.setattr(batch, "run_agent", lambda command, prompt, attempt, timeout, env:
                        batch.write_json(attempt / "result.json", result_for(
                            attempt, json.loads((attempt / "input.json").read_text())["book"]["key"])))
    args.limit = 1
    assert batch.main(cli_args(args)) == 0
    assert batch.read_state(args.state_dir / "state.json")["books"]["Beta"]["status"] == "deferred"


IDLE_FAILURE = [
    {"type": "thread.started", "thread_id": "fixture"},
    {"type": "turn.started"},
    {"type": "error", "message": "Reconnecting... 5/5 (workspace routing discovery failed)"},
    {"type": "item.completed", "item": {"id": "item_0", "type": "error", "message": "Falling back"}},
    {"type": "turn.failed", "error": {"message": "workspace routing discovery failed"}},
]


def stranded_attempt(args, events, text=None):
    attempt = args.state_dir / "attempt-stranded"
    attempt.mkdir()
    lines = "".join(json.dumps(event) + "\n" for event in events)
    (attempt / "events.jsonl").write_text(lines if text is None else text)
    record = {"last_attempt": 1, "status": "running", "attempt": str(attempt)}
    batch.write_json(args.state_dir / "state.json", {"version": 1, "books": {"Alpha": record}})
    return attempt


def test_turn_that_failed_before_acting_does_not_block_the_next_batch(job, monkeypatch):
    args, inspection, state = job
    stranded_attempt(args, IDLE_FAILURE)
    visited = []

    def worker(command, prompt, attempt, timeout, env):
        key = json.loads((attempt / "input.json").read_text())["book"]["key"]
        visited.append(key)
        batch.write_json(attempt / "result.json", result_for(attempt, key))

    monkeypatch.setattr(batch, "run_agent", worker)
    assert batch.main(cli_args(args)) == 0
    assert visited == ["Alpha"]
    saved = batch.read_state(args.state_dir / "state.json")
    assert saved["books"]["Alpha"]["status"] == "deferred"


def test_dry_run_reports_a_released_attempt_without_writing_state(job, capsys):
    args, inspection, state = job
    stranded_attempt(args, IDLE_FAILURE)
    before = (args.state_dir / "state.json").read_text()
    assert batch.main([*cli_args(args), "--dry-run"]) == 0
    assert '"Alpha"' in capsys.readouterr().out
    assert (args.state_dir / "state.json").read_text() == before


@pytest.mark.parametrize("events,text", [
    ([], None),
    (IDLE_FAILURE[:3], None),
    ([*IDLE_FAILURE[:2], {"type": "item.started", "item": {"type": "command_execution"}},
      IDLE_FAILURE[-1]], None),
    ([*IDLE_FAILURE[:2], {"type": "item.completed", "item": {"type": "agent_message"}},
      IDLE_FAILURE[-1]], None),
    ([*IDLE_FAILURE[:2], {"type": "turn.completed"}, IDLE_FAILURE[-1]], None),
    ([], json.dumps(IDLE_FAILURE[-1]) + "\n{truncated"),
    ([], "[]\n" + json.dumps(IDLE_FAILURE[-1]) + "\n"),
])
def test_interrupted_attempt_that_may_have_acted_becomes_a_book_error(job, monkeypatch, events, text):
    args, inspection, state = job
    stranded_attempt(args, events, text)
    visited = []

    def worker(command, prompt, attempt, timeout, env):
        key = json.loads((attempt / "input.json").read_text())["book"]["key"]
        visited.append(key)
        batch.write_json(attempt / "result.json", result_for(attempt, key))

    monkeypatch.setattr(batch, "run_agent", worker)
    assert batch.main(cli_args(args)) == 0
    saved = batch.read_state(args.state_dir / "state.json")["books"]
    assert saved["Alpha"]["status"] == "error"
    assert saved["Alpha"]["last_attempt"] == 1
    assert visited == ["Beta"]


def test_dry_run_reports_an_interrupted_attempt_without_writing_state(job, capsys):
    args, inspection, state = job
    stranded_attempt(args, [IDLE_FAILURE[0], {"type": "item.started", "item": {"type": "command_execution"}}])
    before = (args.state_dir / "state.json").read_text()
    assert batch.main([*cli_args(args), "--dry-run"]) == 0
    assert "Recorded interrupted attempts as errors: Alpha" in capsys.readouterr().err
    assert (args.state_dir / "state.json").read_text() == before


def test_running_record_with_an_operation_still_blocks_retry(job, monkeypatch):
    args, inspection, state = job
    stranded_attempt(args, IDLE_FAILURE)
    saved = json.loads((args.state_dir / "state.json").read_text())
    saved["books"]["Alpha"]["operation_id"] = "bib-operation-1"
    batch.write_json(args.state_dir / "state.json", saved)
    monkeypatch.setattr(batch, "run_agent", lambda *a, **kw: pytest.fail("worker started"))
    assert batch.main(cli_args(args)) == 1
    assert batch.read_state(args.state_dir / "state.json")["books"]["Alpha"]["status"] == "running"


@pytest.mark.parametrize("change", ["result", "missing-events", "no-attempt"])
def test_idle_failure_with_other_signs_of_work_is_not_released_as_unattempted(job, monkeypatch, change):
    args, inspection, state = job
    attempt = stranded_attempt(args, IDLE_FAILURE)
    saved = json.loads((args.state_dir / "state.json").read_text())
    if change == "result":
        (attempt / "result.json").write_text("{}")
    elif change == "missing-events":
        (attempt / "events.jsonl").unlink()
    else:
        del saved["books"]["Alpha"]["attempt"]
    batch.write_json(args.state_dir / "state.json", saved)
    args.dry_run = True
    assert batch.execute(args, inspection, batch.read_state(args.state_dir / "state.json")) == 0
    assert batch.read_state(args.state_dir / "state.json")["books"]["Alpha"]["status"] == "running"
    args.dry_run = False
    monkeypatch.setattr(batch, "run_agent", lambda command, prompt, attempt, timeout, env:
                        batch.write_json(attempt / "result.json", result_for(
                            attempt, json.loads((attempt / "input.json").read_text())["book"]["key"])))
    assert batch.main(cli_args(args)) == 0
    saved = batch.read_state(args.state_dir / "state.json")["books"]
    assert saved["Alpha"]["status"] == "error"
    assert saved["Beta"]["status"] == "deferred"


@pytest.mark.parametrize("failure", ["nonzero", "timeout"])
def test_real_child_failure_stops_queue_and_retains_evidence(job, monkeypatch, failure):
    args, inspection, state = job
    args.limit = 3
    real_run = batch.run_agent
    attempts = []

    def worker(command, prompt, attempt, timeout, env):
        attempts.append(attempt)
        source = "import sys; print('diagnostic', file=sys.stderr, flush=True); "
        source += "raise SystemExit(7)" if failure == "nonzero" else "import time; time.sleep(30)"
        return real_run([sys.executable, "-c", source], prompt, attempt, 0.25, {})

    monkeypatch.setattr(batch, "run_agent", worker)
    assert batch.main(cli_args(args)) == 1
    assert len(attempts) == 1
    record = batch.read_state(args.state_dir / "state.json")["books"]["Alpha"]
    assert record["status"] == "error"
    assert record["reason"].startswith("Worker failed: Agent ")
    assert Path(record["attempt"]) == attempts[0]
    assert "diagnostic" in (attempts[0] / "stderr.log").read_text()
    assert (attempts[0] / "events.jsonl").exists()


def test_overlapping_invocation_cannot_start_worker(job, monkeypatch, capsys):
    args, inspection, state = job
    monkeypatch.setattr(batch, "run_agent", lambda *args: pytest.fail("Overlapping worker started"))
    with (args.state_dir / "batch.lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        assert batch.main(cli_args(args)) == 0
    assert "already running" in capsys.readouterr().out
    assert not (args.state_dir / "state.json").exists()


def test_worker_error_stops_later_books(job, monkeypatch):
    args, inspection, state = job
    args.limit = 3
    visited = []

    def worker(command, prompt, attempt, timeout, env):
        visited.append(attempt)
        batch.write_json(attempt / "result.json", result_for(attempt, status="error"))

    monkeypatch.setattr(batch, "run_agent", worker)
    assert batch.execute(args, inspection, state) == 1
    assert len(visited) == 1
    assert batch.read_state(args.state_dir / "state.json")["books"]["Alpha"]["status"] == "error"


def test_pending_operation_on_deferred_result_blocks_retry(job, monkeypatch):
    args, inspection, state = job
    visited = []

    def worker(command, prompt, attempt, timeout, env):
        visited.append(attempt)
        result = result_for(attempt)
        result["operation_id"] = "pending-fixture-operation"
        batch.write_json(attempt / "result.json", result)

    monkeypatch.setattr(batch, "run_agent", worker)
    assert batch.main(cli_args(args)) == 1
    assert batch.main(cli_args(args)) == 1
    assert len(visited) == 1
    record = batch.read_state(args.state_dir / "state.json")["books"]["Alpha"]
    assert record["status"] == "running"
    assert record["operation_id"] == "pending-fixture-operation"


def test_timeout_kills_term_ignoring_descendant_after_group_leader_exits(tmp_path):
    """A real child must not continue a delayed write after timeout releases lock."""
    ready = tmp_path / "descendant.pid"
    marker = tmp_path / "late-write"
    source = (
        "import os, signal, time\n"
        "from pathlib import Path\n"
        "if os.fork() == 0:\n"
        "    signal.signal(signal.SIGTERM, signal.SIG_IGN)\n"
        f"    Path({str(ready)!r}).write_text(str(os.getpid()))\n"
        "    time.sleep(0.8)\n"
        f"    Path({str(marker)!r}).write_text('descendant survived timeout')\n"
        "    os._exit(0)\n"
        "time.sleep(30)\n"
    )
    try:
        with pytest.raises(RuntimeError, match="timed out"):
            batch.run_agent([sys.executable, "-c", source], "", tmp_path, 0.3, {})
        assert ready.exists(), "Child never reached the TERM-ignoring state"
        # This bounded delay tests the actual delayed write, not async readiness.
        time.sleep(0.9)
        assert not marker.exists()
    finally:
        if ready.exists():
            try:
                os.kill(int(ready.read_text()), signal.SIGKILL)
            except ProcessLookupError:
                pass


def test_worker_policy_composes_every_broker_container_deny(tmp_path, monkeypatch):
    helper = tmp_path / "broker_policy.py"
    paths = [str(tmp_path / name) for name in ("one", "two", "three")]
    helper.write_text(f"def container_paths(home):\n    return {paths!r}\n")
    monkeypatch.setattr(batch, "OP_SANDBOX_HELPER", helper)
    flags = batch.worker_permission_flags()
    assert flags[::2] == ["-c"] * 3
    config = tomllib.loads("\n".join(flags[1::2]))
    assert config["default_permissions"] == "pdf_acquisition"
    policy = config["permissions"]["pdf_acquisition"]
    assert policy["network"]["enabled"] is True
    assert policy["filesystem"] == {
        ":root": "read", ":workspace_roots": "write",
        ":tmpdir": "write", ":slash_tmp": "write",
        **{path: "deny" for path in paths},
    }


def test_missing_broker_policy_stops_before_worker_or_ledger(job, monkeypatch):
    args, inspection, state = job
    monkeypatch.setattr(batch, "OP_SANDBOX_HELPER", args.state_dir / "missing.py")
    monkeypatch.setattr(batch, "run_agent", lambda *a: pytest.fail("Worker launched"))
    assert batch.main(cli_args(args)) == 1
    assert not (args.state_dir / "state.json").exists()


def test_worker_uses_runtime_and_named_policy_without_legacy_override(job, monkeypatch):
    args, inspection, state = job
    commands = []
    def worker(command, prompt, attempt, timeout, env):
        commands.append(command)
        batch.write_json(attempt / "result.json", result_for(attempt))
    monkeypatch.setattr(batch, "run_agent", worker)
    assert batch.execute(args, inspection, state) == 0
    command = commands[0]
    assert command[0] == str(Path.home() / "repos/dotfiles/bin/codex-runtime")
    assert 'default_permissions="pdf_acquisition"' in command
    assert "--sandbox" not in command
    assert not any("sandbox_workspace_write" in part for part in command)
    assert 'approval_policy="never"' in command
    # Only the queue directory is writable: no bibliography or library writes.
    # (The second directory holds paper-fetch's quota ledger.)
    assert [command[i + 1] for i, part in enumerate(command) if part == "--add-dir"] == [
        str(args.state_dir), str(batch.PAPER_FETCH_STATE)]


REFUSED_ROUTE_REASONS = [
    "Browser security policy rejected Anna's Archive access. Other searched sources yielded no eligible PDF.",
    "Anna's Archive returned HTTP 403 (DDoS-Guard browser challenge).",
]
# A missing browser is a broken tool, not a refused route: the driver runs the
# browser step, so a worker error that names only the browser fails the run.
MISSING_BROWSER_REASONS = [
    "Required Playwright browser tools are missing, blocking Anna's Archive search. Availability remains unresolved.",
    "paper-fetch book-candidates returned needs-browser; no other source had a PDF.",
    "Chrome browser tools are unavailable, so Anna's Archive search could not run.",
]
SYSTEMIC_REASONS = [
    *MISSING_BROWSER_REASONS,
    "Reconciled: the agent-guard locale bug denied every worker tool call, so nothing ran.",
    "Anna's Archive access was denied and the CLI staging lacked its secret key.",
    "Emacs was unavailable, so the browser route could not be recorded.",
    "paper-fetch: dedicated runtime missing; Anna's search needs-browser.",
    "No acceptable candidate",
]


def run_one(job, monkeypatch, status, reason, limit=3):
    args, inspection, state = job
    args.limit = limit
    visited = []

    def worker(command, prompt, attempt, timeout, env):
        key = json.loads((attempt / "input.json").read_text())["book"]["key"]
        visited.append(key)
        result = result_for(attempt, key, status)
        result["reason"] = reason
        batch.write_json(attempt / "result.json", result)

    monkeypatch.setattr(batch, "run_agent", worker)
    code = batch.execute(args, inspection, state)
    return code, visited, batch.read_state(args.state_dir / "state.json")


@pytest.mark.parametrize("reason", REFUSED_ROUTE_REASONS)
def test_refused_route_reported_as_error_is_a_deferral_that_does_not_stop_the_queue(job, monkeypatch, reason):
    code, visited, state = run_one(job, monkeypatch, "error", reason)
    assert code == 0
    assert visited == ["Alpha", "Beta", "Gamma"]
    record = state["books"]["Alpha"]
    assert record["status"] == "deferred"
    assert record["worker_status"] == "error"
    assert record["reason"] == reason


@pytest.mark.parametrize("reason", SYSTEMIC_REASONS)
def test_systemic_worker_error_still_fails_and_stops_the_queue(job, monkeypatch, reason):
    code, visited, state = run_one(job, monkeypatch, "error", reason)
    assert code == 1
    assert visited == ["Alpha"]
    assert state["books"]["Alpha"]["status"] == "error"
    assert "worker_status" not in state["books"]["Alpha"]


@pytest.mark.parametrize("reason", [
    *REFUSED_ROUTE_REASONS,
    "No acceptable candidate",
    "Edition unresolved: the entry credits Sidney Hook as editor; no attachment began.",
    "Contradictory record for The Crash of 1929; bibliography unchanged.",
])
def test_per_book_deferral_stays_deferred(job, monkeypatch, reason):
    code, visited, state = run_one(job, monkeypatch, "deferred", reason)
    assert code == 0
    assert visited == ["Alpha", "Beta", "Gamma"]
    assert state["books"]["Alpha"]["status"] == "deferred"
    assert "worker_status" not in state["books"]["Alpha"]


@pytest.mark.parametrize("reason", [
    "Anna's Archive browser access was denied by security policy; CLI staging lacked its secret key.",
    "No verified PDF. Browser policy denied Anna's Archive access; download credentials were unavailable.",
    "Remote staging lacked a member key; independent searches found no copy.",
    "1Password authentication timed out before staging.",
    "Emacs was unavailable, so the attachment could not be prepared.",
    "The paper-fetch runtime is missing.",
    "Worker shell commands were refused by the sandbox.",
    "A security-hook import crash blocked every command.",
])
def test_deferral_naming_a_systemic_failure_fails_the_job(job, monkeypatch, reason):
    code, visited, state = run_one(job, monkeypatch, "deferred", reason)
    assert code == 1
    assert visited == ["Alpha"]
    record = state["books"]["Alpha"]
    assert record["status"] == "error"
    assert record["worker_status"] == "deferred"
    assert record["reason"] == reason


def test_refused_route_with_a_started_operation_still_requires_reconciliation():
    result = {"status": "error", "reason": REFUSED_ROUTE_REASONS[0], "operation_id": "op-1", "file": ""}
    assert batch.outcome_status(result) == "error"


def stage(attempt, book, *, copy_name="staged.pdf"):
    """Write a worker's staged artifacts for BOOK and return its result."""
    original = attempt / "original.pdf"
    original.write_bytes(b"%PDF-1.7 synthetic fixture bytes for " + book["key"].encode())
    copy = attempt / copy_name
    copy.write_bytes(original.read_bytes())
    sha = hashlib.sha256(original.read_bytes()).hexdigest()
    target = {"title": "Synthetic Book", "author": "Example, Alice", "year": "1960",
              "edition": "first", "language": "english"}
    md5 = hashlib.md5(original.read_bytes()).hexdigest()
    inventory = {"version": 1, "target": target, "candidates": [{"md5": md5, "format": "pdf"}]}
    review = {"file": str(original), "sha256": sha}
    for check in ("identity", "edition", "language", "completeness", "physical_pages"):
        review[check] = {"status": "verified", "evidence": "Synthetic fixture evidence."}
    reviews = {"version": 1, "target": target, "candidates": {md5: review}}
    selection = {"status": "ok", "selected": {
        "file": str(original), "md5": md5, "sha256": sha, "size_bytes": original.stat().st_size},
        "identity": batch.identity(book), "language": "english"}
    for name, value in (("inventory", inventory), ("reviews", reviews), ("selection", selection)):
        batch.write_json(attempt / f"{name}.json", value)
    evidence = attempt / "evidence.json"
    batch.write_json(evidence, {
        "inventory": str(attempt / "inventory.json"), "reviews": str(attempt / "reviews.json"),
        "selection": str(attempt / "selection.json"), "staged_file": str(copy),
        "staged_sha256": sha})
    return {"status": "staged", "key": book["key"], "reason": "Reviewed copy staged",
            "category": "", "file": str(copy), "sha256": sha, "operation_id": "", "evidence": str(evidence)}


def staging_worker(visited):
    def worker(command, prompt, attempt, timeout, env):
        book = json.loads((attempt / "input.json").read_text())["book"]
        visited.append(book["key"])
        batch.write_json(attempt / "result.json", stage(attempt, book))
    return worker


@pytest.fixture
def staged_result(job):
    args, inspection, state = job
    attempt = args.state_dir / "attempt-review"
    attempt.mkdir()
    book = {"key": "Alpha", "file": "", "title": "Synthetic  Book", "edition": "",
            "date": "1960", "isbn": "", "language": ""}
    return stage(attempt, book), book, attempt, inspection


def test_staged_result_is_success_and_keeps_the_attempt(job, monkeypatch, capsys):
    args, inspection, state = job
    args.limit = 3
    visited = []
    monkeypatch.setattr(batch, "run_agent", staging_worker(visited))
    assert batch.execute(args, inspection, state) == 0
    assert visited == ["Alpha", "Beta", "Gamma"]
    saved = batch.read_state(args.state_dir / "state.json")["books"]
    assert {record["status"] for record in saved.values()} == {"staged"}
    attempt = Path(saved["Alpha"]["attempt"])
    assert attempt.is_dir() and (attempt / "staged.pdf").is_file()
    assert json.loads((attempt / "input.json").read_text())["identity"]["key"] == "Alpha"


def test_two_batches_without_a_drain_select_disjoint_books(job, monkeypatch):
    args, inspection, state = job
    visited = []
    monkeypatch.setattr(batch, "run_agent", staging_worker(visited))
    assert batch.main(cli_args(args)) == 0
    assert batch.main(cli_args(args)) == 0
    assert visited == ["Alpha", "Beta"]


@pytest.mark.parametrize("status", ["staged", "attaching", "attach-error"])
def test_drain_owned_records_are_never_selected(status):
    books = [{"key": "Alpha"}, {"key": "Beta"}]
    state = {"version": 1, "books": {"Alpha": {"last_attempt": 0, "status": status}}}
    assert [book["key"] for book in batch.select_works(books, state, 5)] == ["Beta"]
    assert batch.select_works(books, state, 5, only="Alpha") == []


def test_overlapping_drain_update_survives_batch_writes(job, monkeypatch):
    args, inspection, state = job
    args.limit = 2
    drain_record = {"last_attempt": 0, "status": "staged", "attempt": "/drain/attempt"}
    batch.write_json(args.state_dir / "state.json", {"version": 1, "books": {"Zeta": drain_record}})
    visited = []
    staging = staging_worker(visited)

    def worker(command, prompt, attempt, timeout, env):
        # The Emacs drain claims and finishes its own record while a worker runs.
        for change in ({"status": "attaching"}, {"status": "attached", "file": "/library/zeta.pdf"}):
            completed = subprocess.run(
                [sys.executable, str(Path.home() / "repos/dotfiles/bin/pdf-queue-lock"),
                 "--state-dir", str(args.state_dir), "merge", "Zeta", json.dumps(change)],
                capture_output=True, text=True, timeout=60)
            assert completed.returncode == 0, completed.stderr
        staging(command, prompt, attempt, timeout, env)

    monkeypatch.setattr(batch, "run_agent", worker)
    assert batch.main(cli_args(args)) == 0
    saved = batch.read_state(args.state_dir / "state.json")["books"]
    assert saved["Zeta"] == {**drain_record, "status": "attached", "file": "/library/zeta.pdf"}
    assert saved["Alpha"]["status"] == saved["Beta"]["status"] == "staged"


def test_staged_result_revalidates_the_retained_review(staged_result):
    result, book, attempt, inspection = staged_result
    batch.validate_result(result, book, attempt, inspection)


@pytest.mark.parametrize("defect", [
    "operation", "copy-changed", "not-pdf", "copy-outside", "copy-is-original",
    "identity-changed", "identity-missing", "language-missing", "evidence-binding",
    "missing-semantic-check", "original-changed", "wrong-selection",
])
def test_staged_result_cannot_skip_required_evidence(staged_result, defect):
    result, book, attempt, inspection = staged_result
    copy = Path(result["file"])
    selection_path = attempt / "selection.json"
    selection = json.loads(selection_path.read_text())
    if defect == "operation":
        result["operation_id"] = "bib-operation-1"
    elif defect == "copy-changed":
        copy.write_bytes(copy.read_bytes() + b"changed")
    elif defect == "not-pdf":
        copy.write_bytes(b"not a PDF")
    elif defect == "copy-outside":
        outside = attempt.parent / "outside.pdf"
        outside.write_bytes(copy.read_bytes())
        result["file"] = str(outside)
    elif defect == "copy-is-original":
        result["file"] = selection["selected"]["file"]
    elif defect == "identity-changed":
        book["edition"] = "2"
    elif defect == "identity-missing":
        del selection["identity"]
    elif defect == "language-missing":
        selection["language"] = ""
    elif defect == "evidence-binding":
        evidence = json.loads(Path(result["evidence"]).read_text())
        evidence["staged_sha256"] = "0" * 64
        batch.write_json(Path(result["evidence"]), evidence)
    elif defect == "missing-semantic-check":
        reviews = json.loads((attempt / "reviews.json").read_text())
        del next(iter(reviews["candidates"].values()))["completeness"]
        batch.write_json(attempt / "reviews.json", reviews)
    elif defect == "original-changed":
        original = Path(selection["selected"]["file"])
        original.write_bytes(original.read_bytes() + b"unreviewed bytes")
    else:
        selection["selected"]["sha256"] = "0" * 64
    batch.write_json(selection_path, selection)
    with pytest.raises(ValueError):
        batch.validate_result(result, book, attempt, inspection)


def test_staged_result_with_an_operation_stops_the_queue(job, monkeypatch):
    args, inspection, state = job
    args.limit = 3

    def worker(command, prompt, attempt, timeout, env):
        book = json.loads((attempt / "input.json").read_text())["book"]
        result = stage(attempt, book)
        result["operation_id"] = "bib-operation-1"
        batch.write_json(attempt / "result.json", result)

    monkeypatch.setattr(batch, "run_agent", worker)
    assert batch.main(cli_args(args)) == 1
    record = batch.read_state(args.state_dir / "state.json")["books"]["Alpha"]
    assert record["status"] == "running"
    assert record["operation_id"] == "bib-operation-1"
    monkeypatch.setattr(batch, "run_agent", lambda *a, **kw: pytest.fail("worker started"))
    assert batch.main(cli_args(args)) == 1


def test_identity_normalizes_whitespace_and_missing_fields():
    assert batch.identity({"key": "K", "title": " A\n  title ", "date": None}) == {
        "key": "K", "type": "book", "title": "A title", "edition": "", "date": "",
        "isbn": "", "language": ""}


def test_preflight_resolves_runtime_without_worker_or_writes(job, monkeypatch, capsys):
    args, inspection, state = job
    monkeypatch.setattr(batch, "run_agent", lambda *a, **kw: pytest.fail("Worker launched"))
    monkeypatch.setattr(batch, "agent_environment", lambda account: {"CODEX_HOME": "/fixture-home"})
    monkeypatch.setattr(batch, "paper_fetch", lambda arguments, timeout: (0, {"status": "ok", "problems": []}))
    before = sorted(path.name for path in args.state_dir.iterdir())
    assert batch.main([*cli_args(args), "--preflight"]) == 0
    report = json.loads(capsys.readouterr().out)
    assert report["ready"] is True and report["missing_books"] == 3
    assert sorted(path.name for path in args.state_dir.iterdir()) == before


def test_preflight_fails_when_the_account_cannot_be_resolved(job, monkeypatch, capsys):
    args, inspection, state = job

    def unresolved(account):
        raise ValueError("Could not resolve Codex account epoch-pool (exit 2)")

    monkeypatch.setattr(batch, "agent_environment", unresolved)
    assert batch.main([*cli_args(args), "--preflight"]) == 1
    assert "epoch-pool" in capsys.readouterr().err


# --- Papers, the browser step, the fix-list and pruning ---

ENGLISH = "the cat and the dog of that house with which this was from are not " * 40
SPANISH = "el gato y los perros del barrio que por una casa con como pero más las " * 40


def paper_tool(replies, calls):
    """A paper-fetch double: REPLIES maps a subcommand to (code, JSON) or a callable."""
    def tool(arguments, timeout):
        arguments = [str(part) for part in arguments]
        calls.append(arguments)
        reply = replies[arguments[0]]
        return reply(arguments) if callable(reply) else reply
    return tool


def fetched(arguments):
    """An `ok` get that writes the PDF where the driver asked for it."""
    out = Path(arguments[arguments.index("--out") + 1])
    out.mkdir(parents=True, exist_ok=True)
    pdf = out / (arguments[arguments.index("--name") + 1] + ".pdf")
    pdf.write_bytes(b"%PDF-1.4 fixture")
    return 0, {"status": "ok", "reason": "", "file": str(pdf), "browser_job": None}


def run_papers(job, monkeypatch, replies, text=ENGLISH):
    args, inspection, state = job
    args.kind = "paper"
    calls = []
    monkeypatch.setattr(batch, "paper_fetch", paper_tool(replies, calls))
    inspection.paper_fetch = SimpleNamespace(pdf_text=lambda path: text)
    code = batch.execute(args, inspection, state)
    return code, calls, batch.read_state(args.state_dir / "state.json")["books"]


def test_paper_is_fetched_within_the_budget_group_and_staged_for_the_drain(job, monkeypatch):
    code, calls, saved = run_papers(job, monkeypatch, {"get": fetched})
    assert code == 0
    command = calls[0]
    assert command[:2] == ["get", "On Paper1"]
    assert command[command.index("--budget-group") + 1] == "personal"
    assert command[command.index("--author") + 1] == "Doe"
    record = saved["Paper1"]
    assert record["status"] == "staged" and record["kind"] == "paper"
    attempt = Path(record["attempt"])
    result = json.loads((attempt / "result.json").read_text())
    pdf = Path(result["file"])
    assert result["sha256"] == hashlib.sha256(pdf.read_bytes()).hexdigest()
    # What the Emacs drain reads: the entry's own file, identity and language.
    assert json.loads((attempt / "input.json").read_text())["bibliography"] == str(job[0].bibs[0])
    selection = json.loads((attempt / "selection.json").read_text())
    assert selection["identity"]["type"] == "article" and selection["language"] == "english"


def test_paper_without_langid_takes_its_language_from_the_document(job, monkeypatch):
    for paper in job[1].papers:
        paper["language"] = ""
    code, calls, saved = run_papers(job, monkeypatch, {"get": fetched}, text=SPANISH)
    selection = json.loads((Path(saved["Paper1"]["attempt"]) / "selection.json").read_text())
    assert selection["language"] == "spanish"


def test_paper_of_undetermined_language_goes_to_the_fix_list(job, monkeypatch):
    for paper in job[1].papers:
        paper["language"] = ""
    code, calls, saved = run_papers(job, monkeypatch, {"get": fetched}, text="12 34 " * 500)
    assert code == 0
    assert saved["Paper1"]["status"] == "deferred" and saved["Paper1"]["outcome"] == "metadata"
    assert "Paper1" in (job[0].state_dir / "fix-list.org").read_text()


def test_language_detection_refuses_an_unclear_text():
    assert batch.detect_language(ENGLISH) == "english"
    assert batch.detect_language(SPANISH) == "spanish"
    assert batch.detect_language(ENGLISH + SPANISH) == ""
    assert batch.detect_language("the and of") == ""


def test_browser_job_runs_in_paper_fetchs_own_browser(job, monkeypatch):
    def browse(arguments):
        return 0, {"status": "ok", "jobs": [{"status": "ok", "file": fetched(
            ["--out", arguments[arguments.index("--out") + 1], "--name", "Paper"])[1]["file"]}]}
    replies = {"get": (2, {"status": "needs-browser", "reason": "challenge",
                           "browser_job": {"path": "/fixture/job.json"}}),
               "browse": browse}
    code, calls, saved = run_papers(job, monkeypatch, replies)
    assert code == 0
    assert calls[1][:2] == ["browse", "/fixture/job.json"]
    assert saved["Paper1"]["status"] == "staged"


@pytest.mark.parametrize("status,outcome,waits", [
    ("unavailable", "unavailable", 90), ("needs-person", "needs-person", 14),
    ("transient", "transient", 0),
])
def test_paper_outcomes_are_recorded_apart_and_only_unavailable_is_a_gap(
        job, monkeypatch, status, outcome, waits):
    code, calls, saved = run_papers(job, monkeypatch, {"get": (4, {"status": status, "reason": "r"})})
    assert code == 0
    record = saved["Paper1"]
    assert record["status"] == "deferred" and record["outcome"] == outcome
    if waits:
        assert record["retry_after"] == pytest.approx(time.time() + waits * 86400, abs=60)
    else:
        assert "retry_after" not in record


def test_spent_quota_is_not_an_attempt_and_leaves_no_record(job, monkeypatch):
    code, calls, saved = run_papers(job, monkeypatch, {"get": (7, {"status": "quota", "reason": "spent"})})
    assert code == 0
    assert saved == {}
    assert not list(job[0].state_dir.glob("attempt-*"))


def test_lapsed_membership_fails_the_run_without_recording_a_gap(job, monkeypatch, capsys):
    args, inspection, state = job
    replies = {"get": (3, {"status": "blocked", "reason": "membership lapsed"})}
    monkeypatch.setattr(batch, "paper_fetch", paper_tool(replies, []))
    assert batch.main([*cli_args(args), "--kind", "paper"]) == 1
    assert "membership lapsed" in capsys.readouterr().err
    assert batch.read_state(args.state_dir / "state.json")["books"] == {}


def test_tool_failure_on_a_paper_fails_the_run(job, monkeypatch):
    code, calls, saved = run_papers(job, monkeypatch, {"get": (1, {"status": "error", "reason": "bug"})})
    assert code == 1
    assert saved["Paper1"]["status"] == "error" and saved["Paper2"]["status"] == "error"


def test_paper_fetch_without_json_is_a_tool_failure(monkeypatch):
    monkeypatch.setattr(batch, "PAPER_FETCH", "/usr/bin/false")
    with pytest.raises(RuntimeError, match="paper-fetch browse failed"):
        batch.paper_fetch(["browse", "--preflight"], 10)


def test_broken_browser_fails_the_run_before_the_worker_starts(job, monkeypatch, capsys):
    args, inspection, state = job

    def broken(book, attempt):
        raise RuntimeError("paper-fetch browse failed (exit 1): Chromium did not start")

    monkeypatch.setattr(batch, "annas_search", broken)
    monkeypatch.setattr(batch, "run_agent", lambda *a, **kw: pytest.fail("Worker launched"))
    assert batch.main(cli_args(args)) == 1
    assert "Chromium did not start" in capsys.readouterr().err
    assert batch.read_state(args.state_dir / "state.json")["books"]["Alpha"]["status"] == "error"


def test_worker_input_names_the_search_page_and_budget_group(job, monkeypatch):
    args, inspection, state = job
    seen = []

    def worker(command, prompt, attempt, timeout, env):
        seen.append(json.loads((attempt / "input.json").read_text()))
        batch.write_json(attempt / "result.json", result_for(attempt))

    monkeypatch.setattr(batch, "run_agent", worker)
    assert batch.execute(args, inspection, state) == 0
    assert seen[0]["annas_search"]["status"] == "ok" and seen[0]["budget_group"] == "personal"


def test_member_key_is_kept_cached_for_each_sandboxed_worker(job, monkeypatch):
    args, inspection, state = job
    order = []
    monkeypatch.setattr(batch, "keep_member_key_cached", lambda seconds: order.append(seconds))

    def worker(command, prompt, attempt, timeout, env):
        order.append("worker")
        batch.write_json(attempt / "result.json", result_for(attempt))

    monkeypatch.setattr(batch, "run_agent", worker)
    assert batch.execute(args, inspection, state) == 0
    assert order == [args.timeout + 600, "worker"]


@pytest.mark.parametrize("reply", [
    lambda arguments, timeout: (8, {"status": "transient", "reason": "member key read failed (rate limit)"}),
    lambda arguments, timeout: (_ for _ in ()).throw(RuntimeError("paper-fetch annas-key failed (exit 2)")),
])
def test_unreadable_member_key_is_reported_without_stopping_the_book(monkeypatch, capsys, reply):
    monkeypatch.setattr(batch, "paper_fetch", reply)
    batch.keep_member_key_cached(4200)
    assert "may be unreadable in the worker" in capsys.readouterr().err


def test_readable_member_key_is_requested_for_the_workers_lifetime(monkeypatch, capsys):
    calls = []
    monkeypatch.setattr(batch, "paper_fetch",
                        lambda arguments, timeout: calls.append(arguments) or (0, {"status": "ok"}))
    batch.keep_member_key_cached(4200.0)
    assert calls == [["annas-key", "--cached-for", 4200]] and capsys.readouterr().err == ""


def test_annas_search_uses_the_isbn_and_reports_a_captcha_as_a_limitation(tmp_path, monkeypatch):
    calls = []
    replies = {"browse": (0, {"status": "ok", "searches": [{"status": "needs-person"}]})}
    monkeypatch.setattr(batch, "paper_fetch", paper_tool(replies, calls))
    found = batch.annas_search({"key": "K", "isbn": "978-0-262-03384-8", "title": "T"}, tmp_path)
    assert calls[0][:3] == ["browse", "--annas-search", "9780262033848"]
    assert found["status"] == "needs-person" and found["html"] == ""
    replies["browse"] = (0, {"status": "ok", "searches": [{"status": "error", "error": "boom"}]})
    with pytest.raises(RuntimeError, match="search failed"):
        batch.annas_search({"key": "K", "isbn": "", "title": "T", "author": "Doe, J."}, tmp_path)
    assert calls[1][2] == "T Doe"


def metadata_deferral(job, monkeypatch):
    args, inspection, state = job
    args.limit = 3

    def worker(command, prompt, attempt, timeout, env):
        key = json.loads((attempt / "input.json").read_text())["book"]["key"]
        result = result_for(attempt, key)
        if key == "Alpha":
            result.update(category="metadata", reason="Typed as a book; the publisher lists a chapter")
        batch.write_json(attempt / "result.json", result)

    monkeypatch.setattr(batch, "run_agent", worker)
    assert batch.execute(args, inspection, state) == 0
    return args, inspection, state


def test_metadata_conflict_is_listed_and_skipped_until_the_entry_changes(job, monkeypatch):
    args, inspection, state = metadata_deferral(job, monkeypatch)
    report = (args.state_dir / "fix-list.org").read_text()
    assert "Alpha (book) :: Typed as a book" in report and "Beta" not in report
    books = inspection.parse_bib_works(args.bibs[0], {"book"})
    assert [book["key"] for book in batch.select_works(books, state, 5)] == ["Beta", "Gamma"]
    assert [book["key"] for book in batch.select_works(books, state, 5, only="Alpha")] == ["Alpha"]
    books[0]["title"] = "Corrected"
    assert "Alpha" in [book["key"] for book in batch.select_works(books, state, 5)]
    assert batch.fix_list(state, books)[1] == 0


def test_category_is_only_valid_on_a_deferral(job):
    args, inspection, state = job
    attempt = args.state_dir / "attempt-x"
    attempt.mkdir()
    result = {**result_for(attempt, status="error"), "category": "metadata"}
    with pytest.raises(ValueError, match="invalid category"):
        batch.validate_result(result, {"key": "Alpha"}, attempt, inspection)


def test_waiting_record_is_skipped_until_its_retry_time():
    works = [{"key": "A"}, {"key": "B"}]
    state = {"version": 1, "books": {
        "A": {"last_attempt": 1, "status": "deferred", "outcome": "unavailable", "retry_after": 200}}}
    assert [w["key"] for w in batch.select_works(works, state, 5, now=100)] == ["B"]
    assert [w["key"] for w in batch.select_works(works, state, 5, now=300)] == ["B", "A"]


def test_every_configured_bibliography_and_type_is_read_and_a_repeated_key_once(tmp_path, capsys):
    first, second = tmp_path / "a.bib", tmp_path / "b.bib"
    first.write_text("@book{One, title = {One}}\n@article{Two, title = {Two}}\n@movie{Film, title = {F}}\n")
    second.write_text("@collection{Three, title = {Three}}\n@incollection{Two, title = {Again}}\n")
    args = SimpleNamespace(bibs=[first, second], config=batch.load_config())
    papers, books = batch.inventory(args, _real_adapter())
    assert [(work["key"], work["bibliography"]) for work in papers] == [("Two", str(first))]
    assert [work["key"] for work in books] == ["One", "Three"]
    assert "Two" in capsys.readouterr().err


def test_prune_keeps_evidence_and_what_the_drain_owns(job):
    args, inspection, state = job
    def attempt(name, status):
        folder = args.state_dir / f"attempt-{name}"
        (folder / "pages").mkdir(parents=True)
        for file in ("book.pdf", "pages/1.png", "evidence.json", "events.jsonl"):
            (folder / file).write_bytes(b"x" * 10)
        if status:
            state["books"][name] = {"last_attempt": 1, "status": status, "attempt": str(folder)}
        return folder
    folders = {name: attempt(name, status) for name, status in [
        ("old", None), ("done", "attached"), ("gap", "deferred"), ("ready", "staged"),
        ("review", "attach-error")]}
    left = lambda name: sorted(str(p.relative_to(folders[name])) for p in folders[name].rglob("*") if p.is_file())
    args.dry_run = True
    assert batch.prune(args, state) == (3, 80)
    assert left("done") == ["book.pdf", "events.jsonl", "evidence.json", "pages/1.png"]
    args.dry_run = False
    assert batch.prune(args, state) == (3, 80)
    assert not folders["old"].exists()
    assert left("done") == left("gap") == ["events.jsonl", "evidence.json"]
    assert left("ready") == left("review") == ["book.pdf", "events.jsonl", "evidence.json", "pages/1.png"]
    assert batch.prune(args, state) == (0, 0)


def test_entry_with_an_unlinked_library_pdf_is_listed_not_acquired(tmp_path, capsys):
    library = tmp_path / "library"
    library.mkdir()
    (library / "One.pdf").write_bytes(b"%PDF-")
    (library / "renamed.pdf").write_bytes(b"%PDF-")
    bib = tmp_path / "a.bib"
    bib.write_text("@book{One, title = {One}}\n@book{Two, title = {Two}, file = {old drive/renamed.pdf}}\n"
                   "@book{Three, title = {Three}}\n")
    args = SimpleNamespace(bibs=[bib], config={**batch.load_config(), "library": str(library)})
    papers, books = batch.inventory(args, _real_adapter())
    state = {"version": 1, "books": {}}
    assert [book["key"] for book in batch.select_works(books, state, 5)] == ["Three"]
    text, count = batch.fix_list(state, books)
    assert count == 2 and str(library / "renamed.pdf") in text and "Three" not in text


def test_new_entries_follow_saves_without_acquiring_backlog_or_duplicate_pdfs(
        job, tmp_path, monkeypatch):
    args, _, _ = job
    bib = args.bibs[0]
    second = tmp_path / "second.bib"
    second.write_text("")
    library = tmp_path / "library"
    library.mkdir()
    attached = library / "already-attached.pdf"
    attached.write_bytes(b"%PDF-")
    (library / "Collision.pdf").write_bytes(b"%PDF-")
    config = tmp_path / "config.json"
    batch.write_json(config, {**args.config, "library": str(library), "paper_limit": 1})
    options = ["--new-entries", "--config", str(config), "--bib", str(bib),
               "--bib", str(second), "--state-dir", str(args.state_dir)]
    monkeypatch.setattr(batch, "adapter", _real_adapter)
    visited_books = []
    monkeypatch.setattr(batch, "run_agent", staging_worker(visited_books))
    papers = []

    def get(arguments):
        key = arguments[arguments.index("--name") + 1]
        papers.append(key)
        if len(papers) == 1:
            # A save to a different bibliography while the first PDF is arriving.
            second.write_text("@inbook{Late, title={Late}, langid={english}}\n")
        return fetched(arguments)

    monkeypatch.setattr(batch, "paper_fetch", paper_tool({"get": get}, []))
    bib.write_text(f"@article{{Old, title={{Old}}, file={{{attached}}}}}\n"
                   "@book{Backlog, title={Backlog}}\n")
    assert batch.main(options) == 0
    assert not (args.state_dir / "state.json").exists()
    bib.write_text("@article{Old, title={Old edited}}\n@book{Backlog, title={Backlog}}\n"
                   "@article{First, title={One}, langid={english}}\n"
                   "@inproceedings{Second, title={Two}, langid={english}}\n"
                   "@article{Unfinished, author={Doe}}\n"
                   "@article{Collision, title={Already in library}}\n"
                   f"@book{{Linked, title={{Has PDF}}, file={{{attached}}}}}\n"
                   "@collection{Volume, title={Book}, langid={english}}\n"
                   "@movie{Film, title={Film}}\n")
    assert batch.main(options) == 0
    assert papers == ["First", "Second", "Late"]
    assert visited_books == ["Volume"]
    assert batch.main(options) == 0
    assert papers == ["First", "Second", "Late"] and visited_books == ["Volume"]
    assert set(batch.read_state(args.state_dir / "state.json")["books"]) == {
        "First", "Second", "Late", "Volume"}
    queue_path = args.state_dir / "new-entries.json"
    assert list(json.loads(queue_path.read_text())["pending"]) == ["Unfinished"]
    bib.write_text(bib.read_text().replace("author={Doe}", "title={Ready}, langid={english}"))
    assert batch.main(options) == 0
    assert papers == ["First", "Second", "Late", "Unfinished"]
    assert json.loads(queue_path.read_text())["pending"] == {}


@pytest.mark.parametrize("new_entries", [True, False], ids=["new-entry", "nightly"])
def test_both_triggers_wait_for_running_acquisition(job, monkeypatch, new_entries):
    from concurrent.futures import ThreadPoolExecutor
    from threading import Event

    args, _, _ = job
    options = (["--new-entries", "--bib", str(args.bibs[0]), "--state-dir", str(args.state_dir)]
               if new_entries else cli_args(args))
    monkeypatch.setattr(batch, "run_agent", staging_worker([]))
    waiting = Event()
    real_flock = fcntl.flock

    def observe(fd, flags):
        if flags == fcntl.LOCK_EX:
            waiting.set()
        return real_flock(fd, flags)

    with ThreadPoolExecutor() as executor:
        with (args.state_dir / "lock").open("a") as other_trigger:
            real_flock(other_trigger, fcntl.LOCK_EX)
            monkeypatch.setattr(fcntl, "flock", observe)
            invocation = executor.submit(batch.main, options)
            assert waiting.wait(5)
            assert not invocation.done()
        assert invocation.result(timeout=10) == 0
    assert (args.state_dir / ("new-entries.json" if new_entries else "state.json")).is_file()


def test_new_entries_attached_during_fetch_never_reach_the_drain(job, monkeypatch, tmp_path):
    args, _, _ = job
    bib = args.bibs[0]
    bib.write_text("")
    options = ["--new-entries", "--bib", str(bib), "--state-dir", str(args.state_dir)]
    monkeypatch.setattr(batch, "adapter", _real_adapter)
    assert batch.main(options) == 0
    bib.write_text("@article{A, title={Paper}, langid={english}}\n@book{B, title={Book}}\n")
    attached = tmp_path / "import.pdf"
    attached.write_bytes(b"%PDF-1.4")

    def attach(title):
        text = bib.read_text().replace(f"title={{{title}}}", f"title={{{title}}}, file={{{attached}}}")
        bib.write_text(text)

    def paper(arguments):
        attach("Paper")
        return fetched(arguments)

    def book(*worker_args):
        attach("Book")
        staging_worker([])(*worker_args)

    monkeypatch.setattr(batch, "paper_fetch", paper_tool({"get": paper}, []))
    monkeypatch.setattr(batch, "run_agent", book)
    assert batch.main(options) == 0
    records = batch.read_state(args.state_dir / "state.json")["books"]
    assert set(records) == {"A", "B"}
    assert all(record["status"] == "deferred" and str(attached) in record["reason"]
               for record in records.values())
