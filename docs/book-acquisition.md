# Book acquisition

The website has no book-acquisition command of its own. The legacy
`scripts/download-missing-pdfs.py` entry point was retired: its separate
discovery bypassed paper-fetch's own candidate routes. The scheduled batch below
uses `scripts/missing_pdf_inventory.py` only to list existing bibliography
entries whose PDF is missing or broken, and to read attachments back.

For manual work, use dotfiles `bin/paper-fetch` for the complete candidate
workflow: `book-candidates`, `book-stage`, `book-inspect`, and `book-select`.
Its maintained command and manifest contract is in
`~/repos/dotfiles/docs/book-acquisition.md`. Bibliographic and attachment
decisions belong to the single shared policy at
`~/repos/dotfiles/agents/bibliography-policy.md`. Search observations,
filenames, scan flags and reported sizes do not approve a file. A selected file
goes through Zotra/Ebib for attachment and bibliography persistence; a
successful selection is not an attached file, a published PDF, or proof that
every provider and candidate was searched.

## Scheduled acquisition

`scripts/download-missing-pdfs-cron.sh` runs
`scripts/download-missing-pdfs-batch.py` using the pinned paper-fetch Python
environment. It retains the existing schedule and log destination. No plist
replacement or reload is needed when the wrapper changes.

`scripts/download-missing-pdfs.json` is the job's configuration: the
bibliography files it reads (`new.bib`, `old.bib`, `migration.bib`), which entry
types count as papers and which as books, the Codex account and paper-fetch
budget group it runs under (both `personal`), the nightly limits and whether
old attempt folders are pruned. The driver inventories missing/broken PDFs in
those files and runs two serial phases:

- **Papers** (articles and chapters): `paper-fetch get` by DOI, or by title and
  first author, within the budget group's allowance. A job the tool leaves for
  a browser, including the slow copy offered when fast downloads are spent,
  runs at once through `paper-fetch browse`. No agent takes part: the tool
  checks that the file matches the work. The driver stages the file with the
  entry's `langid`, or the language its text shows when the entry has none.
- **Books** (books and edited volumes): one Codex worker per entry, with a
  20-minute limit. The driver first runs Anna's Archive search in paper-fetch's
  browser and names the saved page in the worker's input, because Chromium
  cannot start inside the worker's sandbox.

A second launchd trigger runs the same batch driver with `--new-entries` when the
personal bibliography files change. Its first scan records the existing keys.
A new eligible key without a PDF then gets one immediate attempt, even when
several entries arrive in one save. A new entry saved with only a key waits
until a later save supplies its title, DOI (papers) or ISBN (books). An edit
to an existing entry leaves it on the nightly schedule. The trigger records
pending keys in `new-entries.json` and shares the nightly job's acquisition
lock, retry rules, budget and staging directory. It checks again for additions after each download. The 00:37 batch
still covers the backlog and retries. Before offering a downloaded copy to
Emacs, both triggers recheck whether the import already saved a PDF link.

Each outcome is recorded apart. Only paper-fetch's `unavailable` is a gap; it
is retried after 90 days, and a step that needs a person (a CAPTCHA) after 14.
A transient failure rotates to the back of the queue. A spent quota is not an
attempt. A lapsed membership (`blocked`), a tool error or a browser that cannot
run fails the run, so the launchd audit reports it. An entry whose metadata
must be corrected before a PDF can be matched (the worker's `metadata`
category, or a paper whose language cannot be determined) is skipped until the
entry changes, and is listed in `fix-list.org` in the state directory. So is
an entry that links no existing PDF while the library already holds a PDF
under its key or its broken link's file name: fetching another copy would
collide with that file when Emacs attaches it.

Unattempted entries precede the least recently attempted, so an unavailable
work does not monopolize subsequent nights. `--limit`, `--paper-limit`,
`--kind`, `--only` and `--timeout` bound manual runs; `--dry-run` shows both
queues, the fix-list count and what pruning would free, without starting an
agent or changing files. `--bib`, `--config` and `--state-dir` support isolated
checks.

Each worker follows `scripts/download-missing-pdfs-task.md`, which points to
the shared policy and the `add-bib-entry` book procedure. The worker verifies
the existing edition, inspects rendered pages, records hash-bound reviews,
selects the smallest verified eligible copy, and stops at `staged`: it saves
`selection.json` (with the entry identity it matched and the verified
language) and a byte-identical copy of the selected PDF in its attempt
directory. It never writes the bibliography or contacts Emacs, so the job runs
whether or not Pablo's Emacs is up. Review is performed by the agent. It is not a
requirement for a person to approve every download. Ambiguous editions and
unavailable files remain explicit deferred outcomes; infrastructure failures
remain errors. This maintenance task does not rewrite the bibliography to a
different edition or rename existing citation keys.

Private queue state and per-attempt input, events, results and acquisition
evidence live under `/Users/pablostafforini/.local/state/download-missing-pdfs/`.
A process lock prevents overlapping batches. Before recording `staged`, the
driver reruns `book-select` against the retained reviews, checks the copy's
hash against the selected bytes and the saved identity against the entry, and
counts `staged` as success. Interrupted runs retain their evidence for
reconciliation. Never delete that state to hide a failed operation.

Attachment happens in Emacs: `ebib-extras-pdf-queue-drain` (dotfiles
`emacs/extras/ebib-extras.el`, run on an idle timer by
`ebib-extras-pdf-queue-mode`) claims each staged attempt, rechecks the entry's
identity, attaches the copy through the noninteractive Ebib operation, verifies
the result and records `attached` or `attach-error`. Emacs pulls this work; the
job never calls Emacs. Both writers change `state.json` one record at a time
under a shared lock (dotfiles `bin/pdf-queue-lock`). The batch does not select
`staged`, `attaching` or `attach-error` books; an `attach-error` book waits
until Pablo clears it with `ebib-extras-pdf-queue-clear`.

The one exception is a worker whose turn failed before the model acted, as when
the network is down at the scheduled time. Its saved events hold only the
session start, connection retries and the failed turn, so no Ebib operation can
be pending. The next batch releases that record and retries the book first.

Codex uses the account named in the configuration, whichever account Pablo's
sessions currently use, resolved through dotfiles `bin/agent-account-home` (the
account list Emacs also reads), with normal configuration/hooks, explicit
workspace-write permissions and network access. A pool name fails the job: pool
routing needs the running Emacs. Its writable directories are the queue state
directory and paper-fetch's state directory, which holds the quota ledger. No API key or
sandbox-bypass flag is supplied by this job. `--preflight` (also accepted by the
cron wrapper, which then writes no log) resolves all of this without starting
a worker, and asks paper-fetch whether its browser is installed; the launchd
environment check runs it.

With `prune` on, each run frees closed attempts: a folder no record names goes
whole, and an attached, deferred or failed attempt keeps its evidence text
(JSON, logs) and loses its PDFs and rendered pages. Attempts waiting for Emacs
are never touched.

The wrapper no longer commits the entire `old.bib` file: that could include
unrelated user edits. Reviewed attachments are persisted through Ebib. The old
downloader's progress file is preserved but is not proof of review or used as a
completion ledger.
