Each snapshot is a directory or a single markdown file. If extra files need to be
added to a snapshot that is only a file, move it to a directory sharing the
snapshot name, and rename the snapshot's main markdown file to `notes.md`.

Every snapshot lives directly under `snapshots/NNNN/`; there is no `solved/`
subdirectory and no open/solved lifecycle. Numbers are never reused: new
snapshots are numbered one past the highest existing number. Human approval is
recorded in the snapshot's `snapshot/approval.json` and archived copy, and is
the reference the review tool compares against current renders.

## Reviewing snapshots: see the pictures, leave a note

Rendering bugs are hard to judge from a diff. The standalone `snapshot_review`
tool shows the reference/current/diff panes beside a note editor. It records a
free-form snapshot note, supports numbered known-bad region annotation, and
records human approval.

```
./snapshot-review --all
./snapshot-review goldens
./snapshot-review 0027
```

With no target (or `--all`) it sweeps every snapshot in number order; a number
or path reviews just that one. `goldens` is an alias for the full snapshot
queue.

The tool renders the **current working tree** as "current", reads the candidate
or approved reference as the reference, and overlays numbered known-bad regions.
The sidebar holds the editable notes (`notes.md` or legacy `issue.md`), regions,
queue, and read-only `analysis.md` panes.

Editing keys are the standard line-editor keys (characters, `Enter`,
`Backspace`/`Delete`, arrows, `Home`/`End`), shared with the in-game report
overlay. `^s` saves notes/regions/candidate and advances (new snapshots are
auto-approved; changed candidates leave the prior approval intact), while `^a`
explicitly promotes the current render to official approval. `^c` quits with a
dirty prompt; `Esc` cancels a drag/pan or closes help without quitting.

Saving writes the editor text directly to `notes.md` (or the legacy `issue.md`
path), replacing the file; an empty note leaves any existing file untouched.
`notes.md` is plain human text: capture metadata and numeric region bounds live
in `snapshot/*.json` (new captures no longer write legacy `flags.json`), not in
generated note headers.

Options: `--snapshots-dir DIR` (base for discovery; default `snapshots/`;
legacy `--issues-dir` is accepted as an alias). `scripts/snapshot_before_after.py`
remains for offline PNG/HTML review of screen captures, optionally outlining
regions from a legacy `flags.json`.
