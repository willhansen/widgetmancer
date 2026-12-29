Each snapshot is a directory or a single markdown file. If extra files need to be
added to a snapshot that is only a file, move it to a directory sharing the
snapshot name, and rename the snapshot's main markdown file to `notes.md`.

This directory represents existing and up-to-date snapshots. If a snapshot is no
longer relevant, update it to relevancy or move it to the `solved/` subdirectory.
Solved snapshots are never deleted and their numbers are never reused, so
`solved/` is part of the record: new snapshots are numbered one past the highest
number in `snapshots/` and `snapshots/solved/` combined. Their history also
remains in git.

## Reviewing snapshots: see the pictures, leave a note

Rendering bugs are hard to judge from a diff. The standalone `snapshot_review`
tool shows the reference/current/diff panes beside a note editor. It records a
free-form snapshot note, supports region annotation on solved goldens, and can
approve golden references.

```
./snapshot-review --all
./snapshot-review goldens
./snapshot-review 0027
```

With no target (or `--all`) it sweeps every open snapshot in turn; a number or
path reviews just that one. `goldens` reviews solved golden snapshots.

The tool renders the **current working tree** as "current", reads the capture
or approved reference as the reference, and overlays flagged regions (`flags.json`)
and golden regions. On a wide terminal the snapshot note (`notes.md`), draft
golden regions, warnings, and `analysis.md` appear in a scrollable column
(`PageUp`/`PageDown`).

Editing keys are the standard line-editor keys (characters, `Enter`,
`Backspace`/`Delete`, arrows, `Home`/`End`), shared with the in-game report
overlay. `Ctrl+S` appends the snapshot note to `notes.md` and stays on the
snapshot; an empty note or missing `notes.md` is skipped. `Ctrl+P` cancels.

A saved note is appended as:

```
## Appended note (YYYY-MM-DD)

<your text>
```

Options: `--snapshots-dir DIR` (base for discovery; default `snapshots/`;
legacy `--issues-dir` is accepted as an alias). `scripts/snapshot_before_after.py`
remains for offline PNG/HTML review of open and solved captures.
