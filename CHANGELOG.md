# Changelog

Narrative record of work done in the sandbox, where commits are ephemeral.
Each entry corresponds to one focused commit; the bodies below are the commit
messages that would otherwise live only in the (throwaway) sandbox git history.
Hashes are sandbox-local and may not exist outside the container.

Newest first.

---

## 2027-01-02 — Remove region frame border and allow click-created 1x1 regions

### tooling: remove region frame border and allow click-created 1x1 regions

- Removed the selected-region frame border in `snapshot_review`; selection remains visible through the yellow tint and selected label colors without covering image evidence.
- Empty-area left-click in image focus now creates a 1×1 region; dragging still creates larger regions. A click that only moves focus from another pane focuses the image without creating a region, while a drag from that first press still creates.
- Updated keymap hints/help (`L-click/drag:new/move/resize`) and docs (`SNAPSHOT_REVIEW.md`, `SNAPSHOT_REVIEW_TESTING.md`, `SNAPSHOT_REVIEW_UI.md`, README); re-blessed the affected UI-state fixtures (`image-focus-clean`, `regions-selected`, `region-drag-preview`, `save-confirmation`, `approve-prompt`, `narrow-80-controls`, `no-diff-confused`, `regions-recreate-two`, `region-delete`, `help-panel`) as pending human review.
- Added acceptance tests for borderless selected regions and click/focus behavior; 11 of 109 tracked regions are 1×1, supporting the shortcut.
- Tests: `cargo test -p game --features debug-tools --bin snapshot_review` (120), `cargo test -p game --features debug-tools --test snapshot_review_tui --test snapshot_review_ui_states` (14 + 2), `./snapshot-review ui-states verify`, and `./run-tests -E 'not test(solved_goldens_match_approved_references)'` (918 passed, 10 skipped).

---

## 2027-01-02 — Share snapshot writer between report overlay and snapshot_review

### tooling: share snapshot writer between report overlay and snapshot_review

- Added a shared fixture-writing/model API in `game::snapshot::debug`: `SnapshotKind`, `review_snapshot_kind`, `write_review_json`, `NewSnapshot`, and `write_new_snapshot`. Both the in-game report overlay and `snapshot_review` now write new snapshots through it, producing identical files, `review.json` metadata, and initial game approvals.
- `report::finish_snapshot` now writes notes, `review.json`, and auto-approval via the shared writer instead of hand-building JSON and calling `approve_current_snapshot_with_regions`; it no longer writes legacy `flags.json` or the extra `approved` field in `review.json`. `snapshot_review` reuses the shared `SnapshotKind`/review-kind reader and writer and keeps its lock/staging/rollback transaction around it. The overlay UI/layout remains separate from the reviewer UI.
- Added report acceptance coverage for the unified output (no `flags.json`, canonical `review.json`, matching approval regions) and updated README/architecture/review/UI-design docs.
- Tests: `cargo test -p game --features debug-tools --lib report::tests` (26), `cargo test -p game --features debug-tools --bin snapshot_review` (118), `cargo test -p game --features debug-tools --lib game::snapshot::debug::tests` (26), `cargo test -p game --features debug-tools --test snapshot_review_tui --test snapshot_review_ui_states` (14 + 2), and `./run-tests -E 'not test(solved_goldens_match_approved_references)'` (916 passed, 10 skipped).

---

## 2027-01-02 — Stabilize Cargo registry path across Nix shells

### tooling: stabilize Cargo registry path across Nix shells

- Inside Nix shells, `scripts/dev-shell.sh` now exports `CARGO_HOME=$root/target/cargo-home` so Cargo's registry source paths (which are hashed into dependency fingerprints) are identical across host/container/HOME environments; previously alternating shells produced different registry paths and forced full dependency rebuilds.
- Seeded the shared `target/cargo-home` registry cache from the existing Cargo home and verified a cold release rebuild followed by a warm `./snapshot-review --help` in ~0.07s. Updated README and architecture notes.
- Tests: `./snapshot-review --help` warm rebuild (0.05s), `bash -n` for the helper script.

---

## 2027-01-02 — Unify keymap routing, help, hints, and approval confirmation

### tooling: unify keymap routing, help, hints, and approval confirmation

- Made the keymap table own pane-local navigation/deletion, help-panel scrolling/closing, and dirty/approval prompt bindings through explicit pane/help/prompt contexts; removed the hardcoded Regions/Queue/LLM/help/prompt key branches and Esc drag-cancel block from `input.rs`, leaving only raw editor text editing outside the table.
- Added complete grouped `?`/`--help` sections (Global, Notes editor, Image & regions, Regions pane, Queue pane, LLM pane, Mouse, Help panel, Prompts), including mouse wheel/click actions, editor chords, and help-scroll keys. Key labels now cover every bound key token (including Backspace region deletion), contextual hints are derived from table rows, and the unused Shift-case notation was removed.
- Added an approval confirmation modal for `^a` (`y` confirms; `n`/`Esc`/`^c` cancels) with a new `approve-prompt` UI-state fixture; updated contextual hints consistently across panes and refreshed docs.
- Contract tests cover all pane/help/prompt contexts, label/binding coverage, complete help sections, prompt isolation, approval confirmation/cancel, and every registered command dispatch. Re-blessed UI-state fixtures (pending human approval).
- Tests: `cargo test -p game --features debug-tools --bin snapshot_review` (118), PTY/UI-state integration tests (14 + 2), `./snapshot-review ui-states verify`, and workspace nextest excluding known pending golden approvals.

---

## 2027-01-02 — Scope undo stacks per snapshot

### tooling: scope undo stacks per snapshot

- Restored per-snapshot in-memory 32-entry undo stacks (preserved across switching): `^z` only affects the current snapshot, and save/approval undo restores the prior files and pre-save draft/session on existing snapshots. Undo history is never persisted to disk and is lost on exit.
- Creating a new snapshot (`^s` on an in-memory `^k`/`^t` snapshot) is final and not undoable, and clears that snapshot's draft history. `^d` still reverts unsaved draft edits while preserving saved-action undo for the current snapshot.
- Updated keymap help, README, and review/testing/UI-design docs; re-blessed the `help-panel` UI-state fixture; replaced the cross-snapshot undo test with per-snapshot scope and non-undoable creation coverage.
- Tests: `cargo test -p game --features debug-tools --bin snapshot_review` (116), PTY/UI-state integration tests, `./snapshot-review ui-states verify`, and workspace nextest suite excluding known pending golden approvals.

---

## 2027-01-02 — Undo saves and approvals across snapshot switches

### tooling: undo saves and approvals across snapshot switches

- Moved undo history from per-snapshot views to one app-wide 32-entry LIFO stack (`UndoEntry` keyed by snapshot root), so note/region edits and successful saves/approvals survive navigation. Every successful `^s`/`^a` pushes a `Saved` undo entry carrying the previous note/review/screen/approval files plus the pre-save view/session draft state.
- `^z` now restores those files and pre-save draft state (switching back to the affected snapshot when needed), removes newly archived approval copies for new snapshots, removes a newly created snapshot directory for in-memory saves, and reports `undid save/approval of #NNNN`; failed undo re-pushes the entry. `^d` still reverts unsaved drafts and drops their undo entries while preserving saved-action undo.
- Updated keymap help/hints and README/review/testing/UI-design docs, re-blessed the `help-panel` UI-state fixture, and added tests for undo save restoring files/drafts, undo approval after switching to the next snapshot, and undo new-snapshot save removing the directory.
- Tests: `cargo test -p game --features debug-tools --bin snapshot_review` (116), PTY/UI-state integration tests, `./snapshot-review ui-states verify`, and workspace nextest suite excluding known pending golden approvals.

---

## 2027-01-02 — Harden build pipeline reproducibility

### tooling: harden build pipeline reproducibility

- Pinned the Nix devShell toolchain to Rust nightly 2026-09-22 (`flake.nix`), added matching `rust-toolchain.toml` for bare rustup shells, removed the duplicate clippy devShell package, and added `python3`, `ripgrep`, `fontconfig`, and `gawk` needed by repo scripts.
- Stopped ignoring and committed `Cargo.lock`; added `--locked` to repo cargo wrappers and helper cargo invocations.
- Centralized dev-shell re-entry and tool checks in `scripts/dev-shell.sh`; wrappers/scripts now enter the pinned Nix dev shell when available and not already inside one (`IN_NIX_SHELL`), instead of only checking whether some `cargo` exists, and fail fast on missing tools. Added executable bits/shebangs and dev-shell fallbacks to the remainder of the helper scripts; `force-rebuild` now also touches `floating-square-debug` sources.
- Updated README, AGENTS, and architecture docs to point at `./run-tests` and document the pinned toolchain/lockfile behaviour.
- Tests: `./run-tests -p utility` (104 passed), `./run-tests -E 'not test(solved_goldens_match_approved_references)'` (910 passed, 10 skipped), `./snapshot-review --help`, `./snapshot-tool --help`, all modified shell scripts pass `bash -n`, and `nix-instantiate --parse flake.nix` passes. Full `./run-tests` still hits the 7 known pending-approval golden fixtures.

---

## 2027-01-02 — Keep human notes freeform

### tooling: stop generating headers and flagged-region lists in notes.md

- Removed the generated `# Snapshot`/`# Issue` title, `Map`, `Captured`/`Solved`/`Type`, `## Description`, and `## Flagged regions`/`## Flagged squares` wrappers from capture paths: `report::finish_snapshot` now writes only the typed description to `notes.md`, `create_new_snapshot` writes an empty `notes.md`, and `render_snapshot_markdown` ignores metadata/regions (which remain in snapshot JSON and `flags.json`). Removed the unused note template/date helpers.
- Migrated 64 existing fixtures to plain human descriptions (dropping generated metadata and flagged-section blocks while preserving existing appended reviewer notes); the 3 already-freeform notes were unchanged.
- Updated README, `snapshots/README.md`, `docs/SNAPSHOT_REVIEW.md`, and `docs/SNAPSHOT_REVIEW_UI.md` decision log; updated report unit tests to assert notes contain no generated headers or region lists.
- Tests: `cargo test -p game --features debug-tools --lib report::tests`, `--lib game::snapshot::tests`, plus the snapshot_review unit/UI/PTY tests and workspace suite.

---

## 2027-01-02 — Color-code queue statuses and add diff character counts

### tooling: color-code queue statuses and add diff character counts

- Queue approval statuses (`approved`, `changed`, `pending`, `invalid`) now use distinct foreground colors (green, amber, blue, red) while keeping their full text labels; the current-row yellow selection highlight still overrides the color for legibility.
- Added a `CHARS` column showing the number of differing character cells between the primary reference and current render, matching the title/diff pane count; unhydrated background rows show `?` until prefetch completes and background hydration now requests a redraw when it fills in queue data. Widened the default sidebar minimum to fit the queue header at 80 columns, and added `^s:save & next` to the queue focus hints.
- Added the `queue-status-colors` UI-state fixture covering all four status colors, dirty markers, different diff counts, and an unhydrated row; re-blessed all UI-state fixtures (pending human approval) and updated README/behavior/testing docs.
- Tests: `cargo test -p game --features debug-tools --bin snapshot_review` (113), `cargo test -p game --features debug-tools --test snapshot_review_tui --test snapshot_review_ui_states` (14 + 2), and `./snapshot-review ui-states verify`.

---

## 2027-01-02 — Audit snapshot_review UI and tighten labels

### tooling: audit snapshot_review UI and tighten labels

- Simplification audit of tracked fixtures: 106 regions across 37 snapshots are all `bad`; zero use of legacy `linked_snapshot`/`note`/`reason` fields; 66 notes, 58 LLM analyses, 46 approvals, and 42 legacy `flags.json` files confirm the sidebar panes and approval states earn their space.
- Cold-walkthrough fixes: diff pane label now reads `diff: gated N, known-bad K` (plus `, ignored I` when present) instead of `diff gN kN`; queue header `DRTY` became `DIRTY`; `?`/`--help` drag action says `create region` instead of stale `create selected kind`; the color legend only appears when regions exist; selection status is `selected #N (pos/total) [x0,y0,x1,y1]` (or `selected #N [x0,y0,x1,y1]` from the status fallback) without redundant `bad`.
- Deletion pass retained queue `REG`/`DIRTY` columns and the LLM pane (real fixture use); updated stale open/solved, appended-note, `flags.json`, and `g-toggle` wording in `snapshots/README.md`, `README.md`, `docs/ARCHITECTURE.md`, `docs/SNAPSHOT_REVIEW.md`, `docs/SNAPSHOT_REVIEW_TESTING.md`, and the before/after script example. Re-blessed 13 UI-state fixtures (pending human approval) and added screen-contract assertions for the new labels/legend/help copy.
- Follow-up from evidence: 42 fixtures still carry legacy `flags.json` files and unused region metadata fields.
- Tests: `cargo test -p game --features debug-tools --bin snapshot_review` (112), `cargo test -p game --features debug-tools --test snapshot_review_tui --test snapshot_review_ui_states` (14 + 2), `./snapshot-review ui-states verify`, and `cargo test --workspace --features game/debug-tools -- --skip solved_goldens_match_approved_references`.

---

## 2027-01-02 — Slim snapshot_review UI design doc and add review checklists

### docs: slim snapshot_review UI design doc and add review checklists

- Replaced the exhaustive `docs/SNAPSHOT_REVIEW_UI.md` inventory with stable design goals/non-goals, reviewer hierarchy, interaction and visual-prominence principles, a pre-change UI checklist, a periodic deletion/simplification audit procedure, and a decision log recording the recent simplifications.
- Added an `AGENTS.md` pointer requiring the UI checklist before visible `snapshot_review` changes and the audit for substantial UI work or clutter feedback; exact behavior stays in `docs/SNAPSHOT_REVIEW.md`, the keymap table, and tests.
- Documentation-only change; verified with `git diff --check`.

---

## 2027-01-02 — Simplify queue markers/statuses and use one region kind

### tooling: simplify queue markers/statuses and use one region kind

- Removed the redundant queue `C` (current) and `R` (reviewed) marker columns and the persisted `reviewed` tracking: the current row is already highlighted, and the visited flag did not reflect approval or review quality. Saved state now stores only the current queue position (old `reviewed` keys are ignored).
- Replaced cryptic `ok`/`CHG`/`unap`/`INV` approval abbreviations with a `STATUS` column using full labels (`approved`, `changed`, `pending`, `invalid`), and display the single region count (`REG`) instead of bad/good counts.
- Collapsed the two region kinds (`bad` and `good`) into one known-bad region kind: removed the `g` toggle/create-kind command and `good` UI mode, green cutout tints/labels, good/bad masking helpers, and two-kind counts; region labels are now `#N`, and legacy `good` regions are dropped during normalization. Region pane header is `# X0 Y0 X1 Y1`; queue header is `ID STATUS REG DRTY`.
- Renamed UI-state fixtures `regions-bad-good-selected` -> `regions-selected`, `good-drag-preview` -> `region-drag-preview` (both re-blessed; all fixtures pending human approval); updated tests, README, and snapshot review docs for the simplified model.
- Tests: `cargo test -p game --features debug-tools --bin snapshot_review` (112 tests), `cargo test -p game --features debug-tools --test snapshot_review_tui --test snapshot_review_ui_states`, `./snapshot-review ui-states verify`, and `cargo test --workspace --features game/debug-tools -- --skip solved_goldens_match_approved_references`.

---

## 2027-01-02 — Split queue C/R marker header columns

### tooling: split queue C/R marker header columns

- Clarified the queue pane header: `C` (current `>`) and `R` (reviewed `*`) are now spaced as two aligned marker columns (`C R   ID APPR  B/G  DRTY`) instead of the ambiguous `CR` prefix; row formatting and docs match, and UI-state fixtures were re-blessed (pending human approval).
- Tests: `cargo test -p game --features debug-tools --bin snapshot_review --test snapshot_review_ui_states`, `./snapshot-review ui-states verify`.

---

## 2027-01-02 — Clarify sidebar table headers and let notes type question marks

### tooling: add sidebar table headers and let notes type question marks

- Addressed feedback captured in `snapshots/0070`: region and queue sidebar rows now use aligned columns with fixed headers — regions `# KIND X0 Y0 X1 Y1`, queue `CR ID APPR B/G DRTY` — with the header pinned above the scrollable rows and click/scroll math accounting for it.
- `?` now types a literal question mark in the notes pane; help opens with `?` from the image, regions, queue, or LLM panes (`FocusGate::NotEditor`), and notes hints no longer advertise `?:help`. Updated keymap/PTY/harness tests and docs accordingly.
- Re-blessed the 13 checked-in UI-state fixtures for the header rows and notes-hint change (pending human approval).
- Tests: `cargo test -p game --features debug-tools --bin snapshot_review` (113 tests), `cargo test -p game --features debug-tools --test snapshot_review_tui --test snapshot_review_ui_states`, and `./snapshot-review ui-states verify`.

---

## 2027-01-02 — Consolidate snapshot_review state, layout, and modules

### tooling: consolidate snapshot_review state, layout, and modules

- Consolidated active-session state: `ReviewApp` now owns one `active: SessionState` (notes buffer/baseline/cursor, pane scrolls, selection, overlay, alternate reference, pan) plus an app-global `queue_scroll`, replacing nine mirrored fields and the manual copy blocks in `store_session`/`load_session`; callers update the active session then persist it.
- Folded navigation intents into `SnapshotMove`/`LeaveTarget`: `Action::Move(SnapshotMove)`, `Action::SaveAndLeave(LeaveTarget)`, and the old `PendingLeave` now share one vocabulary, and next/previous/end-of-sweep use one `move_by(delta)` path with `finish_sweep`.
- Precomputed `FrameLayout` (hint lines, status height, main bottom, sidebar rect/panes) once per frame/hit-test instead of recomputing contextual hints and sidebar geometry through memoized accessors; sidebar panes expose `iter`/`rect`/`hit`, and `ui::draw_box`/`fill_rect` replace the duplicate sidebar border and row-fill loops.
- Made the keymap table carry its dispatch bindings/command/focus gates so `command_for_event`, `all_commands`, and `key_for_command` derive from the same rows as `?`/`--help` instead of parallel match tables; removed the remaining test-only `ApprovalState` detail/short-label surface and surfaced invalid-archive reasons in the status row.
- Split `store.rs` loading into shared `SnapshotMeta` reads plus metadata/full finish paths (single review.json parse helper for `is_self_snapshot` and loading), and decomposed `save_snapshot` into new-snapshot and existing-snapshot helpers with an `ExistingSnapshotBackup` capture/restore type.
- Centralized region containment/good/bad lookup helpers in `model.rs` and reused them in render overlays, diff/overlay geometry, and pointer hit-testing.
- Split the ~6,800-line `snapshot_review/main.rs` into `main.rs` (startup/state/TUI), `draw.rs` (frame/sidebar drawing), `input.rs` (event/gesture dispatch), and `tests.rs` (in-process tests), with updated review/testing docs and stale UI doc sections pruned to current behavior; extended the logical-time wall-clock allowlist to the split snapshot_review files.
- Tests: `cargo test -p game --features debug-tools --bin snapshot_review` (112 tests), `cargo test -p game --features debug-tools --test snapshot_review_tui --test snapshot_review_ui_states`, `./snapshot-review ui-states verify`, and `cargo test --workspace --features game/debug-tools -- --skip solved_goldens_match_approved_references`.

---

## 2027-01-02 — Simplify snapshot switching and prefetch nearby views

### tooling: simplify snapshot switching and prefetch nearby views

- Centralized snapshot activation in `ReviewApp::switch_to`: hydrate the target, persist the departing session/reviewed marker, restore the target session, reset transient UI, keep the current queue row visible, and save queue state. Global next/previous, queue browsing/clicks, and resolved leave-prompt jumps now share this path (so queue navigation also marks the departed snapshot reviewed and follows the queue consistently); jumping to the already-current snapshot is a no-op instead of clearing transient UI.
- Save-and-leave from the dirty-snapshot prompt now goes through `process_event` as `Action::SaveAndLeave`, recording the normal save confirmation/`last_result` and returning the outcome immediately instead of silently queueing it; the guard is not re-triggered after the user resolves it.
- Background prefetch now orders unhydrated views nearest-first around the selected snapshot (next before previous on ties) so adjacent snapshots are ready when the reviewer switches. `apply_hydrated` only invalidates the metrics cache and marks a redraw when the active view changes.
- Simplified `insert_new_snapshot` to restore a default session instead of duplicating field resets, and folded the duplicated full/metadata approval loaders into one shared implementation with a parse-archive switch.
- Added regression tests for nearest-first prefetch order, consistent reviewed markers across switching paths, and save-and-leave confirmation/outcome; updated review docs, testing plan, and README.
- Tests: `cargo test -p game --features debug-tools --bin snapshot_review`, plus the workspace suite and UI-state verification.

---

## 2027-01-02 — Speed up snapshot_review build, startup, and drawing

### tooling: speed up snapshot_review build, startup, and drawing

- Default `./snapshot-review` to the release profile for fast loading/rendering; set `SNAPSHOT_REVIEW_DEBUG=1` for the faster-to-compile dev profile while iterating on the tool. Updated wrapper docs, README, and `--help` text. Measured `--all` time-to-first-frame: debug ~4.8s -> ~0.86s, release ~0.33s -> ~0.09s; binary size 70MB -> 4.8MB.
- Load lightweight metadata for the queue first, apply `--filter` before rendering, hydrate/render only the selected snapshot before the first frame, and prefetch remaining views in background workers with on-demand hydration on navigation. Metadata loads skip screen parsing, archive-buffer parsing, headless rendering, and analysis parsing; errors surface when a broken view is opened.
- Replace the per-frame sparse `HashMap` terminal buffer with a dense indexed `CellGrid` (with a shared `CellSink` trait so the in-game report overlay keeps its `HashMap`); coalesce bursts of plain text input into one frame paint while flushing before geometry-dependent events.
- Treat zero-sized `terminal_size()` reports as unavailable and fall back to 120x40 until a valid resize arrives.
- Clean compiler warnings: gate test-only helpers with `#[cfg(test)]`, remove the no-op duplicate-snapshot check and unused metric fields, and silence/remove remaining warnings in `game` and `terminal_rendering` that were replayed on every `cargo run`. Refresh stale docs (old `solved/` path, removed UI-state fixtures, queue-modal references, region precedence).
- Added regression/contract tests for metadata deferral + hydration, background hydration application, zero-sized terminal fallback, text-event redraw deferral, and dispatching every registered command. Verified with `cargo test --workspace --features game/debug-tools -- --skip solved_goldens_match_approved_references`, `cargo test -p game --features debug-tools --bin snapshot_review`, the `snapshot_review_tui`/`snapshot_review_ui_states` tests, and `./snapshot-review ui-states verify`.

---

## 2027-01-02 — Require save or abandon before leaving a dirty snapshot

### tooling: require save or abandon before leaving a dirty snapshot

- Switching snapshots (global `^n`/`^p`, queue browsing, queue click/jump, and creating a new snapshot with `^k`/`^t`) while notes or regions are dirty now opens a leave prompt: `s` save and leave, `d` abandon and leave, `Esc`/`^c` stay. No unsaved draft is carried away to a hidden session.
- The guard is centralized in queue jumps and navigation dispatch; saved leave outcomes are included in the exit summary when leaving the last snapshot.
- Added unit coverage for save/abandon/cancel leave flows, dirty queue jumps, and new-snapshot creation dirty guard; updated README and snapshot review docs.
- Tests: `cargo test --workspace --features game/debug-tools -- --skip solved_goldens_match_approved_references`, `cargo test -p game --features game/debug-tools --bin snapshot_review`, `cargo test -p game --features game/debug-tools --test snapshot_review_tui`, `./snapshot-review ui-states verify` (7 golden fixtures remain pending human approval).

---

## 2027-01-02 — Separate annotation saves from explicit render approval

### tooling: separate annotation saves from explicit render approval

- `^s` now saves notes, `review.json`, and the candidate `screen.txt` without replacing an existing approved reference when the current render differs. Auto-approval happens only for a brand-new snapshot with no prior approval (including in-memory `^k` snapshots); when the candidate matches the current approval, edited regions update that approval metadata.
- Added global `^a` to explicitly approve the current candidate render as the official snapshot reference, appending a new archive approval entry while retaining prior approved copies; self snapshots report that they have no game approval archive.
- In-game snapshot filing (`^p`) now automatically archives its captured render as the initial approval with any flagged regions; new snapshot loading prefers live `review.json` regions over older approval regions.
- `^k` now copies the current notes and regions (and next region number) into the new in-memory snapshot, leaving the source snapshot untouched, so a regression candidate can be edited as a new numbered snapshot.
- Updated README, snapshot review docs, snapshots README, and UI-state fixtures (pending human approval).
- Tests: `cargo test --workspace --features game/debug-tools -- --skip solved_goldens_match_approved_references`, `cargo test -p game --features game/debug-tools --bin snapshot_review`, and `./snapshot-review ui-states verify`. The 7 golden fixtures remain pending human approval.

---

## 2027-01-02 — Trim blank snapshot margins and use near-edge list auto-scroll

### tooling: trim blank snapshot margins and use near-edge list auto-scroll

- Compute `visible_frame_bounds` across the displayed reference/current/candidate buffers and use it for layout choice, window crop, pan clamping, and off-crop diff counting. Fully blank edge rows/columns are trimmed and panning cannot scroll into them; added unit coverage for trimmed bounds and clamped panning.
- Add `scroll_with_margin` and use it for queue browsing and region selection auto-scroll: lists only scroll when the selector gets within a small near-edge margin (25% of the viewport, capped 1-3 rows) instead of snapping to an edge on every move. Queue visibility also follows global next/previous navigation.
- Updated the PTY pan test for the trimmed-frame behavior and review docs.
- Tests: `cargo test --workspace --features game/debug-tools -- --skip solved_goldens_match_approved_references`, `cargo test -p game --features game/debug-tools --bin snapshot_review`, `cargo test -p game --features game/debug-tools --test snapshot_review_tui`, and `./snapshot-review ui-states verify`. The 7 golden fixtures remain pending human approval.

---

## 2027-01-02 — Flatten snapshots, simplify review keys, and add Ctrl-Z undo

### tooling: flatten snapshots, simplify review keys, and add Ctrl-Z undo

- Removed the `solved/` subdirectory and open/solved lifecycle across snapshot discovery, review, numbering, verification, and docs: all snapshots now live flat under `snapshots/NNNN/`. Migrated existing solved snapshots into the flat directory and renamed the four descriptive snapshots to 0066 (black-block-deep-in-portal), 0067 (black-diagonal-portal-seam), 0068 (player-border-rotation), and 0069 (touching-floating-square-background).
- Removed the approved lifecycle flag, `a` shortcut, and moves between open/solved. Human approval is now only the archive copy in `approval.json`; `^s` saves/submits the current render and commits archive approval when invoked by the human reviewer.
- Removed `^x` snapshot deletion, `^e` replace/delete saved note, `^a` LLM collapse toggle (LLM analysis is now an always-visible read-only pane), `^o` queue modal, `[`/`]` region cycling, and legacy `u` undo. `Esc` no longer quits; it only cancels drags/pan/closes help. Kept `^k`/`^t`, middle-click delete, sidebar frame drag, and the `?` help panel.
- Queue-pane focus now browses snapshots with `j`/`k`, Up/Down, Left/Right, and the mouse wheel, with PgUp/PgDn paging; sidebar rows keep approval tags, bad/good region counts, and note/region dirty breakdown. CLI `--filter` remains available.
- Replaced `u` with `^z` as unified LIFO undo for notes and region actions: typing bursts within one second coalesce into one undo step, and region delete via `x`/Delete or middle-click is undoable.
- Updated README, AGENTS, snapshot docs, review docs, and UI-state fixtures (pending human approval).
- Tests: `cargo test --workspace --features game/debug-tools -- --skip solved_goldens_match_approved_references`, `cargo test -p game --features game/debug-tools --bin snapshot_review`, `cargo test -p game --features game/debug-tools --test snapshot_review_tui`, and `./snapshot-review ui-states verify`. The golden gate reports 7 fixtures pending human approval (0007/0008/0012/0017/0018/0019/0025).

---

## 2026-12-31 — Queue browsing, filters, richer queue rows, and drop agent approvals

### tooling: browse and filter snapshots, enrich queue rows, drop agent approvals

- Removed the `agent` approval entries and copies from 0008/0012/0017/0018/0019/0025 so those fixtures again compare against the prior human (`will`) approval and report `CHANGED`; the solved-golden gate intentionally fails those six until a human reviews and approves them.
- Queue pane focus now browses snapshots directly: `j`/`k`/arrows and the mouse wheel switch to the previous/next snapshot, `PgUp`/`PgDn` page through them, and the current row stays in view; clicking a row still opens it. Added `jump_to`/`browse_queue` coverage.
- Queue modal now shows column headers `C R POS ID KIND REF APPROVAL DIFF B/G DIRTY`, including separate bad/good region counts and `note`/`regions`/`note+regions` dirty breakdown; sidebar queue rows show compact approval tags (`ok`/`CHG`/`unap`/`INV`), bad/good counts, and `D(...)` dirty markers.
- Added CLI `--filter all|review-needed|dirty|approved` to both open and `goldens` modes, sharing the `^o` queue filter predicates; updated usage/hints and docs.
- Re-blessed affected UI-state fixtures pending human approval.
- Tests: `cargo test -p game --features game/debug-tools --bin snapshot_review`, `cargo test --workspace --features game/debug-tools -- --skip solved_goldens_match_approved_references`, `./snapshot-review ui-states verify`; the six CHANGED solved goldens remain pending human review.

---

## 2026-12-31 — Draw exposed direct-column walls in mixed portal cells

### game: draw exposed direct-column walls in mixed portal cells

- Draw exposed wall voxels for a depth-0 column whose top cell is not the resolved layer when every visibility layer at that source cell has a drawable; portal-void competing layers keep walls suppressed (0009), fixing the missing direct cube side below a mixed top cell in 0029.
- Added `mixed_cell_direct_column_keeps_its_wall_over_direct_void` (failed pre-fix: glyph read `' '` instead of `'▒'`) and `mixed_cell_direct_column_with_void_portal_layer_keeps_wall_hidden`.
- Re-blessed solved fixtures whose only diffs were added exposed-side wall cells (0008/0012/0015/0017/0018/0019/0025); recorded agent approvals for the six already-approved fixtures and kept their prior approved copies.
- Updated ROADMAP item 17, OCCLUSION_MODEL_PLAN progress, and 0029 analysis progress.
- Tests: `cargo test --workspace --features game/debug-tools`; `./snapshot-tool verify-issues` (43 OK).

---

## 2026-12-31 — Run solved golden verification in the regular test suite

### tooling: run solved golden verification in the regular test suite

- Added `crates/game/tests/solved_goldens.rs`, an integration test calling `debug::verify_issues(&[])` so `./run-tests` and `cargo test --workspace --features game/debug-tools` fail on solved golden render regressions without relying on a separate manual command; it asserts at least one fixture was checked.
- Updated AGENTS/README verification notes to distinguish the automatic gate from the standalone `./snapshot-tool verify-issues` report.
- Tests: `cargo test --workspace --features game/debug-tools`, `./snapshot-review ui-states verify`, and `./snapshot-tool verify-issues` pass.

---

## 2026-12-31 — Show LLM notes by default and add notes word-editing shortcuts

### tooling: show LLM notes by default and add notes word-editing shortcuts

- LLM notes now render their analysis content in the sidebar pane by default instead of showing only a hidden-line placeholder; `^a` collapses/expands when desired. Synthetic/loaded views and UI states default to expanded.
- Extended the notes pane's basic editing controls without advertising them in hints/help: Ctrl+Backspace (`0x08`/`0x17`/Alt+Backspace/CSI-u Ctrl+Backspace) deletes the previous word (folding a trailing formatting newline first), Ctrl+Delete deletes the next word, Ctrl+Left/Right move by word, and Ctrl+Home/End jump to buffer start/end. The decoder maps xterm modified-key sequences to semantic edit commands.
- Added TextBuffer, input-decoder, harness, and real-PTY coverage for LLM-default visibility and notes word-editing shortcuts; updated README, behavior reference, UI design doc, and testing plan.
- Tests: `cargo test --workspace --features game/debug-tools`, `./snapshot-review ui-states verify`, and `./snapshot-tool verify-issues` pass.

---

## 2026-12-31 — Refine snapshot review sidebar sizing, expansion, and notes tail cursor

### tooling: refine snapshot review sidebar sizing, expansion, and notes tail cursor

- Sidebar is no longer collapsible: removed `^v`/sidebar-collapsed state and hints. It stays present whenever the terminal can keep usable panes; dragging its left frame resizes width live (clamped to preserve 40 columns for image evidence).
- Made the focused sidebar pane expand to claim about two thirds of the extra height while the other three split the remainder evenly; all four panes use the same rule and human notes are expanded initially.
- Direct notes editing preserves trailing newlines. Clicking past the end of a non-empty final line shows a visual-only cursor on a new line; typing materializes the newline for real, or reuses an existing trailing empty line without adding another.
- Image panes now stay full color when a sidebar pane has focus; only inactive sidebar panes dim.
- Updated help/contextual hints, unit/PTY tests (including frame-drag SGR and tail-cursor behavior), README, snapshot-review docs, and UI-state fixtures (18 states; removed `sidebar-collapsed`).
- Tests: `cargo test --workspace --features game/debug-tools`, `./snapshot-review ui-states verify`, and `./snapshot-tool verify-issues` pass.

---

## 2026-12-31 — Redesign snapshot review UI around contextual hints and editable sidebar

### tooling: redesign snapshot review UI around contextual hints and editable sidebar

- Replaced the exhaustive always-visible controls block with a focus-aware contextual hint strip plus a plain `?` help panel (grouped key/mouse list, scrollable with PgUp/Dn, arrows, Home/End, and mouse wheel; no search). The single keymap registry drives hints, help, and `--help`; warnings/errors wrap to two status rows; the title is simplified to status/dirty/flag/ref/change summary; the diff label reports `(+N off-view)` changed cells outside the crop.
- Added a collapsible sidebar (`^v`) with separate human-notes, regions, queue, and LLM-notes panes. The tool starts in the human-notes pane; the persisted description loads with the cursor at the end and is edited directly in place. Tab cycles notes -> image -> regions -> queue -> llm notes, clicking focuses/selects/opens rows, and the mouse wheel scrolls hovered panes, the queue modal, and the help list.
- Direct note saving rewrites `notes.md` when it differs from the loaded baseline (unchanged/empty notes are skipped); `^d` reverts unsaved note and region edits to baseline; `^e` confirms replace for edited text or delete when empty/unchanged. Store rollback now handles newly created note files.
- Added named UI states for the help panel and collapsed sidebar, regenerated all UI-state fixtures/tests, and updated README plus `SNAPSHOT_REVIEW.md`, `SNAPSHOT_REVIEW_UI.md`, and `SNAPSHOT_REVIEW_TESTING.md`.
- Tests: `cargo test --workspace --features game/debug-tools`, `./snapshot-review ui-states verify`, and `./snapshot-tool verify-issues` pass.

---

## 2026-12-30 — Fix snapshot review UI doc review findings

### docs(tooling): fix snapshot review UI doc review findings

- Fixed command traceability: removed the duplicate `^v` from C12, kept C19 as the context-overlay command, moved C18 into the destructive-confirmation row with C17, and aligned home nodes (I5/I6 include U6.4; I9/I10/I13 use U6.1-U6.3).
- Clarified `^d` semantics throughout: it immediately discards current in-memory note and region drafts without touching persisted notes or fixtures, rather than only clearing the note draft.
- Tightened accuracy around overlays (`m` hides the selected outline too), `Esc` pan-reset precedence, QA approval wording (`ui-states` bless/verify behavior), and clean-state guidance conditions.
- Removed orphaned `T4.x` checklist prefixes left from the deleted temporary TODO, aligned design-check coverage with I13, and clarified visual-prominence color rules and object/state evidence (`good-drag-preview`).
- Tests: `cargo test --workspace --features game/debug-tools`, `./snapshot-review ui-states verify`, and `./snapshot-tool verify-issues` pass.

---

## 2026-12-30 — Show snapshot review UI states sequentially

### tooling: show snapshot review UI states sequentially

- Extended `snapshot_review ui-states show` to accept multiple state names or `--all`, printing each state with its description header one after another in list order (`--plain` still available).
- Updated the CLI parser/usage, integration coverage, and snapshot-review docs; all 17 states now print sequentially with `./snapshot-review ui-states show --all`.
- Tests: `cargo test --workspace --features game/debug-tools` and `./snapshot-review ui-states verify` pass.

## 2026-12-30 — Complete snapshot review workflow, cleanup, context, and prominence work

### tooling: complete snapshot review workflow, cleanup, context, and prominence work

- T1 workflow/state audit: added object × action and state matrices, dead-end audit, lifecycle and action-safety classification to `docs/SNAPSHOT_REVIEW_UI.md`; removed the completed temporary `docs/ui-design-todo.md`.
- T3 prominence/salience: added explicit visual prominence rules per U1-U6, discoverability/action-salience guidance, and the T4 change checklist with bidirectional traceability and periodic audit requirements.
- T2 functionality: added confirmed `^x` snapshot deletion (store lock, base-boundary guard, staging/rollback, queue advance/exit), confirmed `^e` persisted-note replace/delete distinct from `^d` draft clearing, no-diff/no-rationale next-step guidance in U4, and `^v` scrollable context overlay for narrow/short terminals.
- Added nine named UI states (no-diff confusion, long notes/no regions, region delete/recreate, note replace/delete prompts, delete snapshot prompt, queue after delete, narrow long context), updated docs/README/testing plans, and added store, in-process workflow, cell-style prominence, keymap, and PTY coverage.
- Tests: `cargo test --workspace --features game/debug-tools`, `./snapshot-review ui-states verify`, and `./snapshot-tool verify-issues` pass.

## 2026-12-30 — Document testability and process details in UI design TODO

### docs(tooling): document testability and process details in UI design TODO

- Updated `docs/ui-design-todo.md` with the proposed topic order, testability as a design constraint, verification-evidence columns for workflow/state matrices, observable-state and screen/style contracts, structural-vs-human-judgment testing, missing-coverage signals, and the itemized T4 change checklist with verification paths.
- Docs-only; no code changes.

---

## 2026-12-30 — Add temporary UI design improvement TODO

### docs(tooling): add temporary UI design improvement TODO

- Added `docs/ui-design-todo.md` documenting the review findings, top-level topics, decisions to settle, implementation/QA plan, and definition of done for improving the snapshot review UI design model.
- Marked the document as temporary and expected to be deleted once all items are complete and conclusions are folded into permanent docs.
- Docs-only; no code changes.

---

## 2026-12-30 — Replace F2 analysis toggle and tighten UI design doc

### tooling: replace F2 analysis toggle with ^a and tighten snapshot review UI doc

- Replaced the `F2` LLM-analysis toggle with `^a` in the snapshot review keymap, dispatch, collapsed-analysis prompt, `--help`, controls, README, docs, tests, and named UI states. No snapshot review command uses a function key now.
- Renamed the focus hint to `Tab/click:focus` so the click-to-focus gesture is advertised alongside `Tab`; regenerated the two UI states whose controls block rewrapped (`good-drag-preview`, `narrow-80-controls`).
- Tightened `docs/SNAPSHOT_REVIEW_UI.md`: corrected `^r` alternate-reference layout claims, title-fit visibility claims, controls-hint coverage, candidate-pane and creation-kind wording, terminology (`Spatial region detail`, `1×1`), and consolidated duplicated visibility/error-case rules.
- Tests: `cargo test --workspace --features game/debug-tools`, `./snapshot-review ui-states verify`, and `./snapshot-tool verify-issues` pass.

---

## 2026-12-30 — Tighten snapshot review UI design doc

### docs(tooling): fix snapshot review UI design doc review findings

- `docs/SNAPSHOT_REVIEW_UI.md`: keep exact layout thresholds/editor formulas out of the design rationale (link `SNAPSHOT_REVIEW.md` §4 instead), document title segment fitting as greedy-if-it-fits rather than trailing-only shedding, and stop claiming all of `I1`/`I2` is always visible on row 0.
- Clarified command/gesture hint coverage (one visible token per family, alternate aliases may share a token), ambiguous creation-kind wording, `Esc` cancel vs pan-reset behavior, focus terminology, `N:B`/`N:G` labels, and merged-pane wording; trimmed repeated edge-case wording.
- `docs/SNAPSHOT_REVIEW.md`: aligned `Esc` cancel wording with actual behavior (move/resize restores geometry and removes undo; creation cancels preview; pan gesture or Esc with existing pan resets pan).
- Docs-only; no code changes.

---

## 2026-12-30 — Switch snapshot review keybinding display to ^ shorthand

### tooling: switch snapshot review keybinding display to ^ shorthand

- Replaced `Ctrl+<letter>` labels in the snapshot review controls block, `--help`, notifications, editor label, README, and snapshot-review docs with `^<letter>` shorthand: unshifted letters are lowercase (`^s` = Ctrl+s), while case carries Shift (`^S` = Ctrl+Shift+S) as keybinding notation rather than byte-code caret notation.
- Added a `--help` notation note and a keymap contract test; updated PTY/UI-state assertions and regenerated the 8 named UI state snapshots. At 80 columns the controls block wraps to 5 rows instead of 6, returning one row to the evidence area.
- Tests: `cargo test --workspace --features game/debug-tools` and `./snapshot-review ui-states verify` pass.

---

## 2026-12-30 — Model snapshot review UI priorities and hierarchy

### docs(tooling): model snapshot review UI priorities and hierarchy

- Added prioritized information (`I1`-`I11`) and command (`C1`-`C16`) needs tables with frequency and immediacy expectations to `docs/SNAPSHOT_REVIEW_UI.md`.
- Replaced the flat Layout section with a Hierarchical UI model (the UI information architecture): structural tree (`U0`-`U6`), relative allocation/emphasis/visibility table, mode-and-situation visibility table, and a requirements-to-UI traceability matrix tying the needs tables to the UI nodes.
- Framed the document as a design rationale plus requirements-to-UI traceability model; no code changes; docs-only.

---

## 2026-12-30 — Add goals, interfaces, and edge-case sections to snapshot review UI doc

### docs(tooling): add goals, interfaces, and edge-case sections to snapshot review UI doc

- Added `Goals and Non-Goals`, `Interfaces and Data`, and `Edge Cases and Error Handling` sections to `docs/SNAPSHOT_REVIEW_UI.md` while keeping exact bindings, thresholds, and disk rules cross-linked to `docs/SNAPSHOT_REVIEW.md`.
- Corrected UI-doc accuracy issues found during review: `Ctrl+D` is an immediate current-draft clear while quit flows prompt, creation-kind display is image-focus only, cyan tint is for creation previews rather than move/resize previews, `Esc` cancels region drags and resets pan (also aligned in `docs/SNAPSHOT_REVIEW.md`), keymap contract tests cover keyboard commands while mouse dispatch lives in gesture handling, and wording around approval details, context document, shared crop, and human-approval status is tighter.
- No code changes; docs-only.

---

## 2026-12-30 — Refocus snapshot review UI doc on design rationale

### docs(tooling): refocus snapshot review UI doc on design rationale

- Rewrote `docs/SNAPSHOT_REVIEW_UI.md` around user needs, information hierarchy, focus/safety principles, layout intent, gesture rationale, controls/status visual language, and QA rationale, replacing exact bindings/thresholds/persistence lists with cross-links to `docs/SNAPSHOT_REVIEW.md`.
- Moved the UI-only behavior details into `docs/SNAPSHOT_REVIEW.md`: context-column/editor-height layout conditions, controls-line `new:bad`/`new:good` state, label-overlap hit precedence (and fixed the `always moves` label wording), and the UI-state fixture warning about diff-reviewing control-copy changes instead of blind `bless --all`.
- No code changes; docs-only.

---

## 2026-12-30 — Tighten snapshot review UI design doc accuracy

### docs(tooling): tighten snapshot review UI design doc accuracy

- Corrected stale/inaccurate details in `docs/SNAPSHOT_REVIEW_UI.md`: focus title value is `focus:note` (also fixed in `SNAPSHOT_REVIEW.md`), image-only letter list includes `g`, focus-click wording no longer claims context-pane clicks focus, and the layout notes stacked pane labels and context-column height condition.
- Clarified semantics: good regions cut bad areas back to the gated/golden plane rather than marking differences acceptable; middle-click deletion is immediate while left-drag edits wait for the movement threshold; label drag yields to another region's click target when labels overlap.
- Updated UI doc for current UI: controls block shows focus plus `new:bad`/`new:good`, success/info/warning notification persistence wording matches behavior, queue overlay uses the modal box, and QA artifacts section warns that control-copy changes touch all UI state fixtures and should be diff-reviewed rather than blindly re-blessed.

---

## 2026-12-30 — Move regions by label drag and toggle new-region kind with g

### tooling: move regions by label drag and toggle new-region kind with g

- Replaced modifier-drag gestures (`Shift`/`Ctrl`) because tmux did not reliably deliver them: dragging a region's drawn `N:B`/`N:G` label now always moves that region (handy for thin/1x1/no-interior regions), while plain edge/corner drag still resizes.
- Added image-focus `g` to toggle the empty-area creation kind between bad and good regions. The always-visible controls block now shows the active mode as `IMAGE FOCUS  new:bad`/`new:good` and advertises `g:new=bad/good`.
- Label hit-testing respects visual draw order but does not steal clicks when a label overlaps a different region; labels drawn over their own top row still move the region.
- Updated keymap/controls, README/docs, SGR PTY tests (`g` + plain drag for good regions), and regenerated named UI state snapshots; reviewed fixture diffs are limited to the controls block text/wrapping.
- Tests: workspace tests pass (`cargo test --workspace --features game/debug-tools`), `snapshot_review ui-states verify` passes, and `./snapshot-tool verify-issues` reports all 44 fixtures OK.

---

## 2026-12-30 — Switch cutout drag to Ctrl and enable thin region resizing

### tooling: switch cutout drag to Ctrl and enable thin region resizing

- Replaced `Shift`-drag with `Ctrl`-drag for good-region creation on empty space and force-move on existing regions, because tmux captures `Shift`-drag. Updated the keymap/controls block, `--help`, README/docs, SGR PTY tests, and regenerated named UI state snapshots. Good regions remain available alongside plain-drag multiple bad regions.
- Region gestures now resize from every edge/corner, including 1-wide and 1-high regions. When both edges of an axis coincide, both resize flags are set so dragging expands toward the pointer; a 1x1 region expands in the drag direction. `Ctrl`-drag force-moves no-interior/1x1 regions.
- Anchored the shared crop to the drag-start geometry during an active region move/resize so live bounds changes cannot re-center the view and shift pointer-to-square mapping mid-drag.
- Tests: added harness coverage for thin/1x1 resizing, `Ctrl` force-move, and crop anchoring during drags; updated keymap and PTY tests for raw `Ctrl` SGR sequences. Workspace tests pass (`cargo test --workspace --features game/debug-tools`), `snapshot_review ui-states verify` passes, and `./snapshot-tool verify-issues` reports all 44 fixtures OK.

---

## 2026-12-30 — Remove redundant quit chord and resolve tmux key conflict

### tooling: remove redundant quit chord and resolve tmux key conflict

- Removed `Ctrl-P` as a quit/cancel chord: quit uses only `Ctrl-C` and contextual `Esc` (modals and the dirty quit prompt accept `Esc`/`Ctrl-C`), eliminating the redundant binding.
- Reassigned previous-snapshot from `Ctrl-B` to `Ctrl-P` (readline-style pairing with `Ctrl-N`), leaving `Ctrl-B` intentionally unbound so tmux's default prefix does not collide with review navigation.
- Updated the keymap registry, controls block, `--help`, README/docs, and regenerated the named UI state snapshots for the new controls labels.
- Tests: added keymap contract coverage that `Ctrl-P` maps to Previous and `Ctrl-B` is unbound; PTY tests now quit with raw `Ctrl-C`, assert raw `Ctrl-B` produces no redraw, and confirm `Ctrl-P` at the first fixture reports "already at first snapshot" instead of quitting. Workspace tests pass and `ui-states verify` passes.

---

## 2026-12-30 — Streamline snapshot review interactions and add UI state QA

### tooling: streamline snapshot review interactions and add named UI state QA

- Region model: bad and good regions share one stable number sequence and are never auto-deleted; good regions can be drawn anywhere and mask overlapping bad areas for diff classification only. Legacy region note/link metadata is read-compatible but ignored by the UI, and numbered regions replace metadata/notes/links in the document.
- Gestures: behavior is chosen at mousedown with a leave-start-cell threshold: corners always resize, interiors move, edges resize unless the relevant dimension has no interior, and 1x1 moves; Shift-drag on a region force-moves, Shift-drag on empty creates a good region; pointer capture clamps outside-pane motion and release commits the preview; Esc cancels/restores geometry and undo; middle-click deletes.
- Pan/focus/controls: right-drag pans the shared crop (clamped, per-session, reset by Esc, navigating to a new session, and approval), inactive panes are strongly dimmed, F1 help/region-edit modals are removed, and the compact always-visible controls block wraps every control from the keymap registry while image-only letters cannot fire in note focus.
- Input: added `game::input_decode`, a raw stdin byte/SGR decoder used by the review TUI reader thread so right-button motion and Shift/Ctrl/Alt modifier bits survive (Termion 2 drops them), with key/escape/UTF-8 coverage.
- QA/docs: added deterministic named UI state snapshots (`crates/game/tests/ui_states/`) with `snapshot_review ui-states list|show|verify|bless`, human approval metadata and stale-approval detection; wrote `docs/SNAPSHOT_REVIEW_UI.md` and updated README/snapshot-review docs/testing plan.
- Tests: workspace tests pass (`cargo test --workspace --features game/debug-tools`), UI state verify passes, `./snapshot-tool verify-issues` all 46 fixtures OK; added acceptance/harness/PTY tests for shared numbering, Shift good creation, right-drag SGR pan/reset, hit rules, threshold, pointer capture, Esc restore, focus dimming, controls block, and decoder parsing.

## 2026-12-30 — Add dispatch/hotkey coverage, gesture cancellation, and PTY smoke tests

### tooling: add dispatch/hotkey coverage, gesture cancellation, and PTY smoke tests

- Refactored mouse interaction into an explicit `Gesture::{Create, Region}` state and added `Esc` to cancel an active drag without quitting.
- Added exhaustive dispatch-effect tests for every keymap command via the in-process harness; keymap table now exposes `ALL_COMMANDS` and the test verifies coverage.
- Expanded PTY tests with real key sequences for F1 help, F2 analysis expansion, queue filter/jump keys, right-drag mask persistence, and quit-prompt cancel/discard; semantic screen parsing is used for assertions.
- Added a deterministic harness assertion that same-cell mouse holds do not redraw while preview moves redraw once.
- Documented the termion right-button motion limitation (right-button Hold events are dropped; release coordinates still define masks) and updated docs for gesture cancellation.

---

## 2026-12-30 — Add snapshot review test harness, keymap contract, structured UI, and interaction fixes

### tooling: add snapshot review test harness and implement layered interaction fixes

- Documented the layered testing plan in `docs/SNAPSHOT_REVIEW_TESTING.md`: in-process event-loop harness, keymap/dispatch contract, layout-level gesture matrix, focused PTY integration with semantic screen parsing, deterministic performance assertions, and borrowed game-test patterns.
- Added `snapshot_review/harness.rs` (`TestSession`) driving the same `process_event` + draw path as the TUI; `Ctrl+S` now redraws immediately, shows a persistent save confirmation, and saves/submits-and-advances (staying on the last fixture). Removed the overloaded modal `Ctrl+S` (region metadata applies on Enter).
- Introduced a single keymap/command registry in `keymap.rs` used by dispatch, controls, `F1` help overlay, and `--help`; controls show only primary actions and indicate omissions with `…+N(F1)`.
- Improved region gestures: preview-only drags reuse cached metrics, no-op holds/releases stop redrawing, right-drag masks show live valid/invalid colour/feedback, `1×1` regions move, and state revision invalidates metrics on geometry changes.
- Added input batching/mouse `Hold` coalescing (matching the game loop), a structured/styled context document with preserved indentation and collapsible `F2` LLM analysis, and a simpler title.
- Extended the PTY harness with a semantic virtual-screen parser, wait-for-quiet, and resize support; added PTY tests for Ctrl+S redraw/confirmation, focus-dependent `a`, and resize; added keymap contract, harness, gesture, cache, coalescing, and structured-document unit tests.

---

## 2026-12-30 — Replace blanket pre-fix regression-test rule with change-specific evidence

### docs(agents): replace blanket pre-fix regression-test rule with change-specific evidence

- Scoped regression-test expectations by change type: bug fixes require a
  meaningful pre-fix failure for the bug's own assertion; refactors are
  green-to-green with component tests; new features/UX changes use
  acceptance/invariant/PTY/semantic screen tests and only optionally a
  mutation-based failure check; performance uses deterministic structural
  assertions instead of wall-clock thresholds.
- Clarified that tests should exercise the user-visible event -> effect ->
  draw path when the risk is in the loop or renderer, while retaining the
  two-sided snapshot fixture check for captured render bugs.

---

## 2026-12-30 — Split snapshot_review into modules, unify queue/approval, add derived cache

### tooling: split snapshot_review into modules and unify the review model

- Split the 6.9k-line `snapshot_review.rs` binary into `snapshot_review/{main,model,store,render,ui,keymap}.rs`: domain state/document/metrics in `model`, all fixture I/O/archive validation/lock/save transaction in `store`, pure layout/overlay/diff/wrap helpers in `render`, title/queue/modal rendering in `ui`, and a single key-hint table driving both controls and `--help` in `keymap`.
- Unified open/golden CLI parsing and queue loading into one `run_review` path driven by `CliOptions`/`ReviewMode` and fixture-derived capabilities; duplicate open/solved detection still aborts before loading.
- Removed the legacy `Ctrl+G` approval modal/note-editing flow. `Ctrl+S` is now the single save/submit action and always commits archive approval for approved game snapshots; legacy manifest notes remain read-compatible.
- Added `SnapshotMetrics` as the shared derived view (diff breakdown, candidate delta/diff-vs-current, region counts) for title, panes, and queue rows, and moved modal geometry/form rendering to `ui.rs`; controls/help now come from one keymap table.
- Persisted region-number history as `max_region_number` in `review.json` (written by the reviewer and in-game filing) so deleted numbers stay reserved across reloads.
- Tightened archive loading to require `approved/screen-<hash>.txt` under the snapshot directory, added parent-directory sync after directory moves, and updated docs/README/AGENTS tests for the single-action workflow.

---

## 2026-12-30 — Harden snapshot review correctness, UI clarity, and performance

### tooling: harden snapshot review correctness, UI clarity, and performance

- Fixed dirty-last `Ctrl+N` data loss by routing it through the quit guard; quit
  `s` now saves all dirty visible/hidden snapshots and reports every outcome.
- Made saves transactional: in-memory approved snapshots are approved inside the
  staged directory before one rename; existing saves preflight destination moves
  and roll back notes/review/move on approval failure; `Ctrl+G` now takes the
  save lock and reuses the displayed render instead of re-rendering.
- Fixed the document status formatting bug so approved flag and archive approval
  are shown separately, listed good overlay cutouts, and corrected stale labels.
- Cleared/limited undo stacks properly, stopped selection clicks from creating
  no-op undo entries, made metadata edits undoable, and allowed single-cell
  region moves with frame-clamped drags.
- Enforced duplicate open/solved snapshot ids as hard errors; validated archive
  content hashes, filenames, and `saved_copy` path containment.
- Hardened durability: parent-directory fsync after writes/moves, atomic state
  saves, and PID+process-start lock tokens to reject recycled PIDs.
- Improved UI clarity: responsive compact title/controls, ellipsized pane labels,
  persistent warnings/errors, wrapped form-modal fields with real cursors and
  pinned footer help, correct good-overlay cycle labels, and distinct
  flag/archive wording.
- Improved speed: parallel fixture rendering at startup, cached overlay tints,
  diff classes, document wrapping, warnings, persisted-note state and queue
  lines, plus row-major coalesced terminal output and SIGWINCH-driven resize
  handling instead of idle polling.
- Rewrote `docs/SNAPSHOT_REVIEW.md` for current behavior and added regression
  tests for guards, rollback, duplicate ids, archive integrity, undo, clamp,
  notifications, modals, parallel load order, and title/controls fit.

---

## 2026-12-29 — Make cutouts movable/resizable and recover stale save locks

### tooling: add cutout move/resize handles and PID-based stale lock recovery

- Left-drag on a selected bad region/cutout moves it; dragging a border resizes
  it; selection includes good overlays (click masked area); middle-click/x/Delete
  removes selected region/cutout; `u` still undoes geometry edits.
- Save lockfiles now record the holder PID and recover stale locks when the PID
  is dead (or corrupt/empty lock is old); live locks reject concurrent saves.
- Added tests for cutout move/resize/delete and stale/live lock behavior.

---

## 2026-12-29 — Finish snapshot review polish: prompt, cutouts, atomic saves, unified storage

### tooling: add quit prompt, cutout undo/delete, atomic saves, unified review metadata

- Added quit prompt (`s` save current, `d` discard all, `Esc` stay) for dirty
  visible/hidden work and `Ctrl+D` clear-current-draft command; navigation
  continues to preserve in-memory drafts without autosave.
- Added middle-click cutout deletion and geometry undo (`u`), plus cleanup of
  fully masked bad regions/cutouts.
- Hardened snapshot saving/moving with staged temp dirs, atomic temp+sync+rename
  writes, destination checks, and a save lockfile; made solved self-snapshots
  discoverable.
- Unified in-game snapshot filing to write `snapshot/review.json` (bad regions +
  approved flag) so report and reviewer share canonical review metadata while
  retaining legacy `flags.json` loading.
- Added tests for cutout deletion/undo and clear-draft; workspace tests and
  verify-issues pass.

---

## 2026-12-29 — Implement simplified region/approved-flag/snapshot workflow

### tooling: implement bad-region model, approved flag, snapshot creation, resume stack

- Simplified regions to numbered bad regions plus unnumbered good overlay
  cutouts (right-drag); removed `good` verdict/`ignore` UI and migrated legacy
  flags/regions to bad regions; classification/verify now mask bad with good
  overlays and normalize full-cover deletion.
- Added snapshot-level approved flag (`a` toggles; auto-true when no regions/no
  note); `Ctrl+S` saves/submits snapshot changes, writes `snapshot/review.json`
  and notes, moves approved snapshots atomically into `snapshots/solved/` (and
  non-approved under `snapshots/`).
- Added in-memory snapshot creation from current render (`Ctrl+K`) and reviewer
  terminal self-snapshots (`Ctrl+T`, screenshot-only no reconstruction), with
  resume-stack queue insertion (new next, current moved behind, cursor to new);
  queue order stays in-memory and unsubmitted snapshots are not written until
  save and are lost on exit. Navigation preserves in-memory drafts without
  autosave/discard.
- Added unit tests for good-cutout masking/full-cover deletion, resume-stack
  insertion/nesting, self-snapshot save open/solved/load, and approved-flag
  behavior; updated existing region/control tests. Workspace tests and
  verify-issues pass.

---

## 2026-12-29 — Finalize simplified snapshot/approved-flag/in-memory draft model

### docs(tooling): consolidate region/approved/draft model per reviewer decisions

- Unified in-game flags as numbered bad regions; good overlays act as a layer
  above bad regions (mask/subtract; full cover deletes bad); dropped ignore and
  affirmative good statuses.
- Replaced non-visible-issue flag with per-snapshot `approved` boolean (default
  false, auto-true when no regions and no note); saving/submitting approved
  snapshots writes/moves them to snapshots/solved/, otherwise snapshots/.
- Removed auto-save on leave: drafts/new unsubmitted snapshots stay in memory
  for resumption, optional save/discard prompt, and exit loses unsubmitted
  work; submitted snapshots write files.
- Kept self-snapshots as best-effort terminal screenshots for annotation with
  no reconstructive comparison; resume stack in memory with default order on
  restart; listed remaining small implementation details.

---

## 2026-12-29 — Define draft vs submitted/approved snapshot lifecycle

### docs(tooling): clarify draft caching, submission, empty-annotation and discard rules

- Split draft/cached (resumable, not submitted; save/leave caches but does not
  approve) from submitted/approved reference (explicit submit/approve action
  archives baseline and permits solved sorting).
- Defined empty-annotation handling: no note/regions requires confirmation that
  it marks an approved all-good reference; note-only auto-sets the editable
  non-visible-issue flag; abandoning unsubmitted captures discards them;
  creation via review interface is provenance, not implicit approval.
- Noted in-game finish can be the explicit submission event while cancelling
  discards; reviewer-created snapshots start as drafts.

---

## 2026-12-29 — Recommend implementation contracts for simplified snapshot workflow

### docs(tooling): record recommended resolutions for region/save/snapshot workflow

- Added concrete recommendations for save-on-leave (`review.json`, atomic note
  append), bad-region + unnumbered good-cutout schema/classification and mouse/
  key mappings, explicit solved-sorting vs approval with non-visible flag
  blocking, game-render vs self-snapshot artifact contents, in-memory resume
  stack reordering, and acceptance tests.

---

## 2026-12-29 — Clarify self-snapshot and in-memory resume stack

### docs(tooling): self-snapshots are terminal screenshots; resume stack is in-memory

- Defined snapshot-reviewer self-snapshots as a simple terminal-state
  screenshot for annotating with regions/notes, with no reconstructive
  comparison/current-render diff for now.
- Confirmed the resume stack (new snapshot next, saved current behind it) is
  maintained in memory only; queue is generated fresh in default order at
  start, and interruption/crash simply falls back to default ordering rather
  than persisting queue overrides.

---

## 2026-12-29 — Document snapshot creation queue insertion/resume behavior

### docs(tooling): specify new snapshot kinds and next/current queue order

- Documented two creation kinds: game-render snapshot from current render, and
  snapshot-reviewer self-snapshot (artifact schema open).
- Specified queue behavior for both: insert new snapshot next, save current and
  place it immediately behind the new snapshot, then advance to the new one
  (`... C, N ...` -> `... S, C, N ...`), with nested resume-stack order.
- Noted persistence implication: filesystem sort order cannot express this
  order (new ids are highest), so reviewer state needs an ordered queue
  override surviving restart.

---

## 2026-12-29 — Decide default-good regions and document new snapshot workflow

### docs(tooling): confirm option A regions, new-snapshot-from-render, non-visible flag

- Confirmed default-good semantics (option A): bad regions are the only stored
  region status, outside is golden/gated, good overlays subtract bad area and
  fully covering deletes the bad region; explicit approval/archive remains the
  baseline record.
- Documented requested workflow to create a new numbered open snapshot from
  the current render while comparing a snapshot diff, copying game state/input
  history from the source and leaving the source unchanged.
- Documented `non-visible issue` as a fixture-local boolean checkbox/flag that
  keeps visual diffing/approval valid but prevents normal sorting into
  `snapshots/solved/`, with implementation details/open questions listed.

---

## 2026-12-29 — Record proposed subtractive region/approval simplification

### docs(tooling): capture proposed default-good regions and good cutouts

- Documented a proposed simpler region model: default plane good, only bad
  regions stored, good overlays as subtractive cutouts (full cover deletes the
  bad region), no `ignore` status, stable numbers kept on bad regions.
- Listed open questions: verification semantics (known-bad tolerance vs
  not-approved), approval/archive vs “blank of bad regions”, auto-approval
  safety and explicit `non-visible issue` status, mouse/key interaction
  conflicts, and deterministic cutout/overlap storage.

---

## 2026-12-29 — Stable region numbers across delete/redraw

### tooling: persist stable region numbers in annotator and snapshot reviewer

- Added stable 1-based `number` to regions in the in-game report overlay
  (`flags.json` + markdown), shared `Region`, and golden approval regions
  (`approval.json` + JSON output), using monotonic allocation so deleting a
  region never renumbers existing ones or reuses deleted numbers.
- Snapshot reviewer labels, warnings, document lists, selected detail, and
  region metadata use persisted region numbers; approval refresh derives the
  next number from current + historical manifest regions, and legacy data
  without numbers falls back to positional numbering on load.
- Added stable-numbering unit/PTY tests across in-game drafting, draft
  close/reopen, snapshot-review editor delete/redraw, legacy manifest fallback,
  and persisted approval JSON.

---

## 2026-12-29 — Finish issue-to-snapshot naming migration

### tooling: rename issue_review tool, paths, and notes to snapshot terminology

- Renamed the interactive reviewer binary/test/wrapper from
  `issue_review`/`issue-review` to `snapshot_review`/`snapshot-review`; CLI
  uses `--snapshots-dir` with legacy `--issues-dir` accepted as an alias, and
  reviewer state lives under `snapshot_review/<hash>.json`.
- Moved fixture storage `issues/` → `snapshots/` (`snapshots/solved/` for
  solved goldens) and renamed per-snapshot notes `issue.md` → `notes.md`
  (loaders/save keep a legacy `issue.md` fallback). In-game report filing now
  writes `snapshots/`, `notes.md`, and `# Snapshot` headers; functions/helpers
  and `linked_issue` metadata (read legacy, write `linked_snapshot`) updated.
- Updated docs, AGENTS/README, scripts (`snapshot_before_after.py`), and tests
  for the new paths/names. Existing fixture markdown content was left intact.

---

## 2026-12-29 — Review snapshot_review design decisions and record verdicts

### docs(tooling): add design-review status and blockers for proposals

- Reviewed P1–P3 proposals: kept save-on-leave, pending-change review,
  archive hash validation, duplicate identity guard, rename migration, and
  undo; refined resume flags, open-snapshot drafts, and identity axis.
- Flagged the open/solved lifecycle axis as the primary decision blocker
  (problem lifecycle vs snapshot approval) and recommended reconsidering
  snapshot-level resolution outcomes/solve handoff to avoid re-conflating
  snapshots and problems.
- Documented concrete refinements (save failure blocks navigation, legacy
  approval note compatibility, archive path validation, staged rename).

---

## 2026-12-29 — Remove invented note taxonomy and rename reference to snapshot_review

### docs(tooling): simplify notes to freeform snapshot notes and rename doc

- Removed the invented problem-note vs snapshot/region-note taxonomy and
  approval-note domain concept: notes are freeform snapshot/region commentary
  that may mention any problems or none; problem tracking can remain informal
  elsewhere; approval is simply approving a snapshot (+ regions).
- Documented the legacy implementation details (`issue.md` bottom editor,
  region note/link, optional `approval.json.note` comment field) explicitly as
  compatibility/legacy rather than design rules.
- Renamed `docs/ISSUE_REVIEW.md` to `docs/SNAPSHOT_REVIEW.md`, updated README
  and code references, and proposed renaming the binary/command/wrapper/paths
  from `issue_review`/`issues` to `snapshot_review`/`snapshots` with migration
  aliases and no duplicate snapshot copies.

---

## 2026-12-29 — Clarify problem vs snapshot notes and snapshot terminology

### docs(tooling): explain note scopes and propose issue-to-snapshot rename

- Split note scopes explicitly: ad-hoc problem notes track a defect across
  sessions/snapshots and status; snapshot/region/approval notes record review
  rationale for one snapshot/region/approval decision.
- Proposed renaming issue bundles/directories/CLI terminology to snapshots
  with migration aliases, extracting lightweight ad-hoc problem records with
  many-to-many snapshot links, and flattening redundant snapshot nesting.
- Updated unified-queue terminology/examples to be snapshot-centric.

---

## 2026-12-29 — Separate snapshot, problem, region, and approval identities

### docs(tooling): model snapshots and problems as distinct many-to-many entities

- Added a domain-entity section separating snapshot/capture bundles, problem/
  report records, snapshot-owned regions/approval, and problem notes, noting
  one snapshot can exhibit multiple problems and one problem can reference
  multiple snapshots.
- Documented the current directory bundle conflation and its consequences
  (duplicate snapshot copies, snapshot approval vs problem resolution,
  singular region links), and added target directions plus P1 proposal for a
  snapshot/problem split with many-to-many links.
- Updated the uniqueness safety invariant, failure states, and design
  tradeoffs to distinguish duplicate problem records from duplicate snapshot
  copies.

---

## 2026-12-29 — Clarify region semantics, resolution outcomes, and identity safety

### docs(tooling): unify region model, outcomes, and one-issue-one-location safety

- Clarified one region model for open and solved fixtures (bounds/status/note/
  link; default `bad`): notes/links are optional metadata at any time, not a
  separate note-region or issue-annotation type; “draft until approval” means
  not yet verification-effective, and region numbers are positional not
  durable ids (stable ids proposed).
- Documented `ignore` vs `bad` vs `good` vs no region with a verification
  table; clarified resolution outcomes are structured actions/flags rather
  than notes, and distinct from approving a whole solved golden.
- Added a strong one-issue-one-location safety invariant (no id in both open
  and solved; hard-error duplicates; atomic rename-only moves if added), with
  failure-state and design-tradeoff/proposal updates.

---

## 2026-12-29 — Rework needs presentation and clarify mixed-lifecycle semantics

### docs(tooling): replace wide matrix with need cards and fix open-issue semantics

- Replaced the seven-column needs/presentation/actions table with per-need
  cards (N1–N9) carrying the same fields, keeping the feature-inventory warning
  beside them.
- Clarified golden approval regions vs open-issue annotations with a comparison
  table (verdict/storage/verification/promotion).
- Corrected open-issue render semantics: `matches capture` means still
  reproduces, while `changed since capture` may be a fix/regression/other and
  must not be labeled automatically fixed.
- Defined “both sides have edits” for open→solved transitions and the
  authoritative-solved/pending-promotion conflict behavior.

---

## 2026-12-29 — Handle mixed-lifecycle open/golden fixtures in unified queue

### docs(tooling): address open-issue annotations and possibly-fixed fixtures

- Added mixed-lifecycle design notes for a unified queue: issue annotations
  with the same mouse workflow on open fixtures (distinct from golden approval
  regions), `possibly fixed` detection and explicit outcome/note capture for
  open issues resolved by unrelated changes, mutable fixture-kind reloading,
  and open→solved work migration.
- Updated the needs-to-UI matrix and improvement proposals for open-fixture
  annotations and resolution outcomes.

---

## 2026-12-29 — Expand UI-design matrix and describe unified queue direction

### docs(tooling): detail future unified queue and enrich needs-to-UI matrix

- Described a proposed simplification of the open/golden entry points into one
  fixture queue with launch presets/filters, fixture-derived capabilities and
  default focus, one state partition, richer queue filtering, and migration
  risks.
- Expanded the needs-to-UI matrix with task/mode, presentation hierarchy,
  action/input, state/feedback, failure/guard behavior, and
  discoverability/constraints columns while keeping the feature-inventory
  warning beside the table.

---

## 2026-12-29 — Document queue motivation and needs-to-UI matrix

### docs(tooling): add queue-mode rationale and information-needs UI matrix

- Documented why open-issue and solved-golden queues are distinct entry points
  over one review view (different motivation/artifact lifecycle, default focus,
  queue state partition, and approval/region capability) and noted that a
  unified queue is a possible simplification.
- Added a task/needs-first matrix mapping each reviewer question to its current
  presentation and available action, serving as a design completeness check
  between user stories and screen anatomy.

---

## 2026-12-29 — Model each fixture review as a self-contained sub-session

### docs(tooling): make fixture sub-sessions standalone and derive resume state

- Reframed persistence around independent fixture-editing sub-sessions: leaving
  any fixture must fully save that fixture's work, with no cross-fixture
  session draft or end-of-sweep bulk save.
- Clarified that progress/resume should come from fixture-owned review state
  (e.g. a review flag skipping fixtures already human-approved on the current
  commit), noting the manifest currently lacks commit/revision metadata.
- Removed the obsolete session-draft tradeoff row and updated proposals and
  explicit non-goals accordingly.

---

## 2026-12-29 — Clarify durable per-fixture save meaning

### docs(tooling): clarify that saved fixtures survive later navigation or restart

- Reworded the save-boundary non-functional requirement to state precisely
  that leaving a fixture must durably persist its draft work, not merely keep
  it in process memory: continuing to later fixtures, returning to an earlier
  one, or restarting later must preserve every fixture already left.

---

## 2026-12-29 — Clarify issue_review session vs per-issue save model

### docs(tooling): distinguish annotation sessions from per-issue save boundary

- Clarified that an annotation session can span many issues and be long, while
  annotating one issue is short; saves happen when leaving each issue, making
  the whole session resumable.
- Updated success criteria, non-functional requirements, tradeoffs, and the P1
  draft-store proposal so a crash can lose at most the active fixture while
  every already-left fixture is saved.

---

## 2026-12-29 — Align issue_review design with reviewer workflow expectations

### docs(tooling): record mouse-first annotation and save-on-navigation expectations

- Recorded that region marking is mouse-first by design (no keyboard region
  creation fallback required) and that crash-safe/continuous autosave of the
  current fixture is not required.
- Added the save-on-navigation requirement: moving off a fixture must preserve
  its draft issue note, approval note, and regions instead of discarding them;
  raised a per-fixture draft store to P1 and updated the design tradeoffs and
  complexity risks accordingly.
- Removed the keyboard region-creation and crash-draft-persistence proposals.

---

## 2026-12-29 — Expand issue_review design reference and review tool design

### docs(tooling): expand issue_review design document and design review

- Added audience/roles, success criteria, non-functional requirements, module
  and data-flow architecture, CLI output/error behavior, on-disk schemas, layout
  thresholds/title fields, input/terminal constraints, failure/empty-state
  catalog, and story-to-test traceability.
- Added design decisions and tradeoffs plus a prioritized proposal table for
  improving the tool: keyboard region creation, safer approve-with-unsaved-note
  flow, pending-change review, undo for region edits/discards, archive hash
  integrity validation, effective-region selection, approval history, better
  queue search, draft persistence, and small-terminal modal handling.
- Recorded the known archive-integrity gap and document maintenance conventions
  separating normative current behavior from proposed changes.

---

## 2026-12-29 — Tighten issue_review reference accuracy and clarity

### docs(tooling): review and tighten issue_review reference

- Corrected current-behavior wording and edge cases: note-baseline behavior
  after approval, move-vs-quit dirty guards, last-fixture approve-and-next
  semantics, approval-prompt `Esc`/`Ctrl+S` submodes, and the approval
  transaction's render/duplicate-manifest steps.
- Removed duplicated region/warning prose, added a table of contents, clarified
  overlay/label visibility, notification precedence, and region validation
  requirements, and expanded the verification map.

---

## 2026-12-29 — Rename issue_review reference to match its purpose

### docs(tooling): rename ISSUE_REVIEW_PLAN to ISSUE_REVIEW

- The combined document describes the tool's current UI, workflows, state
  model, and user stories rather than a future plan, so renamed
  `docs/ISSUE_REVIEW_PLAN.md` to `docs/ISSUE_REVIEW.md`.
- Updated the README and `issue_review` module reference; earlier changelog
  entries keep the historical filename.

---

## 2026-12-29 — Combine issue_review docs into one reference

### docs(tooling): merge issue_review UI and user stories into the plan

- Combined `docs/ISSUE_REVIEW_PLAN.md` and `docs/ISSUE_REVIEW_UI.md` into one
  document covering scope, CLI, state/reference/approval model, regions and
  notes, screen anatomy, interaction/key map, dirty guards, approval
  confirmation/transaction, user stories with acceptance criteria, sync
  invariants, UI complexity risks, and verification.
- Removed the separate UI guide and pointed the README and code references at
  `docs/ISSUE_REVIEW_PLAN.md`.

---

## 2026-12-29 — Document issue_review UI, workflows, and user stories

### docs(tooling): add issue_review UI, workflow, and user-story guide

- Added `docs/ISSUE_REVIEW_UI.md` covering the screen anatomy, reference and
  approval state model, note surfaces, focus/modal/key map, dirty guards, user
  stories with acceptance criteria, sync invariants, UI complexity risks, and
  the verification map.
- Linked the new guide from `docs/ISSUE_REVIEW_PLAN.md` and the README
  `issue_review` section.

---

## 2026-12-29 — Keep issue_review regions and notes in sync

### tooling: keep issue_review regions and notes in sync

- List draft golden regions (status, bounds, note, linked issue) in the
  document pane and refresh it on every region change, so region notes are no
  longer hidden until a region is selected and stale warnings cannot survive
  discarding edits in inactive queue views.
- Restore the selected region when navigating back to a fixture, clamp document
  scroll whenever its content is rebuilt, and label the three note surfaces
  distinctly (issue note/append, approval note, draft region note).
- Only warn about discarding an unsaved issue note when approve & next will
  actually advance to another fixture; show the correct approval-note editing
  controls.
- Treat unchanged re-approvals as a manifest no-op across different dates as
  well as same-day repeats.
- Regression tests for selection restore, inactive-view document refresh,
  scroll clamping, region-note rendering, and cross-day re-approval were shown
  to fail on the parent revision.

---

## 2026-12-29 — Fix issue_review golden workflow, regions, and controls

### tooling: fix golden approval data loss and issue_review UI/controls

- Preload the latest approval note into the `Ctrl+G` prompt and make identical
  re-approvals a manifest no-op, so re-confirming an unchanged golden no longer
  appends duplicate approval entries or blanks its existing note. Failed
  approvals keep the prompt and note open for retry.
- Approve & next on the last fixture now stays without discarding an unsaved
  note; approve/next still warns and clears only when actually advancing.
- Resolve linked-issue warnings against the issues root for solved fixtures
  (instead of `issues/solved/`), refresh the document pane after region edits
  and discards, and clamp document scrolling to the available lines.
- Make golden overlay tinting, clicking, and diff classification share the
  documented `ignore` > `bad` > `good` precedence; include golden regions in
  the crop focus; keep stacked pane labels visible above separators and clip
  labels to their panes.
- Treat solved fixtures as golden-capable even when opened through a numeric
  target, let clicking the image focus it in open review, show `PgUp/Dn:doc`
  and `Ctrl+R` in the relevant controls rows, and let `Ctrl+C`/`Ctrl+P` cancel
  approval-note and queue-search submodes.
- Guard quitting against dirty edits hidden in other queue sessions, key saved
  reviewed state by fixture identity rather than queue index, show primary
  reference diffs and note-dirty markers in the queue, clamp modal/editor
  drawing to tiny terminals, and avoid indexing empty frame buffers.
- Added unit and PTY coverage for each fix; the new PTY last-fixture note test
  and the pre-fix behavioral tests were verified to fail on the parent revision.

---

## 2026-12-29 — Keep saved issue_review notes visible

### tooling: refresh and scroll document pane after saving a note

- Ctrl+S now refreshes the issue document pane and scrolls to the bottom after
  appending a note, so the saved text is visible immediately instead of the
  editor clearing against a stale document view.
- A non-empty note is no longer cleared when saving is skipped (empty note or
  missing issue.md).

---

## 2026-12-29 — Unify issue review approval state, regions, and queue controls

### tooling: canonical approval/reference model, transactional approval, and queue navigation

- Replaced overlapping issue_review reference flags with a canonical model:
  primary/alternate reference kinds, explicit approval states (including invalid
  archived copies), derived diff breakdowns, and refreshed document state.
- Moved golden-region classification into `snapshot::debug` so `verify-issues`
  and the review UI share gating (`ignore` > `bad` > `good`), diff breakdowns,
  and region validation; invalid regions are rejected before approval.
- Approval now uses one transactional render-once path (archive copy → manifest
  → screen.txt with rollback) shared by CLI and TUI, writes `screen.txt` only
  on approval, and refreshes all derived state after success.
- Reworked commands: `Ctrl+S` saves notes and stays; `Ctrl+N`/`Ctrl+B` move
  next/previous with dirty guards and session restore; `Ctrl+G` opens an
  approval prompt (approve & next, approve & stay, optional approval note);
  `Ctrl+O` opens a filterable/jumpable queue overlay; queue position and
  reviewed state persist with `--fresh` opt-out.
- Added region metadata editing (note + optional issue link), selection
  cycling, status-marked numbered labels, selected outline, persistent region
  warnings, classified diff styling, and a visible region legend.
- Updated usage/README/ISSUE_REVIEW_PLAN and added unit + pty coverage for
  approval states, missing archives, reference labels, region metadata, dirty
  guards, queue filters, save-stay, approve-stay, and previous-fixture restore.

---

## 2026-12-29 — Fix issue_review editor focus, region labels, and drag preview

### tooling: reuse region styles, number regions, and preview live drags

- Issue review now shares region tint/label constants with the in-game report
  overlay via `review_ui`; regions show their 1-based numbers on the image and
  the selected region uses the same highlight styling as the report overlay.
- Live mouse drags draw a cyan preview and the new region number even when
  committed overlays are toggled off, instead of waiting for release.
- Clicking the note editor focuses it and places the cursor, and image focus no
  longer routes typing/Backspace to region deletion accidentally; the editor
  border now reflects focus.
- Added unit coverage for region labels, drag preview, and editor typing/
  Backspace, plus pty integration tests for golden note editing and mouse-drag
  region creation/persistence (the typing test fails on the pre-fix revision).

---

## 2026-12-29 — Auto-advance after approval and clarify Ctrl labels

### tooling: advance after golden approval and spell out Ctrl shortcuts

- Successful Ctrl+G approval in golden review now advances directly to the next
  fixture (staying on the last one), instead of requiring Ctrl+S to move on.
- Replaced `^X` control notation in the issue_review UI labels/help with
  explicit `Ctrl+X` and updated usage text.

---

## 2026-12-29 — Fix issue_review pane bounds panic

### tooling: use cropped pane dimensions and guard pane glyph lookup

- Fixed an index-out-of-bounds panic when the frame crop is smaller than the
  requested layout pane: pane drawing now uses the actual cropped width/height
  and bounds-checks glyph access.
- Added a regression test for oversized pane dimensions.

---

## 2026-12-29 — Separate controls help and notification rows in issue_review

### tooling: dedicated contextual controls row and notification/selection row

- Moved issue_review help keys to a dedicated always-visible bottom row whose
  contents depend on mode and focus; the row above is reserved for color-coded
  notifications or selected-region details.
- Added persistent focus display in the title, focus-aware editor labels, and
  mouse-click focus switching onto the image pane.
- Notifications now clear on unrelated input, use info/success/warning/error
  styling, and no longer overwrite the controls legend.
- Adjusted Ctrl+R to toggle between approved reference and candidate when they
  differ; updated docs.

---

## 2026-12-29 — Refine golden review views, overlays, and status

### tooling: default golden reference, collapse matching views, overlay regions

- Golden review now uses the latest approved copy as its reference (falling
  back to a labeled unapproved candidate), with candidate shown only when it
  differs from both reference and current.
- Matching current/reference views collapse into one pane; differing renders
  show reference + current + `diff vs <reference> (N)`.
- Replaced the dedicated marked duplicate pane with an in-place region/flag
  overlay toggle (`m`), highlighting the selected region and making ignore
  regions visible.
- Added persistent title status for reference source, diff count, candidate
  delta, approval state, region counts, overlay state, and dirty edits, plus
  dirty guards on advance/quit and selected-region detail in the footer.
- Updated README and ISSUE_REVIEW_PLAN; workspace tests pass.

---

## 2026-12-29 — Ignore invisible transparent-bg flag in review diffs

### tooling: compare visible glyph fields in issue_review diffs

- Screen-buffer glyphs can carry `bg_transparent` while parsed saved
  `screen.txt` glyphs cannot; issue_review now compares character, fg, and bg
  colors only for matches/diff counts and diff-pane highlighting, avoiding
  false diffs on visually identical renders (e.g. 0004).

---

## 2026-12-29 — Enable mouse reporting in issue_review

### tooling: wrap issue_review terminal output in MouseTerminal

- `issue_review` now enters/exits terminal mouse-reporting mode via
  `termion::input::MouseTerminal`, matching the game TUI so tmux no longer
  intercepts drags as copy-mode selection and region drags reach the app.

---

## 2026-12-29 — Add diff pane and pane borders to issue review

### tooling: show diff pane when renders differ and add view separators

- When the active reference differs from the current render, `issue_review`
  adds a fourth `diff (N)` pane highlighting changed characters in red/magenta.
- Added vertical/horizontal separator borders between side-by-side or stacked
  panes so views remain visually distinct.

---

## 2026-12-29 — Interactive golden review UI with region approvals

### tooling: add interactive golden region marking and region-aware approval

- Replaced the non-interactive `issue_review goldens` pager with the review TUI
  over solved goldens; shows human `issue.md` and LLM `analysis.md` labeled in
  the document pane.
- Added mouse-drag screen-square region creation in the current image pane,
  Tab focus switching to the image, `g`/`b`/`i` status marking, `x` removal,
  region tint overlays, and a selected-region status line.
- `Ctrl+G` now confirms and atomically blesses the current render and records
  a region-aware human approval using the current bad/ignore regions; first
  press summarizes changed cells and region counts.
- Added region-aware verification tests and updated README /
  `docs/ISSUE_REVIEW_PLAN.md`; workspace tests and all 47 fixtures pass.

---

## 2026-12-29 — Split human/LLM issue notes and add region-scoped golden approvals

### docs(tooling): split issue files and support golden approval regions

- Migrated all issue captures to human-only `issue.md` (Description,
  Flagged regions, Appended notes) and LLM-only `analysis.md` (hypotheses,
  root causes, investigations, resolutions, re-bless notes); `issue_review`
  displays both clearly labeled in the document pane.
- Added `GoldenRegion` entries (`good`/`bad`/`ignore`, bounds, note, optional
  linked issue/reason) to snapshot approval records, serialized under
  `approval.json`.
- `verify-issues` now compares approved goldens against the archived approved
  copy and gates only differences outside `bad`/`ignore` regions; bad-region
  diffs are reported as known-bad and ignore-region diffs are excluded.
- Added `snapshot-tool approve --regions <json>` and
  `approve_snapshot_with_regions` / `record_snapshot_approval_with_regions`
  APIs for region-aware approval.
- Interactive region-marking UI and fixture recovery triage remain follow-up
  work.

---

## 2026-12-28 — Implement portal elevations, traversal height delta, and presented FOV masks

### game: add portal face elevations and presented portal visibility

- Added absolute `entrance_elevation` / `exit_elevation` to directional portals,
  resolving defaults from local supporting floor at placement, applying optional
  map-op `entrance_z` / `exit_z`, and serializing/loading them in snapshots
  (older snapshots derive missing elevations from terrain).
- Portal traversal now carries the height delta from crossed portals and
  validates the transformed arrival altitude against local supporting floor;
  mismatched or void exits are rejected normally.
- Added per-frame presentation metadata (`frame_screen_offset`, `frame_ground`
  via effective altitude minus screen offset, and `ViewFrame.screen_offset`)
  propagated through recursive FOV results, diagnostics, and starfield.
- Added presented visibility lookup keyed by map cell shifted by each frame’s
  screen offset; terrain tops/walls, supplemental walls, portal-void background,
  and starfield now query presented ownership so portal terrain and aperture
  masks move together.
- Updated regression expectations for the new ramp/presentation model, added
  portal height-delta and screen-offset tests, and re-blessed solved portal
  fixtures 0035, 0044, and 0058. Workspace tests and all 47 issue fixtures pass.

---

## 2026-12-28 — Model ramps as pass-through voxels above supporting floor

### game: make ramps non-solid voxels painted on supporting floor

- Ramps are now a pass-through voxel volume whose bottom face renders as a
  floor glyph on the required solid floor directly beneath it; placing a ramp
  removes a previously solid voxel in that volume and asserts support below.
- Removed ramp surface-altitude special cases from player altitude, walls,
  rims, and the renderer: `surface_at` now naturally reports the supporting
  floor altitude for ramp squares.
- Kept the local movement rule: being on a ramp allows stepping up one block to
  an adjacent surface.
- Updated ramp map-op expectations and the giant-staircase layout test; all
  workspace tests pass and 20 affected solved fixtures were re-blessed.

---

## 2026-12-28 — Document ramp voxels and portal elevation model

### docs: add ramp voxel and portal elevation rules to FOV guide

- Documented ramps as non-solid pass-through voxels above supporting floor,
  rendered as a single bottom-face floor glyph, with local one-block step-up
  movement.
- Added a portal elevation/traversal section: explicit/default face elevation,
  portal pose transform with height delta, portal-agnostic local step rules,
  local support deciding traversability, view-only void exits, frame camera
  altitude and aperture projection moving masks/terrain together, and the
  current no-finite-opening-height limitation.

---

## 2026-12-28 — Track portal elevation and edge captures 0064/0065

### docs(issues): add captures 0064 and 0065

- Recorded the staircase portal captures for the still-floating portal
  entrance/edge artifact (`0064`) and the partial portal-edge cut (`0065`).

---

## 2026-12-28 — Revert destination-anchored portal elevation change

### game: revert portal frame destination-ground anchoring

- Reverted `8ddf9e8`: anchoring portal frames to absolute destination ground
  aligned terrain with unshifted map cells but ignored the portal aperture's
  own vertical screen offset (viewer altitude minus entrance ground), leaving
  portal images floating above ground (`0064`) and edge masks mismatched
  (`0065`).
- Restored the previous relative portal altitude accumulation until the
  aperture mask/ownership shift is implemented consistently with destination
  terrain projection.

---

## 2026-12-28 — Share ramp floor rules across renderer passes

### game: centralize ramp surface altitude and wall exposure checks

- Extracted `rendered_surface_altitude` and `wall_face_is_exposed` helpers so
  both the base terrain wall pass and the supplemental portal wall pass use
  the same ramp-floor rule, and drop-off rims use the shared rendered altitude.
- Keeps the rotated giant-staircase fixes consistent for portal/mixed-frame
  walls and adjacent ramp bands.

---

## 2026-12-28 — Fix rotated staircase ramp rim and step-front gap

### game: treat ramp lower floor as the rendered surface for walls and rims

- Rendered the camera-facing wall of a regular column above an adjacent ramp
  floor instead of treating the ramp's solid top voxel as a full-height
  neighbor; this fills the black step-front row when up-stairs is up-screen.
- Compared drop-off rims against a ramp neighbor's lower rendered altitude, so
  the far step edge keeps its highlight when down-stairs is up-screen.
- Added regressions
  `giant_staircase_rotated_downstairs_up_keeps_step_rim` and
  `giant_staircase_rotated_upstairs_up_renders_step_front_not_black`, both
  verified to fail pre-fix.
- Workspace tests and all 47 issue fixtures pass.

---

## 2026-12-28 — Derive gameplay legend hotkeys from input bindings

### game: generate legend hotkeys from input constants

- Centralized action hotkey characters as constants in `inputmap.rs` and used
  them for both input dispatch and `legend_control_hints()`, which now feeds
  the HUD gameplay legend.
- Added the top-down/shadows toggle line (`v flat, o shadows`) to the legend
  automatically from those constants and a test that the legends match the
  binding constants.
- Re-blessed the 27 HUD-bearing solved fixtures whose legend box changed.

---

## 2026-12-28 — Add top-down view and FOV shadow toggles

### game: add live top-down view and FOV shadow toggles

- Added a `top_down_view` render mode that uses the flat FOV composite to
  present visible columns at their map positions with no altitude shift or
  camera-facing sides.
- Added `fov_shadows_enabled` to the game FOV path; disabling it passes empty
  blocker sets in root and portal frames so solid columns no longer cast
  vision shadows, and invalidates the cached FOV.
- Bound `v` to top-down view and `o` to FOV shadows in the live input map; added
  `top_down_view`/`fov_shadows` to headless `set_render_toggles` and
  `snapshot_tool render --top-down` / `--no-shadows`.
- Added unit/headless tests and documented the keys/toggles in README and
  `docs/HEADLESS_API.md`.

---

## 2026-12-28 — Make FOV guide self-contained and rule-focused

### docs: remove failure examples and glossary from FOV guide

- Dropped the common-failures table and glossary from
  `docs/FOV_PRESENTATION_GUIDE.md`.
- Defined direct/portal views and projection inline so the guide reads without
  lookup terms, leaving only the conceptual model and visibility rules.

---

## 2026-12-28 — Simplify FOV guide to the conceptual visibility model

### docs: trim FOV guide to conceptual visibility rules

- Removed diagrams, the staircase worked example, and terminal
  character/glyph breakdown from `docs/FOV_PRESENTATION_GUIDE.md`.
- Kept the guide focused on character visibility vs. screen presentation,
  partial/shared visibility, ownership/occlusion rules, failure shapes, and a
  compact glossary; noted that partial-glyph color/animation fidelity belongs
  to rendering representation docs.
- Shortened the guide to roughly 120 lines.

---

## 2026-12-28 — Add illustrative diagrams to FOV guide

### docs: add text diagrams to the FOV presentation guide

- Added plain-text schematics for character FOV versus oblique screen
  presentation, split direct/portal screen squares, the staircase/portal
  worked example's P/W/M cell ownership grid, and missing-versus-extra-side
  failure shapes.
- Kept diagrams monochrome with legends so they stay readable in plain
  editors, terminals, and diffs without raw ANSI escape codes.

---

## 2026-12-28 — Remove redundant line-of-sight technical reference

### docs: remove LINE_OF_SIGHT.md and point rendering docs to the guide

- Deleted `docs/LINE_OF_SIGHT.md`; its conceptual material lives in
  `docs/FOV_PRESENTATION_GUIDE.md`, pipeline status in `docs/RENDERING.md`, and
  remaining implementation work in `docs/OCCLUSION_MODEL_PLAN.md`.
- Updated the `RENDERING.md` link to point to the conceptual guide and occlusion
  plan.

---

## 2026-12-28 — Refine conceptual FOV guide

### docs: add staircase example and clarify intended-model framing in FOV guide

- Added a plain-language worked example of a staircase beside a portal showing
  source-column visibility, projected wall faces, portal ownership, and split
  edge squares.
- Clarified that the guide describes intended behavior and pointed to
  `RENDERING.md` for current pipeline mechanics and `OCCLUSION_MODEL_PLAN.md`
  for active raised-geometry work.

---

## 2026-12-28 — Add conceptual FOV and presentation guide

### docs: add conceptual guide to field of view and screen presentation

- Added `docs/FOV_PRESENTATION_GUIDE.md` explaining character visibility versus
  the oblique screen camera, world objects, split screen squares, ownership and
  occlusion rules, open-issue failure shapes, a debugging checklist, and a
  glossary in plain language.
- Linked the guide from `docs/LINE_OF_SIGHT.md` and `docs/RENDERING.md`.

---

## 2026-12-28 — Fix same-frame pillar wall shadow and add edge-case map

### game: clip same-frame walls to the occluded half of partial tops

- When a wall projects into a partially visible target cell owned by a
  different column in the same frame, clip it to the complement of the target
  top's visible mask rather than repainting the top with a wall-colored shadow
  (0056).
- Added `maps/occlusion-edge-cases.json` reproducing the pillar self-shadow
  configuration and regression
  `occlusion_edge_cases_map_pillar_wall_does_not_cover_visible_floor_half`
  (verified to fail pre-fix); re-blessed affected solved fixtures.
- Workspace tests and all 47 issue fixtures pass; remaining cross-frame wall
  occlusion cases stay tracked in docs/OCCLUSION_MODEL_PLAN.md.

---

## 2026-12-28 — Document raised-geometry occlusion model plan

### docs: add occlusion model plan for remaining cube/pillar issues

- Documented the shared decision missing from the raised forward pass, the
  four cases that must be distinguished (dropped wall, wall over void same-frame
  wall-over-top, residual complementary tops), proposed projected-coverage
  ownership rules, and the regression/verification matrix for
  0022/0024/0027/0029/0056.

---

## 2026-12-27 — Archive 0060/0061 and track 0060 tint-leak follow-up

### docs(issues): archive 0060/0061 and add 0063 follow-up capture

- Committed new captures 0059–0062 and the human notes on 0020/0029/0060/0061.
- Archived 0060 and 0061 after review confirmed their flagged regions fixed,
  saving original captures as screen.pre-fix.txt and blessing current renders.
- Filed issue 0063 for the residual 0060 portal bottom-edge tint leak using a
  fresh current render of the 0060 state.

---

## 2026-12-27 — Improve headless debug tooling discoverability

### docs: make snapshot-tool and headless protocol discoverable

- Added successful `snapshot-tool --help`/`-h`/`help`, listing the current
  command set, headless JSON protocol commands, a copy-pasteable `serve`
  example, and a pointer to `docs/HEADLESS_API.md`.
- Linked `docs/HEADLESS_API.md` and a serve/query example from `README.md` and
  `AGENTS.md`; updated the stale README command list and added a discoverability
  section to `docs/HEADLESS_API.md`.

---

## 2026-12-27 — Make issue-review the golden review front end

### tooling: add issue-review goldens pager, approval status, approved pane, and re-bless

- Added `issue-review goldens [--issues-dir DIR]` to page every solved golden
  with current-render match status, approval state, current render when it
  differs, and the last human-approved copy when different; moved the shared
  pager helper into `snapshot::debug::page_text` and kept
  `snapshot-tool review-golden` as a compatible entry point.
- Interactive issue-review now reports OPEN/SOLVED, render-vs-golden, and
  human approval state in the title and document pane; Ctrl+R toggles the
  last-approved reference pane when it differs.
- Ctrl+G re-blesses a solved golden's current render into screen.txt with a
  double-press confirmation; open issue captures are refused. Added unit tests
  for approval state, key arming/toggling, and updated docs.

---

## 2026-12-27 — Composite complementary partial terrain tops

### game: preserve both colors when complementary partial tops overlap

- Partial raised tops now composite per character half over the existing cell:
  foreground angled shapes keep the new layer's color while taking the existing
  visible fg/bg color as background, and foreground-less halves preserve any
  existing visible glyph instead of painting black. This prevents a later
  complementary direct/portal top layer from overwriting the earlier layer
  with a black half (0020/0029 class A/0060/0061).
- Added `mixed_terrain_top_layers_composite_both_colors`, verified to fail
  pre-fix, and re-blessed the 29 solved fixtures whose partial-top colors now
  retain both layers. Workspace tests and all 45 issue fixtures pass.

---

## 2026-12-27 — Add issue_review help and multi-target support

### tooling: add issue_review --help, multiple targets, and solved number lookup

- `issue-review` now supports `--help`/`-h`, accepts multiple positional
  `<NNNN|path>` targets in order, and resolves numeric targets without leading
  zeros to open issues first then `issues/solved/`; explicit solved paths are
  reviewable too.
- Updated `docs/ISSUE_REVIEW_PLAN.md` and added a resolution unit test.

---

## 2026-12-27 — Archive human-confirmed solved golden review candidates

### docs(issues): move 0030, 0044, 0054 into issues/solved

- Archived 0030, 0044, and 0054 after human review confirmed their primary
  issues are fixed; saved original captures as screen.pre-fix.txt and
  re-blessed screen.txt from the current render.
- Left 0053 open after review said the issue remains.
- verify-issues now covers 45 fixtures, all passing.

---

## 2026-12-27 — Archive confirmed solved giant-staircase and pillar issues

### docs(issues): move confirmed solved captures into issues/solved

- Moved 0031–0038, 0039 (expected occlusion), 0040–0043, 0045–0052 into
  `issues/solved/`; saved each original capture as `screen.pre-fix.txt`,
  re-blessed `screen.txt` from the current render, and added resolution notes.
- These newly archived goldens remain unapproved in the human approval tracker;
  0044, 0030, 0053, 0054 and the newer captures stay open pending verification.
- `verify-issues` now covers 42 fixtures, all passing.

---

## 2026-12-27 — Remove unclear leftover-portal golden

### docs: remove leftover-portal-rendering-artifact-after-jump fixture

- Deleted `issues/solved/leftover-portal-rendering-artifact-after-jump/`; its
  correctness was unclear during golden review, so it is not useful as a
  reference fixture.

---

## 2026-12-27 — Record human golden review approvals

### game: record human golden review approvals and re-bless preferred renders

- Re-blessed 0026, black-block-deep-in-portal, and player-border-rotation to
  their current renders after human review preferred them over the stale saved
  goldens.
- Recorded human approvals (with review notes) for 0003, 0004, 0005, 0006,
  0026, black-block-deep-in-portal, player-border-rotation, and
  touching-floating-square-background; archived each approved screen copy.
- Left 0007–0025, 0057, 0058 unapproved after review noted portal spikes,
  blackness, and invisible cube sides, and left leftover-portal-rendering-
  artifact-after-jump unapproved pending clarification.

---

## 2026-12-27 — Crop blank margins in review-golden views

### game: crop blank margins in review-golden pager output

- Added `cropped_screen_text`, which trims invisible space-on-black margins
  from ANSI screen streams while preserving glyphs and colors.
- Applied it to saved, current, and approved views in `review-golden` so
  captures from oversized terminals fit the pager; stored goldens and
  render comparisons are unchanged.
- Added a unit test for margin trimming.

---

## 2026-12-27 — Broaden golden review to all solved fixtures

### game: show all solved goldens and current-render status in review-golden

- `review-golden` now pages every solved golden (numbered and named), labels
  each fixture, compares the current render against its saved `screen.txt`,
  and prints the current render section when they differ; approved-copy
  sections still appear only when the saved golden differs from the last
  human approval.
- Dropped the gitignored root `snapshot/` from the golden/approval workflow and
  updated verification docs to use `verify-issues` plus `review-golden`.
- Added a unit test covering match/mismatch status and changed-approval output.

---

## 2026-12-27 — Add review-golden pager

### game: add snapshot-tool review-golden pager

- Added `snapshot-tool review-golden`, which collects every numbered solved
  golden's current `screen.txt` and appends its last human-approved snapshot
  when that differs, then pages the combined text through `less -R` on a
  terminal (plain stdout when piped).
- Documented it in the approval workflow notes and added a unit test covering
  changed-only approved copies and issue headers.

---

## 2026-12-27 — Remove applied proposal patch sets

### docs: remove applied proposal patch sets

- Deleted `proposals/` now that all three exported series are in the codebase.
  Verified earlier that `from-ee60a` (34 patches) is fully present—reverse-applying
  the series to the seed succeeds cleanly—and the other two sets are suffixes
  (patches 28–34 and 30–34) of the same work.

---

## 2026-12-27 — Add raised-terrain top coverage tests

### game: guard raised tops against degenerate masks and assert coverage

- Added `raised_terrain_tops_with_visible_targets_never_fall_through_to_black`,
  a projected-top coverage invariant across giant-staircase positions; verified
  it fails against the pre-0058 revision. Strengthened the mixed-cell
  regression to assert both terrain material and portal tint survive.
- Ignored degenerate partial masks that cover no visible characters in top
  drawing and portal-void tinting, so empty complements neither paint invisible
  glyphs nor block the background pass with a false painted-frame record.
- Re-blessed affected portal-edge fixtures; workspace tests, snapshot diff, and
  all 21 issue fixtures pass.

---

## 2026-12-27 — Track human approvals of golden snapshots

### game: track human approvals of golden snapshots and archive approved copies

- Added `snapshot-tool approve <dir> [--reviewer NAME] [--note TEXT]`, which
  checks that `screen.txt` matches the current render, archives the approved
  bytes under `<dir>/approved/screen-<hash>.txt`, and appends reviewer/date/note
  metadata to `<dir>/approval.json`.
- `snapshot-tool approvals [<dir>...]` lists human-approved fixtures and flags
  ones changed since approval; `bless` warns when overwriting an approved
  fixture while retaining the archived approved copy for comparison.
- Documented the occasional-review workflow in `AGENTS.md`; new fixtures still
  bless without approval friction.

---

## 2026-12-27 — Keep both terrain layers in mixed portal cells

### game: paint every visibility layer's raised top in mixed portal cells

- Changed `load_screen_buffer_from_terrain` to iterate every visibility layer
  per relative cell instead of only the resolved layer, matched shifted tops
  via `matching_target_visibility` clipped to the target owning mask, and
  built each top from its own column drawable. Fixes missing direct tops and
  holes in mixed portal-edge cells (issue 0058).
- Recorded which view frames painted each partially covered screen cell so
  portal-void background can composite the complementary half over partial
  terrain without overwriting the resolved frame's own terrain.
- Added `raised_mixed_portal_cells_keep_both_terrain_layers` (verified to fail
  pre-fix), saved the 0058 pre-fix render, and re-blessed the affected solved
  portal-edge fixtures. Workspace tests, snapshot diff, and all issue fixtures
  pass; refined the 0057 background rule to be frame/paint aware.

---

## 2026-12-27 — Fill void background above shifted raised-terrain tops

### game: fill void background above vertically shifted raised terrain

- Kept the flat-path world-occupancy guard but skipped it for
  `draw_portal_void_background` and `Starfield::draw` when the raised terrain
  forward pass is active, trusting the foreground `drawn` set instead. Column
  tops shifted down by altitude offset no longer leave black sky cells above
  them (issue 0057).
- Added `raised_portal_view_gaps_above_shifted_tops_get_void_background`,
  verified to fail pre-fix, saved the pre-fix render and re-blessed the 0057
  fixture.
- Updated the rendering and line-of-sight notes; workspace tests, snapshot
  diff, and all 19 previous issue fixtures pass.

---

## 2026-12-27 — Centralize per-cell visibility plans

### game: centralize per-cell visibility ownership plans

- Added `CellVisibilityPlan`, the ordered bottom-to-top visibility layers for
  one relative square, with `resolved()` and frame-matched lookup. Flattened
  visibilities are sorted once at index build time instead of re-sorting on
  every query.
- Routed `resolved_visibility`, `matching_target_visibility`,
  `drawable_at_relative_square`, terrain column/wall target ownership, and the
  supplemental pass through `cell_visibility_plan`. Legacy
  `render_portals_with_line_of_sight = false` lookup keeps its own ordering.
- Documented the complementary-half-plane invariant that makes portal depth a
  per-cell layer ordering rather than a cross-cell line-of-sight rule, and
  updated the line-of-sight code map.
- Added `cell_visibility_plan_orders_layers_and_matches_frames`. Verified
  workspace tests, snapshot diff, and all 19 verify-issues fixtures are
  unchanged.

---

## 2026-12-27 — Deduplicate terrain wall painting and screen masks

### game: extract shared terrain wall and mask helpers

- Extracted `terrain_wall_color`, `terrain_wall_glyphs_for_mask`, and
  `screen_oriented_mask` in `graphics.rs`. Base and supplemental wall loops
  share wall color/gradient, clipped glyph construction, and the
  pending-layer application path; `TerrainLayer` no longer stores a duplicate
  `face_glyphs` pair.
- Reused `screen_oriented_mask` in portal-void tinting and the starfield so
  relative-to-screen mask rotation is defined once.
- Behavior-preserving: workspace tests, snapshot diff, and all 19
  verify-issues fixtures pass.

---

## 2026-12-27 — Move portal shadow attribution into the FOV layer

### game: move portal shadow attribution into fov_stuff

- Moved `portal_shadow_blocker` from `graphics.rs` onto
  `FieldOfViewResult`, taking the same `FovBlockerSource` as the FOV and
  matching blockers with `ViewFrame` equality instead of re-scanning terrain
  and duplicating frame-field comparisons.
- `draw_portal_void_background` now accepts a blocker source (Game passes a
  `FrameFovBlockers`) and only paints the returned attribution; Graphics no
  longer owns terrain altitude/blocker-cache logic for shadows.
- Behavior-preserving: workspace tests (including the 0041/0045 shadow
  regressions), snapshot diff, and all 19 verify-issues fixtures pass.

---

## 2026-12-27 — Simplify diagonal portal stepping

### game: clean up corner portal single-step handling

- Split `PortalGeometry::portal_aware_single_step` into orthonormal fast path
  and `diagonal_portal_aware_step`, replacing nested `is_some().unwrap()`
  branches with `Option` matching.
- Extracted the duplicated concave-corner turn calculation into
  `corner_side_step_exit` (shared by the x-side and y-side second-portal
  cases), preserving the coherent convex/concave and mismatched-corner rules.
- Behavior-preserving: workspace tests, snapshot diff, and all 19
  verify-issues fixtures pass.

---

## 2026-12-27 — Shared typed view frames for line of sight and portals

### game: introduce a shared ViewFrame type

- Added `ViewFrame { root, rotation, altitude_offset }` with `from_visibility`,
  `sort_key`, and equality. `PositionedSquareVisibilityInFov::view_frame` and
  `same_view_frame` now use it as the single frame identity.
- Added `FieldOfViewResult::view_frame_depths` / `portal_view_frames` and
  routed graphics terrain/supplemental passes, portal shadow attribution,
  starfield, diagnostics, and headless probes through typed frames instead of
  manually comparing center-square/rotation/altitude fields. The existing
  tuple-returning `view_frames_with_altitude` and `view_frames` stay as
  compatibility wrappers.
- Starfield now matches the exact resolved frame (including altitude), so two
  frames with the same root/rotation but different altitude cannot both paint
  the same cell.
- Behavior-preserving: workspace tests, snapshot diff, and all 19
  verify-issues fixtures pass.

---

## 2026-12-27 — Consolidate line-of-sight and portal helpers

### game: consolidate FOV blockers, frames, and portal tint strength

- Added `VoxelGrid::sight_blockers_above(altitude)` as the single definition of
  a sight-blocking column (solid at the gameplay block layer, not a ramp, top
  above the viewer). Replaced the duplicate computations in
  `Game::fov_blockers`, `FrameFovBlockers`, `portal_shadow_blocker`, and
  `fov_frame_diagnostics`.
- Unified `FieldOfViewResult::view_frames()` to derive from
  `view_frames_with_altitude()` instead of a second recursive traversal, and
  factored the duplicated player-FOV setup behind
  `Game::compute_player_field_of_view`.
- Extracted `portal_tint_strength(depth)` for the repeated `0.1 * depth`
  saturation rule used by flat drawables, terrain walls/tops, portal void
  tinting, shadows, and the starfield.
- Fixed `SquareVisibility::is_about_complementary_to` to return false when
  either side is fully visible (the complement of a full square is empty), and
  removed the unused/misnamed `is_at_least_partially_visible` helper; added a
  regression test.
- Corrected stale doc comments in `Graphics::load_screen_buffer_from_terrain`,
  `FieldOfViewResult::resolved_absolute_square`, `docs/LINE_OF_SIGHT.md`, and
  `docs/RENDERING.md` (raised pass order, portal-void/starfield passes, and the
  per-cell portal-depth ownership caveat).
- Verified workspace tests, snapshot diff, and all 19 verify-issues fixtures.

---

## 2026-12-27 — Preserve partial portal-edge colors and starfield boundaries

### game: preserve partial-layer colors and keep starfield off portal edges

- Clipped partial visibility layers now use the underlying angled glyph's
  foreground color as the new background instead of its black fill. A direct
  wall clipped over a portal wall or portal-void tint therefore shows the
  portal color on the complementary half rather than black (issues 0051/0052).
- The starfield now skips character halves that are only partially covered by
  the cell's visibility mask, so stars no longer overwrite half of an
  angled-block portal boundary glyph and distort the edge line (issue 0050).
  Fully covered halves of split cells still receive stars.
- Added regressions
  `portal_edge_starfield_does_not_break_partial_boundary_glyphs` and
  `clipped_wall_preserves_underlying_portal_color_in_partial_cell` (both shown
  to fail pre-fix).
- Re-blessed solved portal fixtures 0004, 0006–0019, and 0025, whose
  `screen.txt` snapshots had baked in stars overwriting partial boundary
  glyphs; `screen.pre-fix.txt` files are unchanged.
- Updated `docs/LINE_OF_SIGHT.md`.
- Verified workspace tests, snapshot diff, and all 19 verify-issues fixtures.

---

## 2026-12-27 — Ramps as floor tiles and portal shadow tint attribution

### game: simplify ramps to floor tiles and inherit blocker portal tint in shadows

- Ramps are now floor tiles at their lower altitude: player altitude derives
  from `ramp_z` (removing per-player `ramp_altitude` state), ramp tops project
  at that floor altitude from both above and below, and the half-character
  ramp side wall experiment is removed. This fixes the black gap (`0046`), the
  upper-vs-player level mismatch (`0047`), and the colliding/holey ramp band
  when standing on a ramp (`0048`), while keeping staircase side walls visible
  (`0044` region 2).
- Gameplay: standing on a ramp allows stepping up one vertical step onto an
  adjacent block; normal terrain still refuses upward steps (`0049`). Updated
  ramp movement/rendering tests and snapshot round-trip expectations.
- Portal shadows now attribute unseen cells to the first sight blocker along a
  portal frame ray; when that blocker is visible at portal depth > 0 in the
  frame, the shadow inherits the portal-depth background tint (`0045`, also
  covering `0041`). Trace records `shadowed_by(x,y) portal_depth=N`.
- Added regressions `ramp_issues_0046_0047_0048_project_at_floor_level_without_black_holes`,
  `stepping_onto_ramp_then_back_up_succeeds`, and
  `portal_shadow_inherits_tinted_blocker_depth` (all shown to fail pre-fix).
- Updated `docs/LINE_OF_SIGHT.md`.
- Verified workspace tests, snapshot diff, and all 19 verify-issues fixtures.

---

## 2026-12-27 — Sloped ramp sides and occlusion diagnostics

### game: render sloped ramp side faces and document expected occlusions

- Ramp columns no longer skip all camera-facing walls when viewed from below:
  lower solid voxels render full wall faces, and the ramp's top voxel layer
  renders only the half-square on its higher side so the side reads as a slope
  rather than a regular block or a missing hole (issue 0044 region 2). The
  player's own lower-level ramp still suppresses its block-like side.
- Updated `ramp_viewed_from_below_has_no_camera_facing_wall` to
  `ramp_viewed_from_below_has_sloped_side_not_regular_block`, and added
  regression `ramp_staircase_side_shows_sloped_top_half_and_lower_walls`
  (shown to fail pre-fix).
- Documented expected occlusion behavior with tests: issue 0039's tall pillar
  is fully hidden behind the middle pillar, and issue 0041's bottom-step portal
  region is legitimately blocked by the higher step at its frame altitude.
  Issue 0044 region 3's angled tops are faithful partial-visibility glyphs.
- Updated `docs/LINE_OF_SIGHT.md`.
- Verified workspace tests, snapshot diff, and all 19 verify-issues fixtures.

---

## 2026-12-27 — Clip partial portal void and wall layers to visibility masks

### game: clip partial portal void backgrounds and walls to target masks

- Added shared `composite_visibility_clipped_glyphs`: fully covered character
  halves take the layer fill; partial halves keep the existing background and
  draw the angled-block edge in the layer color.
- Portal-void backgrounds now clip to the resolved visibility mask instead of
  tinting whole partial cells (issue 0042).
- Base walls now clip to the target cell's owning visibility mask. Partial base
  walls composite immediately in painter order and are tracked as partial base
  walls so a complementary direct/portal frame can fill the other side without
  portal tint leaking across the line (issue 0043).
- Added regressions `partial_portal_void_background_uses_angled_edge` and
  `partial_wall_is_clipped_to_portal_mask_without_tinting_direct_side` (both
  shown to fail pre-fix).
- Re-blessed portal fixtures 0004–0019 and 0025 for the intentional angled
  partial-edge rendering; updated `docs/LINE_OF_SIGHT.md`.
- Verified workspace tests, snapshot diff, and all 19 verify-issues fixtures.

---

## 2026-12-27 — Dim centered player arrow behind foreground geometry

### game: dim player arrow when occluded by foreground

- Track the last non-player world layer painted into the screen-center cell;
  when foreground geometry (e.g. a pillar side) covers the player, draw the
  centered arrow blended 55% toward that foreground color instead of bright
  player blue. Trace records `occluded_by_fg` detail (issue 0036).
- Added regression `player_arrow_dims_and_tints_when_a_pillar_occludes_it`
  (shown to fail pre-fix).
- Verified workspace tests, snapshot diff, and all 19 verify-issues fixtures.

---

## 2026-12-27 — Fix pillar top faces inheriting source partial glyphs

### game: use full target top face for shifted raised columns

- When a raised column top projects into a fully visible target cell, render
  its own drawable from the absolute column instead of inheriting the source
  cell's partial visibility glyph. This fixes the black/angled bits on pillar
  tops (issues 0037/0038/0040) while retaining layered partial portal-edge
  drawables for solved 0017/0018/0019 fixtures.
- Added regression `shifted_pillar_tops_use_full_target_cell_not_partial_source_glyph`
  (shown to fail pre-fix).
- Verified workspace tests, snapshot diff, and all 19 verify-issues fixtures.

---

## 2026-12-27 — Replay, scripts, overlay trace, and FOV probes

### game: add replay scripts, overlay trace, and per-cell FOV probing

- Added snapshot `input_history.json` parsing and `load_snapshot_replay` to
  replay a live capture on a fresh map in a headless session; added protocol
  `replay`, `capture`, `expect_cell`, and `script` operations.
- Extended `FrameTrace` with overlay events for starfield, floating-entity
  altitude overlay, centered player arrow, and screen-space UI layer; added
  `trace_frame { region }` protocol query and `snapshot_tool trace-frame`.
- Added `fov_probe_cell` reporting per-view-frame why a cell has no visibility
  (radius, blocker on ray, target blocker, or arc/other occlusion).
- Improved `snapshot_tool explain --layers` to print readable before/after
  glyphs/colors; added `scripts/diff-revs.sh --layers` trace diffs.
- Updated `docs/HEADLESS_API.md` and added headless tests.

---

## 2026-12-27 — Separate live play from headless debugging

### game: remove live terminal debug socket

- Removed `--debug-socket`, the terminal-loop live request listener/handler,
  and live pause/step/input control from normal gameplay. Live play now only
  plays and captures snapshots; debugging runs in separate `--headless` or
  `snapshot_tool` sessions from those captures/maps.
- Removed the live-only helper tests while keeping headless protocol, trace,
  and socket-server tests.
- Updated `docs/HEADLESS_API.md` to document the snapshot/replay boundary.

---

## 2026-12-27 — Structured render diffs and cross-revision scripts

### game: add structured render diffs and cross-revision comparison scripts

- Added `snapshot_tool render-diff-json <dir> [ref]` and
  `snapshot_tool diff-files-json <a> <b>` returning JSON changed-cell details
  (char/fg/bg counts, coordinates, expected/actual glyphs).
- Added `scripts/render-at-rev.sh <rev> <snapshot-tool args...>` (cached
  worktree/build target per revision) and `scripts/diff-revs.sh <revA> <revB>
  <snapshot-dir>` for cross-revision rendering and structured diffs.
- Documented the commands in `docs/HEADLESS_API.md`.

---

## 2026-12-27 — Debug pass toggles and live pause/step

### game: add debug pass toggles, blocker diagnostics, and live pause/step

- Extended debug render toggles with independent `terrain_tops`,
  `terrain_walls`, `supplemental_walls`, `portal_void_background`, and
  `starfield` switches across `Graphics`, `RenderToggles`, `snapshot_tool
  render`, and the JSON protocol.
- Added `fov_diagnostics` reporting each view frame's altitude offset/altitude
  and blocker columns via `Game::fov_frame_diagnostics`.
- Added live terminal control requests: pause/resume freeze logical time,
  rebase wall time on resume, and `step { ms }` injects a deterministic
  realtime delta before the next frame; `state` reports paused status.
- Added headless tests for diagnostics/toggles; documented live control in
  `docs/HEADLESS_API.md`.
- Verified workspace tests and snapshot fixture checks.

---

## 2026-12-27 — Shared session dispatch and render trace provenance

### game: add render trace provenance and capture-map

- Added opt-in `FrameTrace`/`TraceEvent` render provenance (`render_trace.rs`):
  terrain top/wall/supplemental faces, rejection reasons, pending overlay
  clipping, flat base and portal-void background events, with source square,
  frame, z, mask, detail, and glyphs before/after. Normal draws record nothing.
- Added `explain_cell {"layers": true}` / `trace_cell` protocol queries and
  `snapshot_tool explain --layers` text output.
- Shared query/control dispatch between `HeadlessSession` and the live terminal
  handler; added protocol version field and `capture-map` snapshot creation.
- Expanded `docs/HEADLESS_API.md`; added trace and protocol tests.
- Verified: workspace tests, `snapshot-tool diff snapshot/`, and
  `snapshot-tool verify-issues` all pass.

---

## 2026-12-27 — Headless session and live query protocol

### game: add headless session and JSON query protocol

- Added `game::headless::HeadlessSession`, a deterministic headless host owning
  `Game`, input map, logical clock, and frame counter, with render/step/input
  methods and structured query APIs (`state`, `explain_cell`, `screen_explain`,
  `fov_trace`, `invariants`).
- Added a newline-delimited JSON protocol over stdio and Unix sockets, plus
  `game --headless [--socket <path>]`, `snapshot_tool serve`, and
  `snapshot_tool query`.
- Added `--debug-socket <path>` on the terminal game: a listener thread forwards
  read/query/input requests to the main game loop, evaluated at frame
  boundaries against the live terminal-owned state through the same `InputMap`.
- Added socket/channel round-trip and protocol tests; documented the protocol
  in `docs/HEADLESS_API.md`.
- Verified: workspace tests and snapshot fixture checks all pass.

---

## 2026-12-27 — Portal-edge walls and pillars map

### game: fix portal-edge walls and add pillars map

- Added a supplemental terrain wall pass for source columns hidden in the root
  visibility by an altitude-shifted portal view. Target cells with a matching
  frame receive the projected wall; mixed direct/portal void edge cells split
  by coverage mask, while existing painted portal views keep their priority
  (issue 0033 region 2).
- Queued supplemental walls are composited after the portal void/starfield
  base so partial cells overlay the right background, then floating entities
  and the player arrow are restored on top.
- Added the `pillars` map: a flat 10x10 board with 1x1 pillars of heights 1, 3,
  and 5, plus its launch script and CLI map listings.
- Added regression tests for mixed portal-edge wall compositing (shown to fail
  pre-fix) and the pillars map layout.
- Verified: `cargo test --workspace --features game/debug-tools`,
  `./snapshot-tool diff snapshot/`, and `./snapshot-tool verify-issues` all OK.

---

## 2026-12-24 — Fast FOV queries and view-frame ownership

### game: speed up FOV queries and gate projected faces by view frame

- Flattened `FieldOfViewResult` visibility queries into a lazy per-relative-square
  index and shared the cached FOV via `Rc`, removing recursive sub-view traversal
  per screen cell. Release measurements: racetrack 21.1 -> 3.8 ms/frame with
  cache (29.2 -> 11.7 ms/frame uncached), cubes 9.4 -> 4.4 ms/frame.
- Added an orthogonal fast path for quarter-turn direction math, memoized
  per-altitude FOV blockers, and skipped unnecessary wall frame scans.
- Added `same_view_frame` (root square + rotation + altitude) and gated raised top
  faces as well as projected walls on the target cell's owning frame.
- Added regression tests for mixed target-frame top faces (shown to fail
  pre-fix) and view-frame identity; updated `docs/LINE_OF_SIGHT.md` status and
  `docs/PERFORMANCE.md` with current measurements.
- Verified: `cargo test --workspace --features game/debug-tools`,
  `./snapshot-tool diff snapshot/`, and `./snapshot-tool verify-issues` all OK.

---

## 2026-12-24 — Review and tighten line-of-sight guide

### docs: tighten and correct line-of-sight guide

- Clarified relative square vs screen-buffer square, multiple FOV visibilities,
  `resolved_visibility` draw-order semantics, and half-plane (not pixel-mask)
  partial coverage.
- Corrected the worked-example grid to mark mixed direct/portal edge cells and
  separated current terrain-pass behavior from target compositing.
- Fixed the code-map location of the screen projection helpers and tightened
  the rules and renderer-change checklist.

---

## 2026-12-24 — Standalone line-of-sight guide

### docs: make line-of-sight guide standalone for context-free readers

- Rewrote `docs/LINE_OF_SIGHT.md` with an explicit core model (character FOV
  vs oblique screen presentation), glossary terms, concrete staircase/portal
  example with a cell grid, implementation code map with current status, and a
  renderer-change checklist.
- Kept terms and invariants explicit for LLM/context-free readers while linking
  the file from `docs/RENDERING.md`.

---

## 2026-12-24 — Line-of-sight documentation

### docs: add line-of-sight and portal compositing guidelines

- Added `docs/LINE_OF_SIGHT.md`, separating world-space character FOV from
  oblique screen presentation and documenting portal aperture priority,
  projected-wall target-cell ownership, partial coverage, and nested portals.
- Linked the new guide from the portal compositing section of
  `docs/RENDERING.md`.

---

## 2026-12-24 — Portal void tint, frame blockers, ramps, and thin rims

### game: tint portal void, fix portal blockers, ramp rendering, and thin rims

- Portal-visible void now uses one visual rule for stars and background: the
  starfield and empty sky both get the portal-depth red wash, including through
  the flat renderer (issue 0033 region 1). Removed the separate on-board-gap
  wash so raised and flat maps agree.
- Portal sub-view FOV now asks for sight blockers at each view frame's own
  altitude instead of reusing the player's root-altitude blockers, so the
  bottom-step portal opens onto the upper staircase (issue 0034).
- The player glyph is always drawn at the visible screen center, including on a
  ramp's lower level, and the player's own ramp face is projected at that lower
  level rather than one row above (issue 0035.1).
- Ramps viewed from below no longer draw camera-facing block-like side walls;
  from above the side remains (issue 0035.2).
- Top-face drop-off rims use the thin one-eighth block `▔` instead of the thick
  half block `▀` (issue 0033 region 3).
- Re-blessed the 18 solved fixtures affected by thin rims and portal-tinted
  stars/void; `verify-issues` still shows each differs from its pre-fix capture.
- Added/updated regressions for portal void tint (star and background), bottom
  portal sight through the upper staircase, centered player and own-ramp height,
  no ramp side from below, and thin rims; each new regression was checked to
  fail against the parent revision.
- Issue 0033 region 2 (mixed direct-wall/portal-subview cell ownership) is left
  for a follow-up after the monochrome mockups are reviewed.
- Verified: `cargo test --workspace --features game/debug-tools`,
  `./snapshot-tool diff snapshot/`, and `./snapshot-tool verify-issues` all OK.

---

## 2026-12-24 — Minimal voxel-face renderer and portal altitude frames

### game: start the minimal voxel-face renderer and fix portal frame altitude

- Raised maps now render through a single voxel-face pass instead of layering
  the flat FOV surface underlay beneath the column/face pass. This removes the
  unshifted solid-color ghost floor (issue 0031 region 2), lets portal-visible
  true void fall through to the starfield (regions 3/4), and avoids flat
  underlay artifacts around raised stairs.
- Height-1 terrain columns only render as full-block glyphs when they carry the
  real block material (`BLOCK_BG`), so terrain steps such as the giant
  staircase's bottom step render as terrain surfaces rather than black blocks
  (issue 0031 region 1).
- Added cumulative per-view-frame altitude offsets to portal-recursive FOV
  (`PortalGeometry` portals mapped by destination-ground minus entrance-ground
  altitude in `Game`), propagated through `FieldOfViewResult` and
  `PositionedSquareVisibilityInFov`. The terrain pass now uses
  `camera_altitude + frame_altitude_offset` instead of looking up terrain at
  the transformed player square, fixing the off-step portal view distortion
  (issue 0032).
- Re-blessed the 14 raised-map portal fixtures affected by removing the flat
  underlay; `verify-issues` still confirms they differ from pre-fix captures.
- Added regressions for height-1 terrain rendering, portal frame altitude
  offset on the staircase ramp, and portal-void starfield fallthrough.
- Verified: `cargo test --workspace --features game/debug-tools`,
  `./snapshot-tool diff snapshot/`, and `./snapshot-tool verify-issues` all OK.

---

## 2026-12-24 — Report UI: always-active editor, mouse regions, clickable buttons

### ui: make the report editor always active with mouse region editing and buttons

- Removed report focus modes/Tab switching: the description editor is always
  active, accepts all printable keys, and clicking inside it places the text
  cursor using wrapped visual layout. Chosen remove-selected hotkey: `Ctrl-D`
  (plus `Ctrl-F` for clear flags).
- Regions are mouse-edited: click empty to create 1x1, drag empty to create a
  rectangle, click a region to select/highlight it, drag interior to move,
  drag edges to resize (1x1 right-half grip resizes), right-click deletes the
  clicked region, and `Ctrl-D` deletes the selected region. Deleting the
  highlighted region clears selection without auto-highlighting another.
- Added clickable `HudWidget` action rows rendered with button background and
  hit-testing; report legend now exposes buttons for Submit, Delete selected,
  Clear flags, Clear draft, and Cancel, plus clickable Yes/No prompt buttons.
  Legend rows show the global chords too (`Ctrl-S`, `Ctrl-D`, `Ctrl-F`,
  `Ctrl-X`, cancel).
- Report legend title now shows `Report: N flags`; restored drafts keep the
  `Saved draft restored` row, and submit failures still stay in-overlay.
- Updated tests for mouse region create/select/move/resize, right-click delete
  and selection invariants, Ctrl-D selected delete, clickable legend buttons
  and confirm prompts, always-active typing, editor click caret placement, and
  updated legend text.
- Verified: `cargo test --workspace --features game/debug-tools`,
  `./snapshot-tool diff snapshot/`, and `./snapshot-tool verify-issues` all OK.

---

## 2026-12-24 — Report UI polish and safer controls

### ui: polish report focus, navigation, prompts, and error handling

- Removed hidden marking-mode Enter submit; `Ctrl-S` is the single documented
  submit action in both modes.
- Editor focus is now visible (highlighted border + cursor only when focused);
  clicking the viewport returns focus to marking, while clicking the editor
  focuses it.
- Editor Up/Down/Home/End navigate soft-wrapped visual rows; legend now lists
  Backspace/Delete and cursor keys; `issue_review` uses the same wrapped
  navigation.
- Flag clearing (`c`) now requires confirmation like Clear Draft; confirm
  prompts are modal (`y` confirms, `n`/`Esc` cancels only the prompt,
  `Ctrl-C`/`Ctrl-P` close the overlay), with clearer legend wording and region
  counts.
- Restored drafts show a `Saved draft restored` legend line; submit failures
  keep the report overlay open with an inline status toast instead of closing.
- Added tests for flag-clear and draft prompts, viewport mouse focus switching,
  wrapped vertical navigation, editor focus cursor visibility, restored-draft
  indicator, and error status toast.
- Verified: `cargo test --workspace --features game/debug-tools`,
  `./snapshot-tool diff snapshot/`, and `./snapshot-tool verify-issues` all OK.

---

## 2026-12-24 — Report editor wrapping, drafts, and submit feedback

### ui: wrap report editor text, preserve report drafts, and show submit feedback

- Report legend now explicitly advertises `Submit  Ctrl-S` from both MARK and
  EDIT focus; `Ctrl-S` files the issue from anywhere (marking Enter remains as
  a legacy submit). Successful filing shows a bottom-row toast naming the new
  issue; failures show the error and preserve the draft.
- Shared editor pane now soft-wraps long logical lines to the pane width,
  tracks the cursor across wrapped visual rows, scrolls by visual row, and
  renders a faint `↵` marker at hard newline ends. Covers both the in-game
  report editor and `issue_review`'s note editor.
- In-progress report work (description, flagged regions, focus) now survives
  cancel/close and is restored when Ctrl-P is reopened; successful submit
  clears the draft, and submit failure restores it.
- Added a two-step Clear Draft guard (`Ctrl-X` then `y`, shown in the report
  legend); any other key cancels the prompt. `c` still clears only flags.
- Added tests for editor wrapping/newline markers/cursor wrapping, Ctrl-S
  submit + legend hint, draft round-trip, Ctrl-X confirmation behavior, and
  status toast rendering.
- Verified: `cargo test --workspace --features game/debug-tools`,
  `./snapshot-tool diff snapshot/`, and `./snapshot-tool verify-issues` all OK.

---

## 2026-12-24 — Compact HUD widgets, report overlay fit, and resize handling

### ui: compact bordered HUD widgets, report overlay fitting, and resizing

- Replaced the stretched legend panel with a compact bordered `HudWidget`
  (`HudCanvas` for both `UiLayer` and report cell maps): widget drawing repaints
  its whole rect (background, `+ - |` border, title, clipped lines) so swapping
  gameplay/report legends needs no separate erase step.
- Compacted legend labels into a short key column; gameplay and report-specific
  hotkey lists share the widget API.
- Reworked the Ctrl-P report overlay to reuse the game's viewport and legend
  slot: the frozen frame stays at its original coordinates, the report legend
  updates hotkeys for MARK/EDIT focus, and the description editor fills the
  largest free rectangle outside the viewport and legend.
- `Esc`, `Ctrl-C`, and `Ctrl-P` cancel the report overlay from either focus;
  `issue_review` also accepts `Esc`/`Ctrl-C` cancel.
- Added terminal resize handling: `Screen`/`UiLayer`/`Graphics` resize buffers
  preserving state and forcing repaint; the live loop resizes and re-renders the
  frozen report frame plus relayout; `issue_review` polls size changes and
  reflows instead of using stale dimensions.
- Added tests for compact bordered widgets, in-place widget replacement,
  report layout/viewport preservation, focus-dependent report legends, live
  resize, report relayout after resize, and issue-review resize/cancel.
- Verified: `cargo test --workspace --features game/debug-tools`,
  `./snapshot-tool diff snapshot/`, and `./snapshot-tool verify-issues` all OK.

---

## 2026-12-24 — Controls legend and terminal-fitting viewport

### ui: add controls legend and shrink the view window to fit the terminal

- Added a `Game` HUD flag (enabled by the live driver; preserved in snapshots
  only when enabled) with a new `graphics::hud` layout module.
- The world viewport is now an explicit `Screen` rectangle separate from the
  terminal buffer. The layout starts from the FOV window size
  (`2 * (sight_radius + 1) + 1` world squares) and clamps it into the terminal,
  preferring the right/below placement that leaves more of the view visible;
  clamping only crops the viewport and leaves `player_sight_radius` untouched.
- Added a controls legend panel (move, blink, rotate, attacks, report, quit,
  mouse) placed to the right or below the viewport, with opaque background and
  clipping when the terminal is tight. The FOV border is clamped to the viewport
  edge when the viewport shrinks.
- Screen projection/centering, world clipping, starfield bounds, and mouse
  mapping now respect the viewport; clicks on the legend are ignored.
- Tests cover layout choice/shrink fallback, legend drawing, viewport-centered
  player rendering, unchanged sight radius under clipping, below-placement
  rendering, mouse rejection outside the viewport, and snapshot round-trip of
  the HUD flag. New tests fail against the parent revision (HUD/viewport APIs
  absent).
- Verified: `cargo test --workspace --features game/debug-tools`,
  `./snapshot-tool diff snapshot/`, and `./snapshot-tool verify-issues` all OK.

---

## 2026-12-24 — Ramps and the giant-staircase portal loop

### game: add ramp terrain tiles and the giant-staircase portal loop

- Added **ramp tiles** as a voxel-grid terrain feature (`place_ramp` /
  `ramp_at`): a solid top voxel spanning a slope between lower altitude `z`
  and upper altitude `z + 1`. A player stepping onto a ramp from below rises a
  level; from above it drops a level; moving between ramps on the same lower
  level keeps the current altitude so a ramp band can be walked sideways
  without vertical zig-zagging. Player lower-ramp state is stored as an
  optional `ramp_altitude` override (serialized only when set).
- Ramps render as a big `▲` when viewed from below and `▼` from above, via
  the surface draw buffer so flat maps, raised terrain, portals, and partial
  visibility share the same path. Ramps are slopes, not walls: excluded from
  `block_squares`, `is_block_at`, and single-layer block glyphs.
- Added the `ramp` map op (with optional `width`/`depth` for strips).
- Portal movement now allows arriving at a higher destination level (the
  portal connects levels), and raised terrain composited through a portal
  uses the view frame root's surface altitude so a top-to-bottom staircase
  window stays vertically aligned.
- Updated `maps/giant-staircase.json`: a 3-wide, double-sided two-way portal
  centered on the symmetry axis between the middle of the top and bottom steps
  (`x=7` to `x=49`, `y=9..=11`, facing left), plus ramp strips on each upper
  step's leading column (`x=45,38,31,24,17,10`) so the staircase can be climbed
  and looped both ways.
- Tests cover ramp movement/band behavior, up/down triangle rendering, the map
  ramp/portal layout, climbing/descending the full staircase loop, the ramp map
  op, and snapshot round-trip of ramps plus lower-ramp player altitude. New
  tests fail against the parent revision (ramp APIs and map tiles absent).
- Verified: `cargo test --workspace --features game/debug-tools` (all green)
  and `./snapshot-tool diff snapshot/` (OK).

---

## 2026-12-24 — Tighten AGENTS.md guidance

### docs: clarify and tighten AGENTS.md instructions

- Changelog rule now says newest-first, at the top, same commit (no
  append/newest-first contradiction) and drops sandbox-specific `GIT_DIR`.
- Debugging commands show full `./snapshot-tool <mode> <dir>` invocations and
  frame avoiding raw `screen.txt` as a decoding rule rather than an absolute.
- Wrapper rule removes the direct-binary contradiction; verification section
  adds the workspace test and snapshot diff baseline.
- Regression-test recipe covers shared fix/test files and untracked files.

---

## 2026-12-24 — Move changelog to the repository root

### docs: move CHANGELOG.md to the repository root

Move `docs/CHANGELOG.md` to `CHANGELOG.md` so new narrative entries are visible
at the top level in `git diff`. Updated the AGENTS.md policy and live doc
references to the new path.

---

## 2026-12-24 — Add the `giant-staircase` map

### game: add `giant-staircase` map and map-file player facing

- New `maps/giant-staircase.json` recipe: seven solid 7×7 steps ascending to
  the left, each one voxel higher than the last (bottom step one voxel thick),
  real void around, player on the center of the third step, facing screen-down.
- Map files accept an optional `facing` direction applied with `player`.
- Added `maps/giant-staircase.sh`, registered the map in usage/diagram strings,
  and added layout plus frame-reproducibility coverage. The regression test was
  shown to fail against the parent revision (player facing defaulted to left).

---

## 2026-10-20 — Issue triage: archive 0025, consolidate 0020/0022/0024, roadmap cleanup

### docs(issues): archive 0025 (portal tint outside the portal)

All five flagged cells render with an untinted shadow half on the current tree,
and the reporter confirmed it ("Appears fixed"). `screen.pre-fix.txt` is the
original capture (it carries the tinted `OUT_OF_SIGHT`, `bg=(26,0,0)`), the
render is re-blessed into `screen.txt`, `verify-issues` now covers 19 fixtures.
The residual aperture geometry is delegated to 0029/items 15+17.

### docs(issues): add 0029, the direct-cube-column cluster

0020, 0022 and 0024 all report "the cube is right there but I can't see it".
0029 is the umbrella, recording the measured per-capture split into
**A** (compositor: the deeper portal glyph wins and the direct half is reduced
to a flat colour — 0020) and **B** (forward-pass wall dropped — 0022/0024),
with 0027 noted as the separate inverse class (a side painted over void). It
carries a minimized repro (`snapshot_tool minimize`, 50 renders, 141x78 ->
17x12) and a `flags.json`. 0020/0022/0024 stay in `issues/` as evidence with a
"consolidated into 0029" note — archiving them would need `screen.pre-fix.txt`
and freeze still-buggy renders as fixed fixtures.

### docs(roadmap): clean up stale items, add 16/17

- Items **9** (floating-square tearing; acceptance test passes, no `branch=`
  label) and **2** (globally suppressed warnings: the blanket allow is gone,
  only `non_snake_case` remains, un-suppressing 13 warnings) moved to Done.
- Item **3**: 10 -> 9 ignored tests, exact file:line list.
- Wishlist **W.B-W.F** marked LANDED; **W.A**/**W.G** remain open.
- Items 4/5/6/7 re-checked against the tree and refreshed (globs, unwrap
  counts, two duplicate panic hooks at `lib.rs:58` / `portal_playground.rs:41`).
- New **16** (capture and review animation/video issues, motivating 0023) and
  **17** (portal wall projection vs height occlusion, 0029 class B + 0027).
  Item 15 now points at 0029 class A.

---

## 2026-10-16 — Issue review tool: view a capture, leave a note

### feat(tooling): add issue_review bin (viewer + note, sweep by default)

A standalone Rust tool, independent of the game loop and the in-game report
overlay. It shows the three pictures that matter for a filed capture and lets
the reviewer leave a free-form note; it never decides or moves anything, so
later processing reads the note and acts. (An earlier approve/reject design
that performed the `git mv` itself was dropped in favour of this.)

- **`crates/game/src/review_ui.rs`** (new, ungated): terminal-UI widgets shared
  by the in-game overlay and the review tool — `Region`, `Rect`, `TextBuffer`,
  `tint_glyph`, `glyph_at`, `blank_glyph`, `world_box_screen_squares`, a
  parameterized `draw_editor_pane`, and — new — `edit_buffer`, the standard
  line-editor key handling both editors now call so they cannot drift.
  `report.rs` is refactored onto them (its 16 tests unchanged).
- **`crates/game/src/bin/issue_review.rs`** (new, `debug-tools`): resolves a
  capture (number or path), reads `flags.json` (both the `world`/`screen` and
  the older `region`/`screen_region` schemas; a missing file means none),
  renders the **current working tree** as "after", and shows before /
  before-marked / after panes that share one crop (flagged regions ∪ player,
  + margin), side-by-side or stacked by width. The note editor is the only
  interactive pane: `Ctrl+S` appends the note to `issue.md` under a dated
  `## Appended note` header and advances (empty note → skipped, file untouched);
  `Ctrl+P` cancels. With no target (or `--all`) it sweeps every open issue,
  numerically sorted. `--issues-dir` overrides the base for discovery (and for
  tests).
- **`debug::render_snapshot_headless_buffer`**: the headless render as the
  screen buffer plus the player's screen square, so the TUI draws "after"
  without an ANSI encode/parse round-trip.
- **Tests**: 9 bin unit tests (both flag schemas, missing flags, crop union/
  clamping/even-edge, shared pane size, marked-only tint, and note
  append/skip-when-empty/skip-when-absent). New pty integration harness
  (`tests/support/pty.rs`, hand-rolled on `libc`) with its own 6 tests (stdin
  round-trip, exit status, window size, env set/clear, marker timeout), and a
  2-test end-to-end suite (`tests/issue_review_tui.rs`) that drives the built
  binary in a virtual terminal: the default sweep appends a note to one issue
  and leaves another untouched for an empty note, and a single target reviews
  just that issue — asserting the alternate-screen enter/leave sequences too.
- Docs: `docs/ISSUE_REVIEW_PLAN.md` (design), `issues/README.md` reworked,
  `README.md` and `ARCHITECTURE.md` updated.
- Repo-root `./issue-review` wrapper (mirrors `./snapshot-tool`) runs the bin
  through cargo so the binary matches the sources.
- **Fix + document pane**: typing in the note editor now repaints (the event
  handler sets `dirty`, so an edit actually redraws). The issue's `issue.md` is
  shown word-wrapped in a scrollable right-hand column (`PageUp`/`PageDown`) on
  wide terminals. `wrap_text` unit test, and the pty sweep test now asserts a
  keystroke produces output growth (shown to fail before the `dirty` fix).
- **Dynamic crop, clean panes (reviewer feedback)**: the crop now shows as much
  of the frame as the pane fits, windowed around the flagged regions (or the
  frame center when there are none); the layout (side-by-side vs stacked) is
  whichever shows more. The magenta region overlay is confined to
  `before-marked` — `before` and `after` are clean and directly comparable — and
  the player marker is gone. `--margin`/`--no-crop` are removed (behaviour is
  automatic). The motion-playback idea for animation-only bugs (issue 0023) is
  recorded in `docs/vision/ideas.md` and the plan's Future section.

---

## 2026-10-13 — Before/after/marked image review gate for issue fixes

### tooling(issues): add scripts/issue_before_after.py

Rendering bugs can't be judged from a text diff, and a fix is only real when the
reporter agrees the picture is right. `scripts/issue_before_after.py` turns a
capture plus a candidate render into a before/after image triple — `before.png`,
`before-marked.png` (flagged squares outlined in magenta) and `after.png` — with
`--crop`/`--scale` to zoom the flagged region. It parses the ANSI screen format
(one cell is `SGR bg SGR fg <glyph>`; two character columns per square).

OpenCode's file-read tool displays PNGs inline, so the triple is read back into
the conversation for approval. Documented the procedure in `issues/README.md`.
Demonstrated on `solved/0026`: the region-2 gap (a black strip) now reads as a
tinted red strip and the region-1 spurious wall is gone.

Docs/tooling only.

---

## 2026-10-13 — Tint the portal aperture's empty cells (0026 region 2)

### fix(render): portal-depth tint now washes on-board gaps in the aperture

Issue 0026 region 2: an on-board gap (missing column) seen through a portal
rendered as a black hole in the middle of the red portal view. The portal tint
was attached only to drawables, so cells the FOV resolved to a portal view of
*void* had nothing to tint.

`Graphics::load_screen_buffer_from_fov` now takes the board extent and, where a
cell has no drawable but the FOV resolves it to a depth>0 portal view whose
absolute square is an **on-board gap**, paints a
`tint_color(OUT_OF_SIGHT, RED, 0.1 * depth)` background. Off-board void keeps
the starfield, so stars seen through a portal are preserved (the
`portal_void_stars` test still passes). New regression test
`portal_view_of_an_on_board_gap_is_tinted` (shown to fail pre-fix: `(42,5)` bg
`(0,0,0)`).

Callers pass `self.terrain.extent()`. Re-blessed the portal fixtures the wash
touches: `solved/0007`–`0019` (root `snapshot/` unchanged). `issues/0026` is
moved to `issues/solved/0026` (both regions now addressed).

Also filed `issues/0027`: a pre-existing portal cube side (column
`abs(19,12)`, depth 1) painted onto a void cell the FOV resolves to an on-board
gap — the same wall-projection-vs-height-occlusion limitation (blanket removal
drops 646 legitimate cliff cells in `solved/0009`), documented, left open.

Verified: `./run-tests` 674 passed / 9 skipped, `verify-issues` all 18 OK,
`diff snapshot/` OK.

---

## 2026-10-12 — Archive issue 0021 (report overlay feature complete)

### docs(issues): archive 0021 to issues/solved/

The issue-reporting overlay feature is complete (phases 1–5 + follow-up; it is
what made 0022–0025 precise, and `screen-explain` complements it). Its own note
says no code work remains, so it moves to `issues/solved/` per
`issues/README.md`; the number stays reserved. Docs only.

---

## 2026-10-12 — Record why the remaining portal-cluster flags are not gate bugs

### docs(issues): wall-gate + compositing findings for 0020/0022/0023/0024/0025/0026

Continued through the remaining open issues with `SNAP_DEBUG_SKIP`
instrumentation of the forward pass (which walls the frame gate drops) plus
`visibility-pairs`. The remaining symptoms are model-level limitations, not
wrong gate decisions:

1. **Complementary-pair compositing.** For the exact-complement direct/portal
   pairs, `drawable_at_relative_square` draws the deeper (portal) glyph and
   reduces the shallower (direct) half to a flat colour; one terminal cell holds
   one glyph, so the direct cube's shape cannot coexist with the portal content
   (0020 `(51,34)/(51,35)`; 0022/0024/0025). New ROADMAP item 15.
2. **Wall projection vs height occlusion.** Relaxing the per-cell frame gate so
   portal columns may draw walls over void re-adds walls that the 0008/0017
   fixes deemed spurious across seven fixtures (0007 +37, 0008 +60, 0012 +49,
   0017 +78, 0009 +19 …), so it is unsafe without an occlusion model.

Per-issue: 0020/0022/0025 are limitation 1/2; 0024's flagged region has *no*
projected wall at all (needs a fresh read of intent); 0026 region 2 is a
portal-visible *void* with nothing to tint (design choice); 0023 is a deferred
enhancement (partial tiles drop belt animation).

Docs only. The committed over-painting fix and its fixtures are unchanged;
`./run-tests` and `verify-issues` remain green.

---

## 2026-10-12 — Refute the portal-cluster hypothesis; fix the wall over-painting bug

### fix(render): portal void-view walls no longer overpaint a direct cube

The leading "coverage-aware / nearest-view FOV merge" hypothesis for
0020/0022/0024/0025/0026 is refuted. New tooling
`./snapshot-tool visibility-pairs` (`Game::fov_visibility_pairs_report`) shows
that at **every** relative cell with more than one visibility the direct and
portal half-planes are exact complements: 0020 115/116, 0022 121/121,
0024 112/112, 0025 112/112, 0026 172/172. The FOV already partitions each cell
correctly; `combined_*` is never merged across depths, and one `SquareVisibility`
cannot represent two contents.

The real defect is in `Graphics::load_screen_buffer_from_terrain`
(`graphics.rs`). Its wall-frame gate compared `resolved_visibility` (the
**deepest** view) to decide whether a column's z-shifted wall may paint a cell.
But the flat composite paints the topmost visibility *that has a drawable*
(`drawable_at_relative_square` filters on the draw buffer). When the deepest view
is a portal view of **void** (no drawable) the direct view paints the cell, yet a
portal column of that void frame still matched and painted its wall over the
directly-drawn cube — issue 0026 region 1 (`world(16,28)` at screen (44,21)), and
the same class in 0020.

Fix: additionally drop a wall whose own cell is resolved to a void view while a
different frame actually paints it (suppression-only, so it can never add walls
the gate had already dropped). Regression test
`portal_void_wall_does_not_overpaint_a_direct_cube` (shown to fail pre-fix:
`(44,21)` read `▒`).

Re-blessed the portal fixtures the removed walls touched: `solved/0007`,
`0008`, `0010`–`0014`, `0016`, `0017` (all removals, no additions). Root
`snapshot/` unchanged. Open issues 0020/0022/0024/0025/0026 updated: the
hypothesis is marked refuted and the remaining flagged regions (void/coverage and
tint-on-void, not over-painting) are recorded as still open.

Verified: `./snapshot-tool diff snapshot/` OK, `./snapshot-tool verify-issues`
all 18 OK, `./run-tests` 673 passed / 9 skipped.

---

## 2026-10-12 — Document fix (b) as the leading hypothesis for the portal cluster

### docs(issues): fix (b) leading hypothesis for 0020/0022/0024/0025/0026

The remaining `cubes` portal defect (the depth-1 sub-view owning cells at the
portal's aperture edge, so the direct cube side is not drawn and the tint lands
outside the portal) is recorded as a leading, unconfirmed hypothesis across
0020/0022/0024/0025/0026: make the per-relative-cell ownership *coverage-aware*
(nearest view owns the cell; partial only where geometry occludes; the terrain
pass draws the direct column's top/wall on the part the direct view owns),
which requires changing the FOV visibility merge (`fov_stuff.rs`, the
`SquareVisibility` half-plane / `combined_*` path) and re-blessing the `cubes`
fixtures. Notes that a compositing-only variant was prototyped and rejected.

Docs only.

---

## 2026-10-12 — Portal tint no longer colors a partial cell's shadow half

### fix(render): tint only the visible glyph of a partial, not the OUT_OF_SIGHT shadow

Root cause of the "portal tint appears applied outside the portal" reported in
issues 0020/0025 (part of the 0020/0022/0024/0025 `cubes` cluster): the
portal-depth tint is applied from `portal_depth()` alone
(`fov_stuff.rs:900-906`), and `PartialVisibilityDrawable::tinted`
(`graphics/drawable.rs`) tinted **both** `fg_color` and `bg_color`. `bg_color`
is the `OUT_OF_SIGHT_COLOR` shadow half set by
`from_partially_visible_drawable`, so the red washed the half of a
partially-visible cell that lies *outside* the portal aperture.

`tinted` now leaves `bg_color` alone and tints only `fg_color`, so the red stays
inside the visible portion. This is the "tint outside the edge" half of the
cluster; a portal sub-view still overwrites the direct cube at aperture-edge
cells ("can't see the cube side", 0022/0024) — a separate fix.

- Regression test `tinting_a_partial_leaves_its_shadow_background_untinted`
  (shown to fail pre-fix: the shadow `bg_color` came back red-tinted).
- Re-blessed the fixtures whose shadow halves were tinted: repo-root
  `snapshot/`, `solved/0004`–`0019`, and `solved/touching-floating-square-background`.
  `solved/0003` (portal-free) is byte-identical. The `black-*` and
  `player-border-rotation` records are intentionally left un-blessed (design
  records, per the 2026-10-07 note).
- Verified: `./snapshot-tool diff snapshot/` OK; `verify-issues` all 18 OK;
  `./run-tests` 672 passed / 9 skipped.
- `issues/0020`–`0025` now carry their confirmed root cause.

---

## 2026-10-12 — snapshot_tool: full-screen explain and render-pass toggles

### tooling(snapshot): screen-explain dump; render --no-terrain-pass/--no-portal-tint/--no-portal-los

Two introspection tools for localizing model-vs-render disagreements on the
`cubes` map (open issues 0020/0022/0024/0025), where `explain` only reports one
cell per call and `render` cannot isolate a pass.

- **`screen-explain <dir> [--region x0 y0 x1 y1] [--only-visible]`** — prints
  the FOV resolution for every screen square, one TSV line each:
  `sx sy world(x,y) rel(x,y) char=.. fg=.. bg=.. vis=N` then one
  `d{depth} abs(x,y) rot=.. abs_vis=.. rel_vis=.. db=<kind>; …` per visibility.
  The per-cell body of `Game::explain_screen_cell` was factored into
  `Game::screen_cell_explanation` (returns a `ScreenCellExplanation`); `explain`'s
  multi-line output is unchanged. `db=` uses a short `DrawableEnum` kind name
  (`drawable_kind_name`) so lines stay grep-able.
- **`render` pass toggles** — `--no-terrain-pass` falls back to the legacy
  inverse composite (skips the raised-terrain forward column pass),
  `--no-portal-tint` removes the portal-depth red wash, `--no-portal-los`
  composites per absolute square. Backed by a new `Graphics::terrain_forward_pass`
  (default on) and a now-`pub` `render_portals_with_line_of_sight`; the terrain
  pass's wall/top tint now respects `tint_portals` (it previously tinted
  unconditionally, so the toggle was incomplete). `RenderToggles` +
  `render_snapshot_headless_with`; the old `render_snapshot_headless` delegates
  with defaults.
- Tests: `screen_explain_reports_a_cell_and_its_visibilities`,
  `screen_explain_only_visible_skips_empty_cells`,
  `no_portal_tint_removes_reddish_backgrounds` (default has red bg cells; the
  no-tint render has none), `terrain_forward_pass_toggle_changes_a_raised_render`.
- Verified: default output byte-identical (`./snapshot-tool diff snapshot/` OK,
  issue 0020 OK), `./run-tests` green. README usage + this entry updated.

---

## 2026-10-11 — Report overlay: Esc is not cancel; drop per-square detail

### fix(report): stop Esc from cancelling; file only region bounds

Follow-up polish from reporter feedback.

- `Esc` no longer cancels the issue. In the editor it leaves the mode like
  vim's insert mode (returns to marking); in marking it does nothing. A vim
  user's habitual `Esc` was accidentally discarding the whole report. The
  documented cancel is `Ctrl+P`, the same key that opens the overlay. The help
  line now reads `back: esc  cancel: ^P`.
- Filed issues no longer duplicate per-square `explain` detail; `issue.md`
  lists each region's world/screen bounds and `flags.json` records the same
  bounds. The detail is cheap to re-derive while investigating. `Region` is now
  just its bounds (no `squares`, no `FlaggedSquare`/`concise_explain`).
- `report` still implies `debug-tools` (default build keeps the snapshot
  tooling); the Cargo comment no longer claims it is for `explain_screen_cell`.

Tests: `escape_does_not_cancel_the_issue`, region-bounds markdown/JSON, and the
1x1 click/region checks were updated. `./run-tests` 667 passed / 9 skipped.

---

## 2026-10-11 — Report overlay: static frame, tinted regions, diffed drawing

### feat(report): static frame, tinted regions, cell-diff drawing

Implement the report-overlay plan and remove `REPORT_OVERLAY_PLAN.md`.

- **Static frame + reposition.** On `Ctrl+P` the rendered frame is captured
  (`screen_buffer` clone) and blitted, translated and clipped, into the game
  region so the player is centered there (shift by half the editor's width,
  even in `x` to keep square alignment; half its height when stacked). Mouse
  input maps back through the recorded offset, then to a world square.
- **Regions.** Selection is now one numbered region per click/drag (a click is
  a 1x1 region); each region is tinted magenta (~0.45) so the underlying glyph
  shows through, carries a numbered label one row above it, and records a
  per-square `explain` summary (Q1/Q2/Q4 resolved with the reporter).
- **Diffed drawing.** `draw` builds the desired overlay and writes only cells
  that differ from the last draw, so an idle overlay emits nothing and a
  keystroke touches a handful of cells — no restore-then-redraw flash, no
  full-pane rewrite.
- **Drag feedback.** `Hold` now renders a cyan tentative region and its label
  immediately. The driver drains the event queue and collapses consecutive
  mouse-motion events to the latest, so a fast drag can't queue repaints.
- `flags.json` now records each region's world/screen bounds plus its squares;
  `issue.md` renders one section per region.

Tests: frame-offset math, offset round-trip for mouse mapping, tint keeping the
character, per-square region sizing, label placement, and diff-draw size (a mark
diff is smaller than the opening full draw). The new tests exercise APIs that do
not exist pre-fix, so they cannot pass against the parent revision. `./run-tests`
666 passed / 9 skipped; `./snapshot-tool diff snapshot/` OK; `verify-issues` all
18 OK.

---

## 2026-10-11 — Report-overlay resumption plan

### docs: add REPORT_OVERLAY_PLAN.md

Recorded the plan to rework the report overlay around the reporter's static-frame
model (capture the rendered frame on `Ctrl+P`, reposition it into the game
region, map mouse input back through the recorded offset). Covers the diagnosis
(flicker from restore-then-redraw, no re-centering, no drag feedback, marks that
replace the cell, no labels) and the fix plan (static frame + offset, cell-diff
drawing, tinted marks, numbered labels, drag rectangle, motion coalescing), plus
open questions and verification. Deferred for later resumption.

---

## 2026-10-11 — Report overlay: drop the PTY pane for a built-in text editor

### fix(report): replace the laggy embedded editor pane with a built-in line editor

The phase-2 PTY editor pane caused severe lag and flicker: the overlay blitted
the whole pane (up to a third of the screen) with per-cell `Goto` writes every
frame, on top of the `vt100` emulation and the reader thread.

Removed it entirely. The description is now typed in a small multi-line text
editor built into the overlay (`report.rs`), in the same fixed region:
printable chars / `Enter` (newline) / `Backspace` / `Delete` / arrows /
`Home` / `End` while focused on the editor; `Tab` swaps focus; `Esc`/`Ctrl+P`
cancel; `Enter` in marking focus files. The description is kept in memory and
written straight into `issue.md` (no temp file, no external process).

Also gated the overlay's terminal writes on a `dirty` flag set only when state
changes, so an idle overlay emits nothing — no per-frame repaint.

- Deleted `report/editor_pane.rs` and the `portable-pty` / `vt100` optional
  deps; `edit_issue_note` (full-screen handoff) is gone.
- Tests: text-buffer edits, editor-focus typing, and `session_draw_is_dirty_gated`
  (an idle overlay emits nothing). `./run-tests` 660 passed / 9 skipped;
  `./snapshot-tool diff snapshot/` OK; `verify-issues` all 18 OK.

---

## 2026-10-11 — Report PTY test: avoid a wall-clock read

### test(report): poll a bounded count instead of Instant::now() in the PTY smoke test

The `wall_clock_reads_are_confined_to_the_driver_seam` audit scans all of
`src/`, so the new `editor_pane` PTY test's `Instant::now()` deadline failed it.
Replaced with a bounded poll loop (300 × 10ms), which needs no clock.

---

## 2026-10-11 — Issue-report overlay, phase 3: docs

### docs: document the issue-report overlay and feature gating

`ARCHITECTURE.md`: the runtime model now notes the report overlay (drawn
straight to the terminal, so `screen.txt` stays un-altered), the dependency
table lists `portable-pty`/`vt100`, and the tooling section documents the
default-on `report` feature (implying `debug-tools`) and the `Ctrl+P` flow.
`issues/0021/issue.md` records phase 1/2 done and the quick in-game line editor
deferred (the embedded editor covers the need).

---

## 2026-10-11 — Issue-report overlay, phase 2: embedded editor pane

### feat(report): embed the external editor in a PTY-backed screen pane (issue 0021, phase 2)

The report overlay now runs the reporter's `$VISUAL`/`$EDITOR`/`vi` in its own
pseudo-terminal, in a fixed screen region, so the overlay stays visible while
typing. `Tab` swaps focus between marking and the editor; `Ctrl+P` still
cancels from either pane, and keys/mouse are forwarded to the PTY while the
editor is focused.

- `report/editor_pane.rs`: `PaneLayout` splits the terminal by aspect ratio
  (side-by-side on wide terminals, stacked on tall ones). `EditorPane` spawns
  the editor on a `portable-pty` PTY sized to the pane, pumps its output
  through a `vt100` emulator on a reader thread, blits the emulator cells into
  the pane with a border + cursor, and maps termion keys/mouse to terminal
  bytes (SGR mouse included).
- Deps `portable-pty` + `vt100`, optional and pulled in by the `report`
  feature. `--no-default-features` still compiles the game.
- Filing reads the note the editor wrote on the temp file; if the pane failed
  to spawn, the driver falls back to the full-screen editor.

Tests: pane layout (wide/tall/inner), key mapping, ANSI color mapping, and a
PTY smoke test that spawns `sh -c 'printf hello'` and asserts the emulator
renders it. `./run-tests` 663 passed / 9 skipped; `./snapshot-tool diff
snapshot/` OK; `verify-issues` all 18 OK.

---

## 2026-10-11 — Issue-report overlay, phase 1: marking + filing

### feat(report): in-game issue-report overlay with square flagging (issue 0021, phase 1)

`Ctrl+P` now opens a frozen report overlay instead of immediately filing. The
reporter flags squares (mouse click / drag, or a keyboard cursor) and presses
`Enter` to file; `Esc`/`Ctrl+P` cancels. Each flag captures its world square and
a concise `explain`-style summary.

- New `report` module (`crates/game/src/report.rs`), gated behind a new
  default-on `report` feature that implies `debug-tools` (for
  `Game::explain_screen_cell`). `--no-default-features` compiles it out.
- The overlay is drawn *directly* to the terminal, never into `screen_buffer`,
  and restores the cells it touched each frame. So the frozen frame stays the
  un-altered game render: `snapshot/screen.txt` is byte-identical to the game
  and `verify-issues` is unaffected.
- `begin_issue` creates the numbered `issues/NNNN/`, writes the snapshot, and
  leaves a plain empty `note.tmp` for the editor. `finish_issue` wraps the
  edited note with the template (header + description + a `## Flagged squares`
  section) into `issue.md`, writes `flags.json`, and removes the temp note.
  Phase 1 still uses the full-screen external editor; phase 2 moves it into an
  embedded PTY pane.
- Driver: while the overlay is open, gameplay is frozen (no realtime tick, no
  re-render) and events are routed to the session (not recorded in
  `input_history`).

Tests: markdown wrapping (with/without description and flags), `flags.json`
escaping, and session flag/unflag, cancel/file actions, and overlay draw.
`./run-tests` 654 passed / 9 skipped; `./snapshot-tool diff snapshot/` OK;
`verify-issues` all 18 OK.

---

## 2026-10-11 — Document the 0020 portal-leak hypothesis; file issue 0021

### docs: record issue 0020 hypothesis; add issue 0021 (report overlay)

Issue 0020 (cubes: "portal tint outside its edge / can't see the cube
column") is deferred. Documented the leading hypothesis in its `issue.md`: the
portal's depth-1 sub-view leaks onto the two squares behind the portal
(`world(4,8)`, `(3,8)`), painting the tint and overwriting the direct cube,
because the entrance face is taken on the wrong side (`visible_arc_of_portal`
`[149.04, 168.69]` is the -x face at x=5.5, while the player at `(8,7)` sees
the +x face at x=6.5). Also recorded that flipping the draw order in
`drawable_at_relative_square` breaks all 18 portal fixtures, so the fix must
target the portal's arc, not the global compositing order.

Added `issues/0021/` for the in-game issue-report overlay (square flagging +
auto explain summary + an external editor in its own PTY-backed screen pane).
Requirements settled with the reporter; implementation follows.

---

## 2026-10-10 — Base the draw buffer on each square's own surface material

### fix: raised-terrain portal edges use the material, not the floor pattern

Fixes issues 0017, 0018, 0019 (map `cubes`). The player stands on a 10-tall
cube, so the cells along a portal edge are *partially* visible top faces. The
draw buffer's base under every occupied square was the flat floor pattern, and
the forward voxel pass recolors raised tops only when they are fully visible
(`load_screen_buffer_from_terrain`, `if !is_partial`). A partially-visible top
was therefore rendered from the flat composite's `PartialVisibilityDrawable`,
whose colors come from the floor draw buffer: the visible half carried the floor
pattern (0018/0019 "incorrect tinting on and off the big cube") and a shadow
half over off-board void carried an opaque `OUT_OF_SIGHT` background that
suppresses the starfield there (0017 "more outer space abruptly visible").

- `Graphics::draw_surface_base(&VoxelGrid)` draws the base under every occupied
  square from that square's own material: the floor pattern on a flat map
  (`max_top_altitude() <= 1`, byte-for-byte unchanged), the material checker
  (`terrain_top_color`) for built-up squares on a raised map. `Game::
  populate_draw_buffer` now calls it instead of `draw_floor_pattern`.
- The forward pass's full-top recolor is left in place (now redundant).
- Regression test `partial_top_on_a_raised_column_uses_the_material_not_the_floor`
  (shown to fail pre-fix: the partial's visible half read `(191,191,191)`, the
  floor pattern).
- Raised-terrain fixtures `solved/0007`–`0016` re-blessed; `solved/0017`–`0019`
  added with `screen.pre-fix.txt` (the original captures). `./snapshot-tool
  verify-issues` → all 18 OK; `./snapshot-tool diff snapshot/` → OK; full suite
  641 passed / 9 skipped.

Deferred (roadmap item 14): the remaining void-through-portal shadow half — a
partial whose underlying square is off-board void still renders black instead of
letting the starfield show.

---

## 2026-10-10 — Reorganize the model around a single voxel grid

### refactor: voxel-grid vocabulary; the grid owns its extent

The game already stored geometry as a voxel set (`Terrain`) but still spoke of a
separate "board" (a rectangular `board_size`) with a `z = -1` "slab" and
per-square "columns" leaking into the API. Reworked the abstractions so the
voxel grid is the single source of truth.

- `VoxelGrid` (was `Terrain`, file `voxel_grid.rs`) owns the solid `voxels`, the
  horizontal `extent` (was `BoardSize`), the per-square surface cache, and
  materials. `Game` no longer carries a `board_size`; `Game::grid_extent()`
  delegates to the grid.
- Vocabulary: `BoardSize`→`GridExtent`, `square_is_on_board`→`square_in_extent`,
  `squares_on_board`→`squares_in_extent`, `seed_board_slab`→`seed_floor`,
  `slab_voxels`→`floor_voxels`, `height_at`→`surface_at`,
  `place_solid_column`→`fill_column`, `single_height_block_squares`→
  `single_layer_squares`, `SLAB_TOP`/`SLAB_VOXEL_Z`→`FLOOR_TOP`/`FLOOR_LAYER_Z`,
  `TerrainMaterial`→`VoxelMaterial`, `columns()`→`surface_heights()`.
- `Blocks` (non-solid floor features) → `FloorFeatures` (file
  `floor_features.rs`); the field is `floor_features`. Solid blocks stay voxels.
- Board-named render/animation helpers renamed: `draw_static_board`→
  `draw_floor_pattern`, `board_animation`→`floor_animation`,
  `set_empty_board_animation`→`clear_floor_animation`,
  `RecoilingBoardAnimation`→`RecoilingFloorAnimation`, `StaticBoard`→
  `StaticFloor`, `static_board.rs`/`recoiling_board.rs`→
  `static_floor.rs`/`recoiling_floor.rs`.
- Formats unchanged: snapshot `board_width`/`board_height`/`floor_cells` and the
  map-file `board` key keep their names, derived from the grid extent.

Behavior is byte-identical: the flat-board FOV path, the
`max_top_altitude() > 1` forward-pass gate, portal FOV, and partial visibility
are untouched.

Verified: `cargo nextest run --workspace` (640 passed, 9 skipped);
`./snapshot-tool diff snapshot/` → OK; `./snapshot-tool verify-issues` → all 15
fixtures OK.

Docs: ARCHITECTURE, RENDERING, COORDINATE_FRAMES, VOXEL_WORLD_PLAN updated;
CUBE_ISO_PORT got a vocabulary note.

---

## 2026-10-09 — Sync architecture docs with the current tree

### docs: refresh ARCHITECTURE/COORDINATE_FRAMES/RENDERING/ROADMAP

The architecture docs had drifted behind recent structural work (the god-module
split, the voxel world, `LogicalTime`, and the debug tooling). Refreshed the
stale claims:

- `ARCHITECTURE.md`: documented the `floating-square-debug` workspace member;
  corrected crate LOC (utility ~4.6k, terminal_rendering ~9.6k, game ~22.8k) and
  the module inventory (the `game/` split modules plus `terrain.rs`,
  `map_file.rs`, `snapshot.rs`, `logical_time.rs`, `graphics/starfield.rs`,
  `graphics/fov_border.rs`); listed all five `game` bins; documented the
  `debug-tools` feature, the repo-root `./snapshot-tool` wrapper, and the
  `issues/` capture workflow; added the newer dependencies.
- `COORDINATE_FRAMES.md`: deleted the obsolete `CharacterGridInWorldFrame`
  (frame 5) — zero `WorldCharacterSquare`/`CharacterGridInWorldFrame` references
  remain since roadmap item 8 — renumbered the local-character frame, and
  replaced the stale gotcha with a "world character grid is gone" note.
- `RENDERING.md`: fixed the `Animation` trait snippet (`LogicalTime`,
  `set_start_time`, `double_glyphs_at_time -> HashMap<WorldSquare, DoubleGlyph>`)
  to match `graphics/animations.rs`.
- `ROADMAP.md`: item 2 now records that `#![allow(warnings)]` is removed and
  enumerates the ~25 remaining straggler warnings (it stays Open until the
  workspace is warning-free); items 3–5 evidence refreshed.

Verified: `cargo build --workspace` (27 warnings, 0 deprecation); docs only, no
code changes.

---

## 2026-10-09 — Debug-tooling hardening from the 0013–0016 session

### tooling: reproducible captures, snapshot-tool wrapper, and review commands

Follow-ups to the debugging friction hit while fixing 0013–0016.

- **Never trust a stale binary.** New repo-root `./snapshot-tool` wrapper runs
  `cargo run -p game --features debug-tools --bin snapshot_tool --`, so the
  binary always matches the sources (a stale `target/**/snapshot_tool` silently
  reported wrong diffs and nearly caused a wrong conclusion). `AGENTS.md`
  documents: use the wrapper, never the prebuilt path.
- **Captures byte-reproduce.** The snapshot now records
  `logical_time_seconds` — the draw clock (`graphics.current_time - start`),
  which the starfield/animations read and which differs from `world_time`. The
  three headless render paths draw at it (old captures fall back to
  `world_time_seconds`), and `from_snapshot` restores it, so future captures
  diff with no time-dependent star churn. Test:
  `snapshot_round_trips_the_draw_clock`.
- **Diff categories.** `render_diff_report` now prints a
  `char / fg-only / bg-only` split, so time-dependent starfield churn no longer
  drowns a real glyph change.
- **Frame labeling.** `explain` prints `screen-square (X,Y) = char cols ..
  ..`, and takes `--char-col` to accept a terminal character column.
- **Reproduce a transition.** `render-at <dir> [--player X Y] [--rotate N]`
  renders a capture with the player moved/rotated (e.g. the step 0013
  described); `simulate <dir> --keys <chars> [--render-each]` steps a capture
  forward. Replaying `input_history` was rejected: a snapshot is the state
  *after* the inputs, so replay would double-apply.
- **Mechanical re-bless review.** `explain-diff <dir> <ref>` prints each changed
  cell's old/new glyphs plus how the new render resolved it.
- **Two-sided fixtures.** `verify-issues` walks `issues/solved/*` and requires
  each render to match `screen.txt` and differ from `screen.pre-fix.txt`; a
  fixture that matches both proves nothing. It immediately caught a stale
  `solved/0004` render (pre-existing), now re-blessed. `AGENTS.md` records the
  rule: a regression test must be shown to fail on the pre-fix revision.
- `QuarterTurnsAnticlockwise`'s `AddAssign` no longer bypasses normalization
  (the derived impl accumulated unbounded, yielding snapshot values like 131);
  it now routes through `Add` so rotation stays 0..=3. Test:
  `quarter_turns_add_assign_stays_normalized`.

Verified: `cargo test --workspace` green (331 game lib tests); `cargo test -p
game --features debug-tools --lib` green (341); `./snapshot-tool verify-issues`
all 15 fixtures OK; flat `snapshot/` unchanged.

---

## 2026-10-09 — Per-belt and per-segment conveyor speeds (fixes 0016)

### game: give each conveyor-belt square its own movement period

Issue 0016: "each conveyor belt going a different speed", and one belt whose
segments ramp slow → fastest → slow. Belts were direction-only over one global
2s movement period, which drove all grid-entity steps, all floating-entity push
distances, and one global visual phase.

Each belt square now owns a `ConveyorBelt { direction, movement_period }`
(shorter = faster). `tick_conveyor_belts` steps a grid entity only when *that*
belt's period boundary is crossed and pushes floating entities by `speed *
delta`, each square independently; `draw_conveyor_belts` runs the visual phase
on each belt's own `2 * period`. Default-period belts are byte-identical.

- `MapOp::ConveyorBelt` gains an optional `speed` multiplier (1.0 = default);
  `Game::place_conveyor_belt_with_speed` / `Blocks::place_conveyor_belt_with_speed`
  author it.
- Snapshot round-trips a non-default `period_millis`; older captures and
  default belts omit it and load at the original speed.
- `maps/cubes.json` gives the runs different speeds (west 0.5, east 2.0,
  top-right 0.75) and ramps the vertical run's segments (0.25, 0.5, 0.75, 1.5,
  1.5, 0.75, 0.5, 0.25).
- Tests: `faster_conveyor_belt_steps_grid_entities_on_its_own_period`,
  `faster_conveyor_belt_pushes_floating_entities_farther`,
  `conveyor_belt_visual_phase_follows_its_own_period`,
  `map_file_parses_and_applies_ops` (a speed multiplier), the cubes recipe ramp
  assertions, and the snapshot round-trip with a non-default-speed belt.
- Captures: `issues/0016` moved to `issues/solved/0016` with
  `screen.pre-fix.txt` and a re-blessed `screen.txt`. The other captures are
  byte-identical (default belts render as before).
- Docs: `RENDERING.md` layer bullet updated.

Verified: `cargo test --workspace` green (330 game lib tests); `snapshot_tool
diff` OK for `snapshot/` and `solved/0003/0005/0006/0007`–`0016`.

---

## 2026-10-09 — Voxel walls are a distinct shade from voxel tops (fixes 0015)

### game: darken a tinted column's wall gradient endpoint

Issue 0015 (cubes map): a cube's side was the same color as its top — "it looks
like I should be able to step down here, but I can't." The wall gradient ran
from `TERRAIN_WALL_BASE` toward `terrain_tint(material)`, and for a `Tint`
material that returned the material color itself, so the wall reached exactly
the top face's light checker color at the top voxel.

`terrain_tint` now returns a darkened shade of the material (`WALL_TINT_SHADE`,
0.5) for `Tint`; `Floor` is unchanged. A column's exposed side is now clearly
darker than its top.

- Test: `raised_terrain_shifts_the_top_face_and_draws_a_wall` additionally
  asserts the wall color differs from the top color (fails before the change).
- Captures: `issues/0015` moved to `issues/solved/0015` with
  `screen.pre-fix.txt` and a re-blessed `screen.txt`; the other raised-terrain
  captures (`solved/0003`, `0007`–`0014`) re-blessed. Flat `snapshot/`,
  `solved/0005`, `0006` unchanged.
- Docs: `CUBE_ISO_PORT.md` post-port note updated.

Verified: `cargo test --workspace` green (327 game lib tests); `snapshot_tool
diff` OK for `snapshot/` and `solved/0003/0005/0006/0007`–`0015`.

---

## 2026-10-09 — Keep floor features layered so they rotate with content (fixes 0014)

### game: a conveyor belt under content rotates with the view

Issue 0014 (cubes map): with the view rotated 180°, the right glyph of the
player's square showed the belt going *up* while the belt run beside it went
down. The player is drawn over the belt via `Graphics::draw_above_square`, which
composited the belt's half-glyph into the arrow's `TextDrawable` immediately (in
world orientation). The FOV/terrain pass then rotates the composite for the
view, but `ArrowDrawable::rotated` only re-derives the arrow glyph, so the baked
belt half stayed unrotated.

`draw_above_square` now keeps a conveyor belt (or an existing stack) under new
content as a separate layer: a new `LayeredDrawable { under, over }` whose
`rotated` rotates both layers before compositing, while `to_glyphs` reuses the
same `drawn_over` composition (preserving the `PartialVisibility` /
`OffsetSquare` special cases). The belt half under the player now matches the
rotated run.

- Tests: `belt_under_the_player_rotates_with_the_view` (game; fails on the baked
  composite) and `belt_beneath_content_rotates_with_the_composite` (drawable).
- Captures: `issues/0014` moved to `issues/solved/0014` with
  `screen.pre-fix.txt` and a re-blessed `screen.txt`. The other captures are
  byte-identical.
- Docs: `RENDERING.md` drawable-abstraction section documents
  `LayeredDrawable`.

Verified: `cargo test --workspace` green (327 game lib tests); `snapshot_tool
diff` OK for `snapshot/` and `solved/0003/0005/0006/0007`–`0014`.

---

## 2026-10-09 — Portal-aware terrain draws every view a column is visible through (fixes 0013)

### game: draw raised terrain per relative cell, not per absolute column

Issue 0013 (cubes map): standing just inside a portal, the view "changed way too
much" when stepping through — the portal showed the floor's checkerboard and
cube sides/edges came and went. The forward terrain pass
(`Graphics::load_screen_buffer_from_terrain`) collapsed each absolute column to
its single *shallowest*-portal visibility and drew only there. On this map the
portal looks into cube clusters whose columns are also directly visible, but at
relative cells off the 35-row terminal; collapsing to the direct view drew those
columns nowhere, so the portal cell kept the flat composite's base board
checkerboard (red-tinted by portal depth — the "off" portal edge color). Making
those cells direct on the next step swapped the checker for real terrain.

The pass now walks the FOV's relative cells and, for each, draws the terrain
column named by `resolved_visibility` (the topmost view — exactly what the flat
composite paints) with that view's rotation and tint. A column is therefore
raised at *every* cell it is visible through, direct and portal alike.

- Test: `raised_column_visible_directly_and_through_a_portal_is_drawn_at_both_cells`
  (fails on the per-absolute collapse: the column is directly visible off-frame
  and through a portal on-frame, and the portal-cell rim was missing).
- Captures: `issues/0013` moved to `issues/solved/0013` with
  `screen.pre-fix.txt` and a re-blessed `screen.txt`; `solved/0007`–`0012`
  re-blessed (they gain the previously-missing portal terrain). Flat
  `snapshot/` and the non-cubes captures are unchanged.
- Docs: `RENDERING.md` FOV-compositing and `CUBE_ISO_PORT.md` post-port notes
  updated.

Verified: `cargo test -p game --lib` green (325 tests); `snapshot_tool diff`
OK for `snapshot/`, `solved/0007`–`0013`, `solved/0003/0005/0006`,
`touching-floating-square-background`.

---

## 2026-10-09 — Terrain walls gate on their own cell's view frame; belts keep their colors (fixes 0010/0011/0012)

### game: gate terrain walls by the wall cell's view frame; don't clobber a belt's background

Issues 0010/0011 (cubes map) reported a cube side visible through the portal
that vanished abruptly when the player stepped toward it; 0012 added that the
conveyor belts' non-white parts were missing. Both came from the forward terrain
column pass (`Graphics::load_screen_buffer_from_terrain`) added in `c3ba607`
(the 0007/0008/0009 fix), which was still incomplete in two ways:

- **Wall cells were unchecked.** A column's occlusion was validated only at its
  *top* relative cell (`resolved_visibility(visibility.relative_square())`), but
  the camera-facing wall is written up to `camera_altitude - z` rows below that
  cell (`apparent_cell + vec2(0, -(z - camera_altitude))`). On the raised cubes
  map those shifted cells can resolve through the portal to off-board void, so a
  directly visible cube's wall painted there anyway — the 0009 artifact class,
  surviving because the check never looked at the wall's own cell. Stepping
  toward the portal flipped the cells' resolution and the patch winked out.
  Each wall write now also requires the wall cell's topmost visibility to be in
  the *same view frame* as the column
  (`resolved_visibility(relative + toward_camera * (camera_altitude - z))`
  compared by `absolute_fov_center_square()`); a cell resolved to `None`
  (void/off-board) or to the same frame is still allowed, so a wall over the
  void beyond the board keeps rendering.
- **Belt backgrounds were clobbered.** The top-face branch set `bg_color = cube
  material` on every non-partial drawable, wiping a conveyor belt's intentional
  black background (`ConveyorBeltDrawable` colors `[WHITE, BLACK]`). A
  `ConveyorBelt` is now composited over a solid material base
  (`DoubleGlyph::drawn_over`) so its own colors win; plain tops and entities are
  unchanged.

- Tests: `terrain_walls_do_not_paint_through_a_portal_view` (loads the cubes
  recipe at player `(4,18)`, asserts the formerly-spurious portal cells carry no
  wall) and `conveyor_belt_on_a_raised_column_keeps_its_own_colors` (belt cell
  keeps `fg WHITE`/`bg BLACK`). Both fail against `c3ba607`.
- Captures: `issues/0010` (duplicate of 0011), `0011`, `0012` moved to
  `issues/solved/` with `screen.pre-fix.txt` and a re-blessed `screen.txt`;
  `solved/0007`, `0008`, `0009` re-blessed (the wall frame gate removes a few
  more spurious walls). Flat `snapshot/`, `solved/0003`, `0005`, `0006` are
  byte-identical.
- Docs: `CUBE_ISO_PORT.md` post-port note and `RENDERING.md` FOV-compositing
  section updated.

Verified: `cargo test --workspace` green (324 game lib tests); `snapshot_tool
diff` OK for `snapshot/` and every `solved/` capture.

---

## 2026-10-08 — Portal-aware raised terrain (fixes 0007/0008/0009)

### game: re-project raised terrain through portals and clip it to the FOV frame

The forward terrain column pass assumed flat, portal-free geometry in two ways,
both newly exposed once the default `cubes` map got portals (`ff23cf9`):

- **Not portal-aware.** `Graphics::load_screen_buffer_from_terrain` projected
  every column at its *absolute* `world_square_and_altitude_to_screen_buffer_square`
  and gated walls with `can_see_relative_square(column - root)`, which the
  portal recursion also satisfies. Raised geometry was thus painted at its true
  location even when that cell resolves through the portal to a different
  square — overwriting the red-tinted portal composite with untinted material
  and near-black walls (0008: "no red tint", "untinted blue floor", the
  white↔black edge diagonal) and showing nearby cube sides where the portal
  resolves to off-board void (0009).
- **Not frame-bounded.** The camera follows the player's surface (issue 0003),
  so a wall voxel at `z` is projected down by `camera_altitude - z` rows. The
  pass wrote those cells regardless, pushing walls up to 11 rows below the FOV
  frame (0007).

`load_screen_buffer_from_terrain` now takes `sight_radius` and, in
`graphics.rs`:

- builds `absolute square -> shallowest-portal PositionedSquareVisibilityInFov`
  from `at_least_partially_visible_relative_squares_including_subviews` (sorted
  for determinism) and draws each column's top and camera-facing wall at that
  visibility's *relative* screen cell, skipping a column that another
  (shallower) view wins at the same cell, matching the flat composite;
- applies the `0.1 * portal_depth` red tint (`tint_color`) to tops and walls,
  matching the flat composite; the wall's camera-facing direction is rotated by
  `portal_rotation_from_relative_to_absolute`;
- drops any write outside the `sight_radius + 1` FOV frame, leaving it to the
  starfield.

Call site (`game/mod.rs`) passes `self.player_sight_radius`.

- Tests: `raised_column_seen_only_through_a_portal_is_drawn_at_the_apparent_cell`
  (fails on the old absolute projection), `raised_terrain_is_clipped_to_the_fov_frame`.
  The existing raised-terrain/painter-order/frame-centre tests still pass.
- Captures: `issues/0007`, `0008`, `0009` moved to `issues/solved/` with
  `screen.pre-fix.txt` (original) and a re-blessed `screen.txt`;
  `issues/solved/0003/snapshot/screen.txt` re-blessed (portal-free board; only
  the frame clip changes it). Repo-root `snapshot/` is flat (`voxels == 0`) and
  stays byte-identical.
- Docs: `CUBE_ISO_PORT.md` Phase 2 caveat closed with a post-port note;
  `RENDERING.md` FOV-compositing section updated.

---

## 2026-10-08 — Portals and a belt-through-portal on the default cubes map

### game: three portal pairs on `cubes`; belt transport through a portal

The default scene gains three `double_sided_two_way_portal` ops (data only —
no new ops needed) plus a conveyor that rides through one:

- **P1 (belt-through, rotates right→up).** The east belt run (x20–27) ends on
  its entrance `(27,18)`; the widget emerges at `(33,30)` facing up onto a new
  `(33,30)…(33,34)` belt run. A rider widget (value 6) starts at `(20,18)` and
  visibly travels east, through the portal, then up.
- **P2** links the center cube `(19,21)` to the bottom-left top `(6,8)`.
- **P3** links the top-middle `(18,32)` to the middle-left `(6,18)`.
- Every one of the 12 faces (and its ±1 neighbors) lands on a solid cube top, so
  no reverse face emerges over void.

**Belt-push fix (`turns.rs`).** `simultaneously_push_several_grid_entities`
inserted a belt's end square into `push_end_squares` even when nothing moved
there. An *empty* belt processed before a following belt would reserve that
following square and skip it, stalling a rider depending on `HashMap` iteration
order (observed as intermittent stalls on the new belt run). The reservation now
happens only when `try_push_grid_entity` actually returns `Ok`.

- Tests: `default_cubes_map_belt_carries_a_widget_through_a_portal` ticks the
  east run to the entrance (7 ticks), crosses on the 8th, and continues up on
  the 9th; `default_map_is_the_cubes_recipe` now expects 6 widgets and asserts a
  belt sits on both the portal entrance and its exit.
- Verified with `map_diagram cubes` (all 12 faces listed) and
  `cargo test --workspace` green.

---

## 2026-10-08 — Widgets push and the player can blink on the cubes map

### game: classify grid blockers relative to the player's altitude

On the raised `cubes` map the player could not push widgets or blink. Both
symptoms had one cause: the grid-entity and empty-square checks used
`is_block_at`, the *flat* solidity test (`solid at z = SLAB_TOP`). Every cube
column is solid at z=0, so once the player stood on a cube top:

- `get_grid_entity_at_square` returned `Block` for the widget's square, so
  `try_push_grid_entity` refused it (`mod.rs:315`).
- `square_is_empty` returned false for every cube-top square, so `player_blink`
  never advanced past the start (`mod.rs:785`).

`player_can_stand_at` already encodes the right rule for the player (a
destination is standable when its surface is not above the player's). New
`square_blocks_player` is its negation (void included), i.e. the player-relative
form of `is_block_at`; `get_grid_entity_at_square` and `square_is_empty` now use
it. On flat maps (player altitude 0) this reduces to the old `is_block_at`, so
existing gameplay is unchanged.

- Demo tweak: the center-cube widget moved from `(17,18)` (on a belt) to
  `(17,17)` so it stays put until the player pushes it onto the belt line.
- Tests: `default_cubes_map_widget_can_be_pushed` walks the player beside the
  center cube's widget and asserts it slides one square; 
  `default_cubes_map_player_can_blink_on_a_cube_top` blinks the full range across
  the top. Both fail against the `is_block_at` check.

Verified: `cargo test --workspace` green (319 game lib tests).

---

## 2026-10-08 — Default cubes map gets bridges, widgets, and belts; depth fog removed

### game: bridge/widget/belt map ops; drop terrain fog

Three requested changes to the default `cubes` scene:

- **Bridges.** `maps/cubes.json` now places twelve 3-wide, 1-voxel-thick bridge
  decks (`z=9`, so their tops sit at altitude 10, level with the cube tops)
  across the 2-square void gaps, joining all nine cubes into a walkable grid.
  No code was needed — the existing `cuboid` op expresses them.
- **Widgets & belts on the recipe.** `MapOp` gains `Widget { x, y, value }` and
  `ConveyorBelt { x, y, dir }` (`map_file.rs`), delegating to
  `place_widget` / `place_conveyor_belt`. The default map now seeds five
  pushable widgets across five cube tops and three conveyor runs (center cube
  east/west toward the bridges, and a bottom-left→middle-left run) so the
  machines are reachable without any Rust-authoring. Snapshot serialization
  already covered both, so no snapshot change.
- **Fog removed.** The raised-terrain pass tinted walls and tops by distance
  from the screen center (`terrain_fog`, `FOG_SPAN`, `FOG_MIN`,
  `terrain_apply_fog`), which on a void map read as a spotlight centered on the
  player. `load_screen_buffer_from_terrain` now uses the raw wall gradient and
  material top color; the helpers and their test are gone. `wall_gradient_t`
  and `scale_rgb` (checker shade) remain.
- **Tests.** `map_file_parses_and_applies_ops` also parses a widget and a belt;
  `default_map_is_the_cubes_recipe` checks bridge heights, that a gap corner
  stays void, the occupied-column count (`9*100 + 12*6`), and the widget/belt
  counts.
- `issues/solved/0003/snapshot/screen.txt` re-blessed to the fog-free render
  (the cubes map is the raised-board capture); `docs/CUBE_ISO_PORT.md` fog rows
  marked removed.

Verified: `cargo test --workspace` green (317 game lib tests); `snapshot_tool
diff` OK for `snapshot/`, `issues/solved/0003`, `0005`, and `0006`.

---

## 2026-10-07 — Starfield parallax turns with the portal frame (0005 follow-up)

### game: apply the view frame's rotation to the starfield (issue 0005)

The first per-frame starfield pass (entry below) anchored each portal frame's
stars at that frame's root but placed them at `frame_offset + (root - player)`
with no rotation. The FOV's actual promise is
`abs = root + rotate_q(main_relative)`, i.e.
`main_relative = rotate_{-q}(frame_offset)` — a pure rotation, no translation
(a q=1 frame maps frame offset `(0,15)` to primary `(15,0)`; verified against
`snapshot_tool explain`). So the first pass mislocated every portal-frame star
and dropped the ones whose shifted cell left the sight radius. Parallax
*orientation* matters, not just position.

- **FOV.** `view_frame_roots()` becomes `view_frames() -> Vec<(WorldSquare,
  QuarterTurnsAnticlockwise)>`, composing `view_transform_to(..).rotation()`
  recursively. The gate now matches the cell's topmost frame root *and* its
  `portal_rotation_from_relative_to_absolute`.
- **Starfield.** New `frame_to_primary_offset(frame_offset, rotation) =
  (-rotation).rotate_vector(frame_offset)`; `visible_anchor_bounds` rotates the
  screen corners by `+rotation`; the `(root - player)` shift is gone. q=0 is
  the identity, so portal-free output stays byte-identical.
- **Tests.** `frame_rotation_maps_parallax_back_to_primary_space` (exact unit
  test); `stars_seen_through_a_portal_use_the_destination_frames_camera` now
  checks *both* a translating (q=0) and a rotating (q=1) frame at screen
  rotations 0 and 1 — a portal frame's stars must match the direct view from its
  root at `rotate_q(primary relative)`, skipping board-edge cells where the
  occupancy rounding legitimately differs. Fails with either the old player
  camera or a rotation-less mapping.
- **Issue 0006.** The rotation-less intermediate pass also produced issue 0006
  (moving left/right moved southern stars up/down). The capture matches the old
  render to within 4 cells and the corrected render differs by 129; archived to
  `issues/solved/0006` with its pre-fix render.
- `snapshot/`, `issues/solved/0005/snapshot` and `issues/solved/0006/snapshot`
  re-blessed; `docs/RENDERING.md` updated.

Verified: `cargo test --workspace` green; `snapshot_tool diff` OK for
`snapshot/`, `issues/solved/0003/snapshot` (portal-free),
`issues/solved/0005/snapshot`, and `issues/solved/0006/snapshot`.

---

## 2026-10-07 — Starfield camera follows the portal frame; fix 0005

### game: paint the starfield once per FOV frame (issue 0005)

Issue 0005: stepping right through the demo's portal bank made the stars off to
the right abruptly shift. The starfield anchored its parallax camera on the
player's absolute square (`screen_center_as_world_square`). The board is
composited through the portal-aware FOV, so a portal crossing keeps the view
continuous, but the player's absolute square jumps by the portal displacement
(`(23,12)` -> `(28,17)`, a `(5,5)` step). The star lattice therefore moved by
`parallax * displacement` (up to ~3 world squares on the near layer) instead of
the one apparent step.

- **FOV.** `FieldOfViewResult::resolved_visibility` returns the topmost
  visibility (and the frame it was reached through);
  `resolved_absolute_square` is now a thin wrapper. `view_frame_roots()`
  collects every frame root (primary + recursive sub-views), sorted and deduped.
  (Superseded by `view_frames`, see the entry above.)
- **Starfield.** `Starfield::draw` paints once per view frame with that frame's
  root as the camera, and keeps a star only when the cell's topmost visibility
  frame root matches — so the sky is anchored where it is actually seen. No
  portals => a single frame rooted at the player => byte-identical output.
  (The `(frame_root - player)` translation from this first pass was wrong; see
  the entry above.)
- **Tests.** `stars_seen_through_a_portal_use_the_destination_frames_camera`
  and `issues/solved/0003/snapshot` (portal-free) diffs clean.
- `issues/0005` archived to `issues/solved/0005` with its pre-fix render kept as
  `screen.pre-fix.txt`; `docs/RENDERING.md` starfield section updated.

Verified: `cargo test --workspace` green; `snapshot_tool diff` OK for
`snapshot/`, `issues/solved/0003/snapshot`, and `issues/solved/0005/snapshot`.

---

## 2026-10-07 — Re-bless the 0004 and touching captures to their fixed renders

### issues: bless resolved captures; keep the pre-fix render beside them

The `0004` (stars through a portal) and `touching-floating-square-background`
(shape-preserving composite) fixes changed their headless renders, so their
`solved/` captures were blessed to match. The originals are preserved as
`screen.pre-fix.txt` (missing stars; flooded left half). `0003` was blessed the
same way when it was fixed.

The `black-*` and `player-border-rotation` captures predate the current renderer
and are kept as design records rather than re-blessed.

---

## 2026-10-07 — Retire the leftover-portal artifact and archive the resolved captures

### issues: archive 0003/0004/touching, retire leftover-portal

All four captures now in `issues/` are resolved, so they move to
`issues/solved/` (numbers stay reserved per `issues/README.md`):

- `0003` — cubes framing + edges fixed by the camera-altitude/rim change and
  the `sight_radius` round-trip.
- `0004` — stars through a portal fixed by the FOV-resolved occupancy test.
- `touching-floating-square-background` — fixed by the shape-preserving
  compositing.
- `leftover-portal-rendering-artifact-after-jump` — retired as
  non-reproducible: no headless code path produces the red-tinted floor, the
  starfield cannot flicker (pure function of screen/board/time), and the two
  deterministic paths that could have were already fixed. Documented in its
  note; a live pty capture would be needed to chase the terminal-side case.

`issue_number_names` still scans both directories; the next number stays 5.

---

## 2026-10-07 — Camera follows the player's surface altitude; cube tops get a drop-off rim

### game: player-relative camera altitude and a terrain rim (issue 0003)

The `cubes` map's big cubes projected out of the top of the frame because the
camera ignored the player's altitude. The player stands on a 10-tall cube, but
`update_screen_from_draw_buffer` centred the camera on the player's *ground*
square while terrain is projected upward by `-altitude`: the player glyph sat 10
rows above the frame centre and the north cubes left the top of the border.

- **Camera altitude.** `Screen` gains `camera_altitude`;
  `world_square_and_altitude_to_screen_buffer_square` subtracts
  `altitude - camera_altitude`. It is set to `player_altitude()` each draw, so
  the player's surface lands at the frame centre. Flat boards (altitude 0) are
  byte-for-byte unchanged (`snapshot/` diff still OK).
- **Rim.** Exposed top faces get a bright `UPPER_HALF_BLOCK` rim on their far
  (screen-up) drop-off edge (`terrain_rim_color`), so a raised cube reads as a
  cube rather than a flat dark patch. Only plain tops (no glyph of their own)
  are rimmed.
- Tests: `player_renders_at_the_frame_center_on_a_raised_column`; the
  raised-terrain top-face test now expects the rim half-block.

The `issues/0003` capture was re-blessed to the fixed render (original kept at
`screen.pre-fix.txt`).

---

## 2026-10-07 — Snapshots round-trip the player sight radius

### game: serialize/restore `sight_radius` so map overrides survive a capture

Issue 0003 (map `cubes`) re-rendered 1488 cells wrong because the headless
loader fell back to `PLAYER_SIGHT_RADIUS = 16` while the map overrides the
radius to 24 (`maps/cubes.json`). The snapshot had no field for it, so the FOV
border and starfield were eight squares too small on every side.

- `game_state_json` emits `sight_radius`; `SnapshotData` reads it as an
  `Option<u32>` (absent in older captures → default), and `from_snapshot`
  calls `set_player_sight_radius`.
- Backfilled `issues/0003/snapshot/game_state.json` with `"sight_radius": 24`
  (the value the live run used, confirmed by the captured border at radius 25);
  `snapshot_tool diff issues/0003/snapshot` is now `OK`.
- Regression test `snapshot_round_trips_sight_radius`.

The committed `snapshot/` fixture predates the field and still loads on the
default-16 fallback, so it doubles as the backward-compat case.

---

## 2026-10-07 — Opaque glyphs no longer flood a partial below shape with its ink color

### game/terminal_rendering: preserve a content drawable's background under an opaque glyph

Issue `touching-floating-square-background`: the player arrow over a remapped
death cube rendered its left half entirely in the death color and let a lower
block through on the right. In `Glyph::drawn_over`
(`crates/terminal_rendering/src/glyph.rs`), when the top glyph had ink and a
transparent background but could not be combined with the below character, the
background was filled with the below glyph's **ink** color, discarding the
below shape. For the player over the death cube that flooded the half.

- `Glyph::drawn_over_preserving_below_shape` (and the `DoubleGlyphFunctions`
  counterpart) keep the below shape's *background* when the top is transparent,
  falling back to the ink color only when the below glyph is itself
  background-transparent.
- `TextDrawable::drawn_over` routes through it only when the below drawable is
  content — `OffsetSquareDrawable` or `PartialVisibilityDrawable`. UI markers
  (danger/move squares) keep the old recolor-the-cell compositing, so
  `test_protected_piece_has_fully_colored_background` and
  `test_portal_drawn_in_correct_order_over_partially_visible_block` still hold.
- Regression test `test_text_over_partial_shape_keeps_below_background` pins the
  failing direction (it fails against the old `bottom.fg_color` fallback).

The right half still shows the death cube's actual lower-block coverage; only
the spurious whole-half fill is gone.

---

## 2026-10-07 — Stars through portals: resolve board-vs-void at the square actually seen

### game: starfield decides void from the FOV-resolved square, not the naive projection

Issue 0004: looking north through the demo's portal bank, the void beyond the
board edge showed no stars. `Starfield::draw` tested occupancy with
`screen_buffer_character_square_to_world_square`, which knows nothing about
portals. For a cell whose content comes through a portal, that naive square is
on-board and occupied, so `occupied.contains(&world_square)` culled the star
even though the FOV resolved the cell to an off-board square
(`graphics/starfield.rs:163`).

- **Model.** Added `FieldOfViewResult::resolved_absolute_square(relative)`,
  returning the absolute square of the topmost visibility in draw order (the
  same order the renderer uses), or `None` when the relative square is unseen.
- **Starfield.** The occupancy gate now runs on the resolved square (falling
  back to the naive square when there is no visibility), while the FOV-visibility
  and `drawn` gates are unchanged, so board floor is still never overwritten.
- **Tests.** `stars_are_drawn_through_a_portal_over_off_board_void` builds a
  small board with a double-sided north portal and asserts a star renders in a
  cell that is off-board only through the portal. All existing starfield tests
  and the blessed `snapshot/` diff stay green.

`snapshot_tool diff issues/0004/snapshot` grows by the previously-missing stars;
the remaining delta is transient animation/selector state the loader does not
restore.

---

## 2026-10-07 — Archive the three fixed issues; retire the rotated-border lost-look note

### issues: move black-block, black-diagonal-seam, player-border-rotation to solved/

`issues/` is meant to hold only open captures (`issues/README.md`), but three
entries there were already fixed:

- `black-block-deep-in-portal` and `black-diagonal-portal-seam` carry
  "Status: fixed" and their regression tests
  (`test_portal_slice_arcs_union_to_full_visibility`,
  `test_stacked_portal_slices_union_to_full_visibility`,
  `stacked_portal_seam_has_no_out_of_sight_partial`).
- `player-border-rotation` was fixed by the screen-space `UiLayer`
  (`border_is_independent_of_camera_rotation`) but its note was never updated.

Moved all three under `issues/solved/` (numbers stay reserved per
`issues/README.md`). Updated the stale `player-border-rotation` note with its
resolution, recorded its "save the rotated frame as reference" wish in
`docs/vision/ideas.md`, and repointed the `docs/ROADMAP.md` Done-section links
and two code comments at the new `issues/solved/…` paths.

Verified: `issue_number_names` still scans both directories (next number
stays 5); full suite green.

---

## 2026-10-07 — Default map becomes a data-defined `cubes` recipe; the old demo moves to `portals-and-death-cubes-demo`

### game: `maps/cubes.json` default; port the demo to a recipe and add portal/turret ops

The no-`--map` default used to be `Game::set_up_demo_map` in Rust. The default
is now the data-defined `maps/cubes.json` (a 3×3 grid of 10×10×10 cubes over
void, one voxel apart), and the old demo scene moved to the recipe
`maps/portals-and-death-cubes-demo.json`.

- **New recipe ops.** `MapOp` gains `double_sided_two_way_portal`
  (`entrance`/`entrance_dir` + `exit`/`exit_dir`, with a serde `MapDir`) and
  `death_turret` (`x`/`y`), so recipes can express portal geometry and turrets
  that previously required Rust.
- **Demo ported.** `set_up_demo_map` is deleted; its 40×24 floor, 11
  double-sided two-way portals, and death turret at `(6,12)` are transcribed
  into `maps/portals-and-death-cubes-demo.json`. A golden test pins the exact
  44 portal-entrance `sort_key`s and the turret square, so the recipe stays
  byte-faithful to the deleted built-in.
- **Default.** `set_up_map_by_name` resolves `None` to `DEFAULT_MAP_NAME`
  (`"cubes"`), which loads like any other recipe; the built-in `demo` arm is
  gone. `--map demo` is replaced by
  `--map portals-and-death-cubes-demo`.
- **Tests.** `built_in_maps_seed_the_floor_to_their_board` drops the now-recipe
  demo; `demo_map_has_no_floor_past_its_edges` →
  `demo_recipe_has_no_floor_past_its_edges`;
  `flat_built_in_map_is_the_default_floor` → `flat_recipe_map_is_the_default_floor`;
  new `default_map_is_the_cubes_recipe` and
  `portals_and_death_cubes_demo_recipe_matches_the_golden_layout`.
- **CLI/docs/scripts.** Usage strings in `main.rs`/`map_diagram.rs` and the
  snapshot issue label list the new names; `maps/cubes.sh` and
  `maps/portals-and-death-cubes-demo.sh` launch the two new maps.

Verified: `cargo test` workspace green (311 lib tests among them);
`map_diagram cubes` and `map_diagram portals-and-death-cubes-demo` render.

---



### issues: restore solved 0001/0002, move the reused issue to 0003

The two issues solved by the built-in-map floor fix were deleted rather than
archived, so the next capture reused number 0001. Now that numbers are never
reused, restore the record and fix the collision:

- `issues/solved/0001/` and `issues/solved/0002/` recreated from the
  `docs/CHANGELOG.md` descriptions (demo top-edge `(19, 23)` could not move up;
  right-edge `(39, 13)` could not move right). Their snapshots were lost with
  the deletion, so only the notes are restored — the numbers are what matter for
  non-reuse.
- The reused capture is renumbered `issues/0001` → `issues/0003` (its `issue.md`
  header updated), the next number once 0001/0002 are reserved.

Verified: `issue_number_names` now scans to next = 4.

---

## 2026-10-06 — Solved issues are archived; issue numbers are never reused

### game: reserve issue numbers across the `issues/solved/` archive

A capture after deleting a solved issue reused its number: `next_issue_number`
was one past the highest name *currently* in `issues/`, so removing the
highest-numbered (or only) issue made the next capture take that number again.
Issue numbers are references — `docs/CHANGELOG.md`, tests, and notes point at
them — so reusing one silently repoints those references.

- **Policy.** Solved issues are now moved to `issues/solved/` instead of
  deleted, so the record of an assigned number survives. `issues/README.md`
  updated; `issues/solved/README.md` documents the archive.
- **Numbering.** New `issue_number_names(&issues)` gathers candidate names from
  both `issues/` and `issues/solved/`; `create_new_issue` feeds them to
  `next_issue_number`, which stays `max + 1`. `next_issue_number`'s doc now
  states the caller must include archived numbers, and its old "smallest unused"
  wording is corrected to "one past the highest".
- **Tests.** `archived_issue_numbers_are_still_reserved` builds `issues/0001`
  plus `issues/solved/0002` and asserts the next number is `3`; it fails against
  the previous top-level-only scan (which returned the reused `2`).

Verified: `cargo test -p game --lib` 309 passed / 6 ignored.

---

## 2026-10-06 — Re-seed each built-in map's floor to its own board (issues 0001/0002)

### game: built-in maps re-derive their floor slab; AGENTS debugging discipline

Issues 0001 and 0002 were the same bug at different edges: the player walked to
the demo board's top edge (`(19, 23)`) and couldn't move up, and to the right
edge (`(39, 13)`) and couldn't move right, with no visible reason.

`Game::new` seeds the floor slab for the *terminal-derived* board
(`terminal_width / 2 × terminal_height`). Built-in maps then override
`board_size` (demo 40×24, racetrack/hallways 48×26, numbered-boxes 20×20)
without re-deriving the slab, so on a wide terminal (the captures were
353×62) the floor stayed 176×62. The renderer paints the floor for every
occupied terrain column, while movement is gated by `square_is_on_board(board_size)`
— so walkable-looking floor was drawn past the edge and then silently refused.
On a narrow terminal the mismatch inverts: part of the board is void.

- **Re-seed on map setup.** Added `Game::seed_board_floor_for_current_board`
  and call it right after each built-in map sets its `board_size`, so the slab
  always matches the board. `seed_board_slab` only rebuilds the `z = -1` layer,
  so placed geometry is untouched.
- **Harden recipes.** `apply_map_file` now seeds the default floor for a
  recipe's board before honoring `clear_floor`, so a recipe that shrinks the
  board can't inherit the terminal slab either.
- **Snapshot.** A bare map's slab is now the full board rect, so snapshots omit
  the (previously always-present) `floor_cells` override.
- **Tests.** `built_in_maps_seed_the_floor_to_their_board` checks every
  built-in across a mismatched terminal; `demo_map_has_no_floor_past_its_edges`
  pins the two reported coordinates; `flat_built_in_map_is_the_default_floor`
  asserts the compact serialization.
- **AGENTS.md.** Added a repo "Debugging discipline" section: data before
  code, reconnoiter `git diff`/CHANGELOG and fixtures first, state one
  falsifiable invariant, and group numbered reports.
- Deleted the solved `issues/0001` and `issues/0002`; re-blessed the local
  (gitignored) `snapshot/` fixture now that its floor is board-sized.

Verified: `cargo test -p game` green; `snapshot_tool diff snapshot/` OK.

---

## 2026-10-06 — Fix one-keypress input lag from the pausable reader

### game: read input unbuffered so `poll` and `read` agree

Follow-up to the Ctrl-P capture work. Holding an arrow and then switching
direction applied the *previous* direction one step late.

`PausableInput::read` polled the tty fd for readability but read through the
buffered `std::io::stdin()`. Termion parses a multi-byte key in two reads (2
bytes, then the tail), and `Stdin`'s `BufReader` had already drained the tail
into user space, so `poll` saw an empty kernel buffer and the loop never drained
the buffer. The sequence completed only when the next key made the fd readable —
delaying every arrow/function/mouse sequence by one keypress.

Read directly from the fd with `libc::read` (retrying `EINTR`, `Ok(0)` on EOF)
so `poll` and the read observe the same buffer. New regression test writes a
whole `ESC [ A` "Up" sequence into a pipe and asserts termion yields `Key::Up`
without a follow-up key; it fails against the buffered read.

Verified: `./run-tests` 613 passed / 9 skipped.

---

## 2026-10-06 — Ctrl-P files live snapshots as numbered issues with a typed note

### game: bind capture to Ctrl-P; auto-create a numbered issue and edit its note

`p` was too easy to fat-finger, and a capture still required exiting the game,
making an issue directory, copying the snapshot in, and hand-writing a note.

- **Hotkey.** `SNAPSHOT_KEY` is now `Key::Ctrl('p')`.
- **Issue per capture.** `create_new_issue` scans `issues/` for purely numeric
  names, takes max+1, and creates `issues/NNNN/snapshot/` plus a templated
  `issue.md` (number, map, UTC date, Description section). `write_snapshot_to`
  writes the three snapshot files into a given directory; `next_issue_number`,
  `civil_from_days`, and the template are unit-tested.
- **Editor.** On capture the game pauses, drops its raw-mode/alternate-screen
  writer to restore the terminal, runs `$VISUAL`/`$EDITOR` (fallback `vi`) on
  the note, then recreates the terminal, forces a full repaint, and resumes.
  The suspended wall time is added to the logical-time epoch so the world clock
  and animations stay continuous instead of jumping.
- **Input reader parking.** Spawning an editor while the background input
  thread is blocked reading the tty would split keystrokes between them. The
  reader (`PausableInput`) now polls stdin with `libc::poll` (new `libc`
  dependency) and parks on a `Condvar` while `InputPause` holds it, with a
  parked-handshake before the editor starts; `Screen::force_redraw` repaints
  after the terminal is rebuilt.
- README snapshot section updated; the repo-root `snapshot/` directory remains
  for `snapshot_tool` and manual dumps.

Verified: `./run-tests` 611 passed / 9 skipped.

---

## 2026-10-06 — Screen-space UI layer; FOV border stops rotating with the view

### game: add a screen-space `UiLayer` and move the FOV border into it

The FOV border rotated with the player's view because it was authored in
player-relative world squares and projected through `Screen`'s camera
(`rotation`). There was no UI layer to put it in — one `Screen` owned both the
framebuffer and the camera. This adds the missing layer.

- **`terminal_rendering::ui_layer::UiLayer`.** A character-resolution glyph
  grid in the same frame as `Screen`'s buffer (origin top-left, y down) with no
  camera attached. Cells start `Glyph::transparent_glyph()`; `composite_onto`
  skips transparent cells and `drawn_over`s the rest, so opaque UI overwrites
  and transparent UI leaves the world pass byte-for-byte untouched. Draw
  helpers (`draw_glyph`, `draw_double_glyph`, `draw_string`) take screen
  character/square coordinates and clip off-screen.
- **Frame order.** `Graphics` owns the layer (`clear_ui` / `ui_layer` /
  `composite_ui`). `update_screen_from_draw_buffer` now fills the world pass,
  clears and draws UI, composites it over `screen_buffer`, then draws the
  debug overlays (still topmost) and `display`s.
- **FOV border.** `graphics/fov_border.rs` paints into the UI layer, positioned
  by screen offset from the player's screen square, choosing glyphs from screen
  axes and ignoring `screen.rotation()`. Output is unchanged at rotation 0 and
  no longer turns under q/e. New `border_is_independent_of_camera_rotation`
  test compares the layer byte-for-byte across all four rotations.
- `snapshot/` re-blessed: it was captured at `rotation_quarter_turns: 3`, where
  the old border had its decorated top edge on a side.

Full suite green: game 300 passed / 6 ignored (26 in the playground bin),
terminal_rendering 153 passed / 1 ignored; `snapshot_tool diff snapshot/` OK.

---

## 2026-10-04 — Voxel-grid board, data-defined maps, and the `space-cubes` demo map

### game: voxel-grid board + JSON map recipes + `space-cubes` map

Turns the board into an explicit voxel grid and recreates the deleted
`cube_iso` demo as a data-defined map.

- **Voxel-grid board.** `Terrain` gains `fill_floor_rect` / `clear_floor` /
  `floor_squares` / `occupied_squares` / `slab_voxels`; the `z = -1` floor is a
  convenience a map opts into. Void renders as starfield and blocks movement.
  Starfield now paints by occupancy, not the board rectangle.
- **Walkability by surface altitude.** A move is allowed if the destination has
  ground and is not *higher* than the player's current surface (derived from the
  column, so it follows the player down steps). On floor maps a block is a step
  up → still a wall, so existing gameplay is unchanged. Void is blocked.
- **Altitude-aware sight.** `Game::fov_blockers` only counts columns whose top
  rises above the player, so the player can see across a cube top it is on.
- **Snapshot.** `floor_cells` records the `z = -1` floor only when it differs
  from the default full rect; legacy snapshots load the full floor.
- **JSON map recipes.** `game/map_file.rs`: `maps/<name>.json` is a list of
  `cuboid` / `column` / `voxel` / `cube_side_platforms` / floor ops plus board
  size, sight radius, and player start; `set_up_map_by_name` prefers a recipe
  and falls back to the built-ins. Board size is now owned by the map, not the
  terminal; `do_everything`'s per-map terminal clamp is gone and the built-in
  maps (`demo`, `racetrack`, `hallways`) set explicit boards.
- **`space-cubes` map.** `maps/space-cubes.json` + `maps/space-cubes.sh`
  recreate the demo: four 10×10×10 cubes, their south staircases and east/west
  ledges, player on the first cube top, real void between.
- Deferred gravity/falling documented in `ROADMAP.md`.
- `docs/VOXEL_WORLD_PLAN.md` records the work plan and status so it can be
  resumed after an interruption.

Verified: workspace tests green (new terrain/walkability/map-file/snapshot/
space-cubes tests); `snapshot_tool diff snapshot/` still matches.

---

## 2026-10-04 — Finish the `cube_iso` port (phases 4/6, verify) and delete the demo

### game: floating-entity altitude, height tooling, ported tests; remove cube_iso

Completes `docs/CUBE_ISO_PORT.md`:

- **Phase 4 — floating-entity altitude.** `DeathCube`/`FloatingHunterDrone`
  gain a static `altitude` (voxels, default 0), snapshotted as `altitude`.
  A non-zero-altitude entity is kept out of the planar draw buffer and
  composited by `Graphics::overlay_floating_entities_at_altitude` at its
  shifted screen square (FOV-gated, no ground-level ghost). Altitude 0 is
  byte-identical to before.
- **Phase 6 — tooling.** `snapshot_tool heights <dir>` prints a loaded map's
  per-column top altitude; `map_diagram` already prints heights. Demo HUD/CLI
  dropped with the crate.
- **Verification.** Ported tests: `checker_light` 3-square parity,
  `terrain_fog` monotonicity/floor, painter-order regression (a nearer column
  overwriting a farther wall), and the projection/altitude tests added earlier.
- **Deletion gate.** Removed `cube_iso/` from disk and from the workspace
  `members`; statuses in the port doc are now `ported`/`native`/`deferred`/
  `testbed-only` with no `pending` left. The doc is marked Done.

Verified: full workspace tests green; `snapshot_tool diff snapshot/` still
matches.

---

## 2026-10-04 — Port phase 3: terrain materials (`cube_iso`)

### game: per-column terrain materials, checker tops, wall gradient, fog (cube_iso port phase 3)

- `TerrainMaterial { Floor, Tint(RGB8) }` stored per column in `Terrain`
  (overrides only; defaults derived from whether a column is built up).
  `place_solid_column_with_material` / `set_terrain_material` choose a tint at
  creation; `place_block` keeps its legacy look. `set_up_terrain_demo` uses
  several tints.
- `Graphics::load_screen_buffer_from_terrain`: fully-visible top faces get the
  material as their **background** only (block/piece/player glyphs untouched);
  `Floor` resolves to the existing board pattern (flat boards unchanged), a
  tint uses the 3-square `(x,y,z)` checker. Walls use a base→tint gradient.
  Terrain and walls are depth-fogged; `Floor` is not, so the board reads as
  before. Partially-visible tops keep their existing shadow rendering.
- Only exactly-one-voxel columns draw the flat block glyph now
  (`single_height_block_squares`); taller columns render as material, so their
  tops are no longer hidden by the block fill.
- Snapshot: `materials` (`[x, y, r, g, b]`, `Floor` encoded as `-1` color),
  defaults re-derived on load.
- The demo's warm-ledge/standoff-hue system is intentionally dropped (a tint is
  chosen at creation); the bright rim is not ported.
- Tests: default material derivation, override serialization, red-tint top, and
  the existing raised-terrain/flat-gate/snapshot round-trip tests.

Verified: workspace tests green; `snapshot_tool diff snapshot/` still matches.

---

## 2026-10-04 — Port phase 5: view rotation (`q`/`e`) (`cube_iso`)

### game: bind q/e to view rotation; quit on Esc/Ctrl-C (cube_iso port phase 5)

- `Game::rotate_view(quarter_turns)` rotates `Screen::rotation`; the FOV cache
  is rotation-independent, so no invalidation needed.
- `InputMap`: `q`/`e` rotate counter-clockwise/clockwise; quit moved from `q` to
  `Esc`/`Ctrl-C`. Movement is already screen-relative, so it follows the view.
- Test: `q` then `e` returns to the starting quarter turn; `Esc` quits.
- Docs updated: phase 5 + projection/rotation inventory rows marked ported.
  The optional `DebugOverlayFlags` facing marker is not added.

---

## 2026-10-04 — Port phase 2: z projection + forward terrain column pass (`cube_iso`)

### game: render raised terrain with a z-forward column pass (cube_iso port phase 2)

Second step of the `cube_iso` port (`docs/CUBE_ISO_PORT.md`). Adds the visual
altitude layer while keeping the flat renderer byte-for-byte:

- `Screen::world_square_and_altitude_to_screen_buffer_square` — altitude shifts
  a square up one row per voxel, independent of view rotation (projection P's z
  term). Unit-tested upright and under rotation.
- `Terrain::columns` / `max_top_altitude` expose the render walk and the gate.
- `Graphics::load_screen_buffer_from_terrain` — a painter-sorted (far-to-near)
  forward column pass drawing top faces, camera-facing walls, and the slab edge.
  Top faces reuse the FOV/draw-buffer lookup, so visibility, partial shadows,
  and entity overlays still apply; walls use a solid placeholder color until the
  material phase.
- `Game::update_screen_from_draw_buffer` picks the pass only when
  `max_top_altitude() > 1`, so flat/block-only boards keep the legacy inverse-FOV
  path. On a raised board the legacy inverse composite still runs underneath the
  pass, preserving portal views of the floor and entities (its per-cell
  `drawn_over` compositing) and the starfield `drawn` contract; only the raised
  geometry is not yet re-projected through portals.
- Tests: raised column draws its top three rows up with a wall below; a
  single-height block still renders at its flat square.
- `map_diagram` now prints terrain height: `.` bare board/void, `#`
  single-voxel block, digits for taller columns (mod 10).

Verified: workspace tests green; `snapshot_tool diff snapshot/` still matches.

---

## 2026-10-04 — Port phase 1: terrain/voxel data model (`cube_iso`)

### game: add voxel/altitude terrain model (cube_iso port phase 1)

First step of the `cube_iso` port (`docs/CUBE_ISO_PORT.md`), data model only —
no rendering change, so the flat gate holds.

- New `utility` types `WorldVoxel`/`WorldPoint3`/`VoxelSet`.
- New `game/terrain.rs`: a `VoxelSet` + per-column top cache with
  `place_voxel` / `place_solid_column` / `is_solid_at` / `height_at` and a
  **materialized board slab** (one voxel per on-board square at index `-1`, top
  surface altitude 0). The slab is regenerated from the board size, not
  serialized.
- Folded blocks into the voxel set: removed `Blocks.blocks`; `place_block` is
  now a one-voxel column and `Game::block_squares()` (solid at altitude 0) is
  the gameplay/LOS query. All render/FOV/diagram call sites use it, so flat
  output is byte-identical.
- Snapshot: emit sorted `voxels` (`[x,y,z]`, slab excluded); still read the
  legacy `blocks` field and load each as a single-height column. Loader re-lays
  the slab for the captured board size.
- Added `Game::set_up_terrain_demo` and terrain/snapshot round-trip + legacy
  migration tests.
- `CUBE_ISO_PORT.md` gained an "Environment model" section recording what the
  voxel layer owns (terrain solidity/altitude) versus what it does not (portal
  topology, 2D FOV, single-surface gameplay), plus the invariants that hold
  until full 3D occlusion.

Verified: workspace tests green; `snapshot_tool diff snapshot/` still matches.

---

## 2026-10-04 — Record the `cube_iso` porting checklist and plan

### docs: add `CUBE_ISO_PORT.md` (inventory + phased plan + deletion gate)

The `cube_iso/` prototype has reached the point where its z/altitude rendering
should move into the main game rather than keep growing its own HUD and debug
surface. New `docs/CUBE_ISO_PORT.md` is the hub for that:

- **Decisions** captured from planning: rendering z first; extend the native
  `Glyph`/`Screen` path (not the `Frame`/`DrawableGlyph` stack, which has an
  `Option`-color bleed in `Frame::raw_string`); FOV/portals stay 2D on the top
  surface; `q`/`e` reuse `Screen::rotation`; voxel-set terrain with blocks as
  single-height columns; flat board rendered as a floating slab; static entity
  altitude; `cube_iso` kept as a testbed until the port completes.
- **Phased plan:** data model -> z projection + forward column pass (flat-gated)
  -> materials -> floating-entity altitude -> view rotation -> tooling.
- **Inventory (A–F):** every demo feature with a status (`native`, `pending`,
  `ported`, `testbed-only`, `deferred`) and its game target, so progress is
  visible and the demo can be deleted once no `pending` rows remain.
- **Deletion gate:** remove `cube_iso/` only when nothing is left to port and
  the intentionally-dropped/deferred items are acknowledged.

Rule recorded in the doc: flip a status in the same commit that ports it, with
the usual `CHANGELOG.md` entry.

---

## 2026-09-29 — Bundle the game's fonts locally and verify coverage

### game: collect-fonts.sh bundles the fallback chain; cover mode verifies it

The game reaches into several fallback fonts. New tooling collects exactly the
fonts it needs into a gitignored local dir and checks nothing is missing:

- `floating_square_debug cover --dir DIR <chars…>` loads the fonts under DIR in
  filename order and reports, per glyph, the first font that contains it — or
  `MISSING` (fontdue `has_glyph`). TSV on stdout, summary on stderr. This is the
  missing-render check.
- `scripts/collect-fonts.sh` resolves the ordered fontconfig chain
  (`fc-match -s '<family>'`), truncates it at the last font that renders any
  glyph in the set (default; `--chain=full` copies the whole chain,
  `--chain=used` only the renderers), copies the files into `local-fonts/` as
  `NNN-<family>-<name>` (order-preserving, content-deduped), writes
  `MANIFEST.tsv`, then runs `cover` over the copy and exits non-zero if any
  glyph has no renderer. Extra future symbols via args or `--glyphs-file`;
  `--dry-run`/`--clean`; `--family` default `CaskaydiaMono Nerd Font`.
  `local-fonts/` is gitignored (fonts are copied for local use only).

Verified with a fake `fc-match` shim over real fonts: needed/full/used modes,
missing-glyph detection (exit 1), and dry-run.

Full workspace suite green.

---

## 2026-09-29 — `glyph-fonts.sh` queries fontconfig with the terminal family

### scripts: make glyph-fonts.sh family-aware

The report asked `fc-match ':charset=<U+XXXX>'` *without* the configured
family, so fontconfig answered with its default (sans) and credited DejaVu /
Noto Sans for glyphs the terminal's own font actually renders (e.g. block
elements, braille, ASCII pieces). Now it resolves the primary family once
(`fc-match -f '%{family}' '<family>'`) and queries
`'<family>:charset=<hex>'`, exactly as a fontconfig-based terminal does:
a result whose family differs from the primary is marked `fallback`, and the
summary splits configured-font vs fallback glyphs. New flags: `--family`
(default `CaskaydiaMono Nerd Font`, the author's terminal), `--files` (font
path), `--all` (ranked candidates). The no-`fc-match` path still uses
`floating_square_debug which-font` and marks status unknown.

Verified with a fake `fc-match` shim: ASCII -> primary, `❶` -> DejaVu
(fallback), `◾` -> Noto Color Emoji, and both `--files`/`--all`.

Full workspace suite green.

---

## 2026-09-29 — `scripts/glyph-fonts.sh`: the font behind every game glyph

### game: glyph vocabulary + `scripts/glyph-fonts.sh` font-fallback report

The game draws many glyphs its configured font lacks (e.g. `❶`, `◾`), so the
terminal renders them from a fallback. New tooling shows exactly which font
wins for each:

- `terminal_rendering::renderable_block_glyphs()` — the block-family render
  vocabulary, moved out of the debug tool so it has one source of truth.
- `game::glyph_vocabulary::game_glyph_vocabulary()` (behind `debug-tools`)
  gathers every character the game can draw from the real sources: block
  families, braille, angled blocks, arrows, move markers, chess pieces, widget
  digits, floor arrows, starfield/debug markers. `glyph_vocabulary` is a new
  debug binary that prints it (`U+XXXX <char>`); it also accepts chars /
  `U+XXXX` args.
- `scripts/glyph-fonts.sh` feeds those codepoints to the local font stack
  (`fc-match ':charset=<U+XXXX>'` on Linux; else `floating_square_debug
  which-font`), lists each glyph's font, and summarizes by font.

On this machine it confirms the earlier finding: the block/braille/arrow
vocabulary resolves to DejaVu Sans, and the two-digit enclosed digits resolve
to a color-emoji fallback.

Full workspace suite green: game lib 270 passed / 6 ignored, terminal_rendering
145 passed / 1 ignored, utility 103 passed / 1 ignored.

---

## 2026-09-29 — Keep demo widgets inside the fallback-covered 1–10

### game: keep set_up_test_map widgets within 1-10; note fallback coverage

fontconfig picks DejaVu Sans as the fallback for the negative circled digits,
and DejaVu covers 1-10 (`❶`–`❿`) but not 11-20 (`⓫`–`⓴`) or zero. The
`set_up_test_map` demo placed `Widget(13)` (`⓭`), which would tofu there, so it
now uses `Widget(8)`. `Widget::new`'s comment records the coverage and points
at `floating_square_debug which-font`; the `numbered-boxes` map already uses
1-10 only.

Full workspace suite green.

---

## 2026-09-29 — `which-font` finds the terminal's glyph fallback

### floating-square-debug: add a which-font mode

Scan font directories (`--dir`, else per-OS defaults) and list which installed
fonts contain the requested characters, sorted by coverage; `.ttc` collections
are resolved by trying face indices. Complements `pixels`: when the configured
font lacks a glyph the terminal draws it from a fallback font, and this finds
the candidates (on Linux, `fc-match -s ':charset=<U+XXXX>'` gives the OS's
first pick). Confirmed against the provided Cascadia Code: it carries
`⬤ ● • ·` but not `❶ ①`, which DejaVu Sans does.

Full workspace suite green: game lib 270 passed / 6 ignored, terminal_rendering
145 passed / 1 ignored, utility 103 passed / 1 ignored.

---

## 2026-09-29 — Analytic braille dots get gaps; Cascadia Code coverage noted

### terminal_rendering: braille dots with gaps; record Cascadia Code coverage

The coverage oracle modelled each braille dot as its whole slot, so a full
`⣿` rendered as solid vertical bars in the analytic panes. Dots now use a
smaller vertical extent (half-height 0.1, chosen never to land on the HX×SY
sample lattice), so the analytic view shows the real 2×4 dot grid; the
rects-vs-filled parity test stays green.

A Cascadia Code copy became available, and
`floating_square_debug pixels --font .../CascadiaCode-Regular.ttf` shows it
contains the falling-circle sequence (`⬤ ● • ·`), block elements, and braille,
but **not** the enclosed digits (`①` U+2460, `❶` U+2776, `⓫` U+24EB,
`⓿` U+24FF): those are drawn by the terminal's fallback font, which is how a
geometric codepoint can come back as a color-emoji square. The falling
animation deliberately uses only glyphs Cascadia itself carries.

Full workspace suite green: game lib 270 passed / 6 ignored, terminal_rendering
145 passed / 1 ignored, utility 103 passed / 1 ignored.

---

## 2026-09-29 — Widgets use filled circled digits

### game: render widgets with negative (filled) circled digits

The widgets (pushable numbered boxes) used the positive circled digits
(`①`, `②`, …) — an outline circle with a hole. They now use the Unicode
**negative/filled** circled digits, a solid disc with the numeral knocked out:

- `⓿` zero (U+24FF);
- `❶`–`❿` 1–10 (U+2776–277F, Dingbat set);
- `⓫`–`⓴` 11–20 (U+24EB–24F4, Enclosed Alphanumerics set).

All are `Emoji_Presentation=No` (checked against Unicode 16.0 `emoji-data.txt`
and pinned by a test), so they stay monochrome text. Note the 11–20 set is not
in every font (DejaVuSans lacks it; the `numbered-boxes` map only uses 1–10);
verify a font's coverage with
`floating_square_debug pixels --font <path> U+24EB`.

Full workspace suite green: game lib 270 passed / 6 ignored, terminal_rendering
145 passed / 1 ignored, utility 103 passed / 1 ignored.

---

## 2026-09-29 — Filled-circle falls, and in-repo glyph-pixel debugging

### game: fall as filled circles into the void; add glyph-pixel debugging tools

The first cut of the falling-box animation used braille and was tuned blind:
the coverage oracle panics on braille and geometric shapes, and
`floating-square-debug` could not draw either, so there was no way to see the
actual glyphs. Fixed by changing the animation and building the missing
debugging ability.

**Animation.** `FallingBoxAnimation` now steps through the text-presentation
filled circles `⬤ ● • ·` (U+2B24/25CF/2022/00B7) over 600 ms, fading to black,
and plays at the **off-board square** the box would have landed on — so the box
behind it slides into the edge square with no overlap, and it reads as dropping
into the void. The glyph sequence and color are pinned by tests.

**Debug ability (in-repo):**
- `terminal_rendering::emoji_presentation` embeds the Unicode 16.0
  `Emoji_Presentation` ranges with `char_is_emoji_presentation`. This is the
  bug class that made `◾` (U+25FE) render as a gray emoji square; the falling
  glyphs are now asserted text-presentation.
- The coverage oracle (`glyph_filled`/`glyph_rects`) now models braille, so the
  `glyphs` table and panes no longer panic on the line-drawing vocabulary.
- `floating-square-debug pixels [--font P] [--size N] <chars…>` rasterizes
  arbitrary characters from a real font file (new `fontdue` dependency, dev
  tool only) and prints the true pixel shape beside the analytic view, with an
  `Emoji_Presentation` warning. This is how glyphs the oracle does not model
  are inspected, using the caller's own font.

Full workspace suite green: game lib 269 passed / 6 ignored, terminal_rendering
145 passed / 1 ignored, utility 103 passed / 1 ignored.

---

## 2026-09-29 — `numbered-boxes` map, capped push chains, boxes fall off the edge

### game: add the numbered-boxes map with pushable boxes that fall off the edge

New map `--map numbered-boxes` (also `maps/numbered-boxes.sh`): a fixed 20×20
board with the player at `(10,10)` and ten pushable numbered widgets scattered
around — including a vertical triple that is exactly the longest chain the
player can shove. `do_everything` clamps the terminal to ≥40×20 for it, like
`racetrack`.

The widget push machinery (`try_push_grid_entity`) gained two rules:

- **Max three in a row.** The recursive push now carries a budget
  (`MAX_GRID_ENTITIES_IN_A_PUSH_CHAIN = 3`); an occupied square with no budget
  left refuses the push, so a fourth box in the row blocks the step. Because
  moves happen on the unwind, a refused push leaves the board untouched.
- **Falling off the edge.** When the destination is off-board and the pushee
  is a widget, it is removed and a `FallingBoxAnimation` starts on the edge
  square it left; the rest of the chain then shifts forward and the player
  advances. (Previously the widget was silently deleted with no animation.)
  The animation draws a solid braille square shrinking toward a dot over
  700 ms, so it reads as dropping away into the distance.

Widgets keep their existing enclosed-digit rendering; no new entity type or
snapshot fields were needed.

Full workspace suite green: game lib 266 passed / 6 ignored, terminal_rendering
142 passed / 1 ignored, utility 103 passed / 1 ignored.

---

## 2026-09-28 — Static dodgerblue FOV border

### game: draw a decorative border one square outside the player FOV

The FOV edge to the rest of the screen is now framed by a static border
(`crates/game/src/graphics/fov_border.rs`), drawn in the black ring at Chebyshev
distance `player_sight_radius + 1` so it never covers board contents:

- full-block capitals/bases at the four corners (top and bottom of the side
  pillars);
- inner-half shafts down the left/right sides (`▐` / `▌`);
- inner-half top/bottom beams (`▄` / `▀`), with a centred outer-half run on the
  top edge of length `2·(radius/3)+1` (≈ 1/3 of the FOV diameter, odd so it is
  symmetric);
- dodgerblue (`named_colors::DODGER_BLUE = (30,144,255)`) on black only.

Pure function of `(player square, radius, camera)` → no animation/scrolling, and
`test_headless_frames_are_byte_identical` stays green. Drawn after the FOV
composite and starfield, only while the player is alive. Tests cover the ring
geometry/colors, the 1/3 centre run, and axis symmetry. Verified on the live
`snapshot/`: corners `█`, top centre `▀` / flanks `▄`, bottom `▀`, sides
`▐`/`▌`, all fg(30,144,255) bg(0,0,0).

Full suite green (556 passed / 9 skipped; 296 with debug-tools).

---

## 2026-09-28 — Minimizer writes a final screen.txt for visual review

### snapshot_tool: emit `game_state.json` + `screen.txt` beside the minimized JSON

`minimize <dir> X Y <out.json>` now also writes a loadable snapshot directory at
`<out-dir>` (the out path with `.json` stripped): `game_state.json` and
`screen.txt`, the final render at the captured world time. So the result can be
eyeballed (`cat`/open `screen.txt`) or re-loaded with `render`/`explain`/`diff`
without any manual copying. For the touching-death-square issue this regenerates
`issues/touching-floating-square-background/minimized/` (`game_state.json` +
`screen.txt`; `snapshot_tool diff` confirms they match). New test
`minimize_writes_screen_txt_next_to_the_json`.

Full suite green (553 passed / 9 skipped; 293 with debug-tools).

---

## 2026-09-28 — Generalize the snapshot minimizer; minimize the touching-death-square bug

### snapshot_tool: anchor the minimizer on a rendered cell, not only FOV partials

The minimizer (`snapshot_tool minimize`) could only anchor on an
`OUT_OF_SIGHT`-partial FOV square, so it refused the touching-death-square
artifact (a fully-visible player cell made wrong by a remapped floating square).
`ArtifactAnchor` now records the captured rendered cell — both halves'
characters and colors — plus the FOV visibility identity when one exists;
`artifact_present_at` requires the rendered cell to match exactly (and the FOV
identity to survive for partial anchors). `derive_artifact_anchor` no longer
requires a partial; it errors only for out-of-FOV/out-of-bounds cells, and
`anchor_for_relative_square` captures from the current render.

Result: the touching issue reproduces and minimizes to **one death cube + one
portal**. `issues/touching-floating-square-background/minimized/` (+
`minimized.json`): player (47,29), zero-velocity cube (53.2727,17), portal
`(53,17) E → (47,29) N`. The portal remaps the cube's drawable onto the player's
square; the arrow `drawn_over` then fills the left half's transparent bg with
the below drawable's solid color (left char bg = death color, right char a
death lower-block). Root cause recorded in the issue: `TextDrawable` over
`PartialVisibilityDrawable` compositing. Tests updated for the new anchor
(`derive_anchor_captures_fully_visible_cell`,
`minimize_errors_on_out_of_bounds_cell`).

Also corrected the issue's reproduction note: the earlier "not reproducible"
claim was wrong — the death cube is adjacent *through portal geometry*, not in
absolute space.

Full suite green (553 passed / 9 skipped; 292 with debug-tools).

---

## 2026-09-28 — Starfield inside the FOV; doc hygiene; repro attempts

### game: starfield draws only FOV-visible off-board void; doc cleanup

**Starfield mask was inverted.** `Starfield::draw` skipped off-board cells whose
relative square was in the FOV, so stars appeared *outside* the sight radius and
the void *inside* the FOV stayed black — the opposite of
`issues/starfield-visibility.md`. The discriminator is not visibility but
whether the FOV composite *drew* the cell. Now
`Graphics::load_screen_buffer_from_fov` returns the set of screen squares it
filled, `draw_starfield` takes that set plus the FOV, and a star is drawn only
for an off-board cell that is FOV-visible and undrawn. Portal-view floor (drawn
into off-board screen cells) is still left alone; `fov == None` (dead player)
decorates the whole void. Verified on `leftover-portal-.../snapshot`: all stars
are off-board-in-FOV, none outside. Tests replaced
(`stars_only_inside_the_fov_over_undrawn_void`,
`stars_are_not_drawn_where_the_fov_composite_drew`).

**Doc hygiene.** Deleted the resolved issue records per `issues/README.md`:
`starfield-visibility.md`, `starfield-on-top-of-portal-view/`,
`fov-budget-optimization-cant-see-through-portal/` (budget removed).
`black-*` kept as design records (referenced by ROADMAP). Fixed stale anchors in
`docs/PERFORMANCE.md`/`docs/ROADMAP.md` and the outdated "no depth cap" note.
Softened the depth bound to "≤ radius + 1 in every configuration tested" and
added a randomized check over 100 portal layouts at radius 2..6
(`test_portal_recursion_depth_is_bounded_by_sight_radius`).

**Reproduction attempts** recorded in the two remaining bug issues:
`touching-floating-square-background` is absent from its snapshot (nearest death
cube 6.03 away); a synthetic overlapping-cube repro shows the whole left
character background taking the death color. `leftover-portal-...` is absent
from its snapshot (0 red-tinted cells up-right), matching the issue's own note.

Full suite green (553 passed / 9 skipped).

---

## 2026-09-28 — Remove the cumulative budget; the sight radius is the one dial

### fov: delete FovOptions/cumulative_radius_budget; add a sight-radius override

The budget was meant to be the radius, and after the depth-bound and artifact
corrections it had become a second radius plus a per-hop crossing gate. Its
default (`PLAYER_SIGHT_RADIUS`) was a no-op, and its only remaining effect was to
shrink the view while running an artifact-prone gate. Removed:

- `FovOptions`, `cumulative_radius_budget`, the `remaining_radius`/`spent`
  accumulator and the gate; `max_extent` is now always `radius`.
- The `_with_options` FOV entry points and `Game::set_fov_cumulative_radius`.
- `--fov-budget` / `--no-fov-budget` (`FovToggles::cumulative_radius_budget`).

Replaced by a real radius override: `Game::set_player_sight_radius` /
`player_sight_radius` (clears the FOV cache), `--fov-radius <n>` on the binary,
and `--radius=<n>` on the profiling harness. Default behavior is unchanged,
because the old default was already the no-op case. Racetrack FOV with the dial:
0.60 / 2.3 / 8.6 ms at R=4 / 8 / 16.

Tests: dropped the budget-specific regressions
(`test_cumulative_budget_keeps_a_distant_portal_window_open`,
`test_budget_does_not_black_out_the_outer_fov_through_a_portal`,
`test_budget_at_sight_radius_does_not_black_out_a_portal_hallway`,
`test_fov_cumulative_budget_is_a_fidelity_dial`), kept
`test_portal_recursion_depth_stays_near_the_sight_radius` on the plain API, and
added `test_fov_sight_radius_override_changes_the_view_and_clears_the_cache`.
Full suite green (551 passed / 9 skipped; 290 with debug-tools). PERFORMANCE.md
records the removal.

---

## 2026-09-28 — Portal recursion depth is bounded; cost is exponential in the radius

### docs: correct the FOV recursion depth/work framing in PERFORMANCE.md

Measured the recursion depth directly with `FovTrace` and found the earlier
"unbounded / only arc narrowing terminates" framing was wrong. Along a path the
apparent image strictly advances (a deeper frame inherits the parent's
`starting_step_in_fov_sequence` and starts past the near field) and each frame
scans only `radius` squares, so **depth ≤ radius + 1**; a portal on the player's
own square supplies the extra "zeroth" hop. At radius 5: three north portals to
one common exit → depth 1, a portal north → 5, a portal on the player's own
square → 6.

So the frame-time driver is the number of **paths**, not depth. Racetrack FOV
scales ~4.5x per +4 radius (0.42/1.8/8.2 ms at 4/8/16), i.e. exponential in the
radius. Two consequences recorded in `docs/PERFORMANCE.md`:

- Depth caps are not a useful perf lever; path/node count is.
- The relative-radius budget is a *work* cap, and because the gate only fires
  when `budget < radius`, the default `budget == radius` is a no-op. Dominance
  pruning (approach C) is now framed as the preferred cap-free fix: it attacks
  the exponential path count with no fidelity loss.

New regression `test_portal_recursion_depth_stays_near_the_sight_radius` pins
the measured depths. Full suite green (554 passed / 9 skipped).

---

## 2026-09-28 — Budget must not prune inside the sight radius

### fov: only gate portal recursion when the budget is below the sight radius

Follow-up to the two FOV fixes above, from the live `snapshot/` infinite portal
hallway (player (18,20)). The cumulative accumulator is a per-hop *path* cost,
not apparent distance: through the hallway's parallel portals it grows about
twice as fast as the apparent image. Gating crossings at `budget == radius`
therefore exhausted the 16-square budget after ~half the apparent distance —
rel 7..16 rendered black while rel 4..6 and the adjacent column stayed visible.

The gate is now active only when the budget is tighter than the sight radius
(`budget < radius`). At or above the radius the sub-view is legacy, because
`max_extent = min(radius, budget)` already caps apparent reach; the default
budget (16) therefore no longer changes rendering at all. The budget stays a
fidelity/perf dial for smaller values (8 → 1.8 ms/FOV, 4 → 0.42 ms, vs 8.3
unbudgeted on racetrack).

`test_fov_cumulative_budget_is_a_fidelity_dial` updated: budget ≥ radius equals
unbounded; 8 and 4 differ. New regression
`test_budget_at_sight_radius_does_not_black_out_a_portal_hallway` builds the
snapshot's portal window (the live `snapshot/` is gitignored) and asserts the
budgeted view matches legacy at every apparent distance inside the radius; it
fails on the old gate at rel(0,7). Full suite green (553 passed / 9 skipped).

---

## 2026-09-28 — Fix through-portal FOV clipping and clip the starfield to the FOV

### fov: keep the through-portal window open; clip starfield to FOV

Two related "player field of view" defects, both reproducible from the planted
issue snapshots.

**Through-portal sight.** `issues/fov-budget-optimization-cant-see-through-portal/`
(snapshot_2: player at (61,42), portal directly north at (61,50)/(61,51)) showed
a portal you can enter but not see through. The cumulative-radius budget
computed each sub-view's extent as `remaining_radius - spent`, but a portal
sub-view is centered on the viewer's *virtual* image (the transformed player),
so the exit lands at child-relative radius `spent` and child-relative distance
already equals cumulative apparent distance. Subtracting `spent` again clipped
the window to exactly the portal plane; for a portal more than half the sight
radius away nothing remained.

The recursion now gives every level the same apparent extent,
`min(radius, budget)`, while `remaining_radius` only gates further crossings.
Without a budget the extent is the legacy full `radius`. `explain` on
snapshot_2 rel(0,9) now reports the depth-1 image of abs(82,53) instead of a
black cell; regression `test_cumulative_budget_keeps_a_distant_portal_window_open`
fails on the old metric and passes on the new one.

**Debug tooling.** `player_field_of_view_traced` (used by
`fov-trace`/`explain`/`invariants`) ignored the game's `FovOptions`, so it
described the unbudgeted view rather than the rendered one. It now passes
`self.fov_options`; this is what made the clipping visible in `explain`.

**Starfield.** `Starfield::draw` only skipped on-board squares, so stars painted
the off-board void regardless of the FOV and overwrote portal-view floor whose
screen cell maps to an off-board world square
(`starfield-visibility.md`, `starfield-on-top-of-portal-view/`). It now also
skips any cell whose player-relative square is in the FOV (via an `Option<&fov>`,
`None` for the dead player who renders the whole board).

Perf: budget 4/8/16 → 0.43/1.8/7.5 ms/FOV on racetrack, versus 8.1 ms
unbudgeted. The previous 24 ms at budget 16 came from the over-shrinking bug;
the corrected metric keeps a full window through each portal, so the default 16
is a milder ~7% saving. Measurements and narrative updated in
`docs/PERFORMANCE.md`.

Tests: full suite green (552 passed / 9 skipped); added
`test_cumulative_budget_keeps_a_distant_portal_window_open`,
`test_budget_does_not_black_out_the_outer_fov_through_a_portal`, and
`no_stars_inside_the_field_of_view`.

---

## 2026-09-28 — Don't black out the outer FOV through a portal corridor

### fov: sub-view extent is the budget, not the remaining budget

Follow-up to the through-portal fix above. The first version made each
sub-view's apparent extent the *remaining* budget (one hop behind), which
shrinks with depth. In a portal corridor that leaves a black band *inside* the
sight radius: the direct view is blocked by the portal wall and only the
sub-view can fill the outer apparent squares, but the sub-view stops short of
them.

Repro from the live `snapshot/` (player (69,47) facing into a hall of portals,
rotation makes world-east screen-up): rel 13–16 of the sight radius render black
at budget 16, while rel 17 (outside the radius) is correctly black. The
sub-view's extent is now the shared `min(radius, budget)` at every level; the
budget still bounds apparent reach and gates deeper crossings via
`remaining_radius`. `explain` now fills rel 1–16 and goes black at 17.

Regression: `test_budget_does_not_black_out_the_outer_fov_through_a_portal`
fails on the shrinking extent and passes on the constant one.

---

## 2026-09-27 — Stop paying for gprof instrumentation on every test run

### test: make gprof instrumentation opt-in; trim charwise sampling

The test suite was ~30s (the issue reported 40s). Root cause: `.cargo/config.toml`
put `-Zinstrument-mcount` (gprof call-count instrumentation) in `[build].rustflags`,
so every target — all test binaries included — carried an `mcount` call at every
function entry. Measured by varying only `RUSTFLAGS`: full suite **30.1s → 7.3s**.

- `.cargo/config.toml` now keeps only `-Cforce-frame-pointers=yes` by default.
  The mcount flags moved to `scripts/profile.sh`, which sets `RUSTFLAGS`
  (replacing, not appending to, the config flags — so it repeats the frame
  pointer flag) and runs whatever command you give it. `RUSTFLAGS` is also what
  previously made this invisible: `cargo nextest` inherited the instrumentation.
- Remaining hotspot was `terminal_rendering::charwise_rendering
  test_approach_comparison_metrics` (5.8s, 75% of the un-instrumented suite):
  a characterization/print test whose assertions are explicitly loose. Its
  offset grid went 16x16 → 8x8 at odd 1/16 steps (avoiding eighth-block-aligned
  offsets, which zeroed the family-snapped area error). Bounds still pass with
  margin, `displacement_sensitivity` still probes the omitted midpoints.
- Full suite: **30.1s → 5.2s**; no single test over ~2s. nextest's `slow-timeout`
  comment updated to match.

Docs: ARCHITECTURE.md "Profiling" and PERFORMANCE.md now say to run through
`scripts/profile.sh`; resolved and removed `issues/tests-take-too-long.md`.

---

## 2026-09-27 — Default the FOV cache and cumulative-radius budget on

### perf: default FOV cache and cumulative-radius budget on
The two racetrack FOV prototypes (docs/PERFORMANCE.md) are now the default for
`Game` instead of opt-in flags:

- `Game::new` sets `fov_cache_enabled: true` and initializes
  `FovOptions::cumulative_radius_budget` to `Some(PLAYER_SIGHT_RADIUS as f32)`
  (16), so the cumulative relative-radius budget equals the player's view
  radius. `PLAYER_SIGHT_RADIUS` is now `pub`.
- Cache invalidation: the cache key is only the player square, so `place_block`
  and the four public portal-placement methods now clear `fov_cache`. Previously
  they were assumed immutable after setup; defaulting the cache on makes a
  mid-game map mutation able to serve a stale view, which the new
  `test_fov_cache_invalidates_when_map_changes` guards.
- CLI: `FovToggles::default()` is now on, and the game binary gains
  `--no-fov-cache` / `--no-fov-budget` opt-outs (`--fov-cache` /
  `--fov-budget <n>` still override). The profiling harness keeps its own
  default-off toggles, so baseline profiling is unchanged.
- Tests: added `test_fov_performance_defaults_are_on` and the invalidation test;
  reworked `test_fov_cumulative_budget_is_a_fidelity_dial` to take an explicit
  `None` unbounded reference. Full suite green (254 lib tests + 26 playground).

Docs: updated the PERFORMANCE.md prototype section and map-mutation note.

---

## 2026-09-27 — Off-board starfield with parallax and drift

### game: procedural starfield for the off-board void
The area beyond the board edge was flat black. It now renders a sparse
starfield (`crates/game/src/graphics/starfield.rs`).

- Three depth layers, each anchored at a fraction of the camera's motion, so
  near layers slide further than far ones as the player moves (parallax). Each
  layer also drifts slowly in a fixed direction so the field stays alive while
  the player stands still.
- Stars live on an infinite hashed lattice: moving/drifting reveals new cells,
  so nothing is generated or recycled and there is no bounding region to
  maintain.
- `Starfield::draw` is a pure function of `(screen, board_size, time)` with no
  per-frame state, preserving `test_headless_frames_are_byte_identical` and the
  screen-stability tests.
- Drawn after the FOV composite and only into off-board cells, so the board and
  visible contents are never touched. Wired via `Graphics::draw_starfield` from
  `Game::update_screen_from_draw_buffer`.
- Tests cover: off-board-only, determinism, time drift, rotation round-trip,
  and parallax ordering (near shifts more than far).

---

## 2026-09 — Deterministic portal ordering, relative-radius cap, test timeout

### game: deterministic portal order; relative-radius FOV cap; test timeout
Three changes:

1. **Deterministic portal ordering.** Portal iteration fed FOV sub-view order
   from hash maps. `portals_entering_from_square` and `iter_portals` now sort by
   `SquareWithOrthogonalDir::sort_key()` (square, then step), the FOV keeps
   portal arcs in an order-preserving `Vec` instead of a `HashMap`, and
   `combined_sub_fovs` groups by root through a `BTreeMap`. Sorting is the cheap
   fix because at most two portals are visible per square. New test
   `test_portal_iteration_is_deterministic`.
2. **B is now a cumulative *relative-radius* cap.** The budget charged each
   portal crossing its absolute entrance↔exit jump, so an adjacent portal that
   led far away was hidden (issue
   `issues/fov-budget-optimization-cant-see-through-portal/`). It now spends how
   far sight travelled in the current frame to reach the portal, and the frame
   extent is `min(radius, remaining)`. Renamed
   `FovOptions::cumulative_radius_budget` / `set_fov_cumulative_radius`. Also
   clamped the top-level extent to `radius`: a large budget had made the octant
   iterator sweep thousands of squares (the test-suite hang). Verified against
   the issue snapshot that the adjacent-portal view is preserved at budget 16.
3. **Default test timeout.** Added `.config/nextest.toml` with
   `slow-timeout = { period = "60s", terminate-after = 2 }`, so a runaway test
   fails after 120s instead of hanging the suite. This would have caught change
   2's hang.

Full suite green (541 tests).

---

## 2026-09 — Byte-identical frames: make the FOV draw order total

### game: make FOV draw order total so frames are deterministic
Frames were not byte-identical. The FOV's sub-view order is non-deterministic
(visible portals are iterated from a `HashMap` to build `transformed_sub_fovs`),
and `FieldOfViewResult::sorted_by_draw_order` only broke ties by portal depth
(a stable sort). Equal-depth visibilities therefore fell back to HashMap order,
and `drawable_at_relative_square` picked different glyphs frame-to-frame — the
"ambiguity (and thus flashing)" its old TODO warned about, defeating roadmap
W.A's byte-identical-frame promise.

`sorted_by_draw_order` is now a total order on `(portal_depth,
absolute_square.x, absolute_square.y, rotation)`. New regression test
`test_headless_frames_are_byte_identical` renders each tick twice on racetrack
and hallways and asserts identical screen buffers; all goldens still pass. FOV
*construction* order remains HashMap-dependent (affects debug FOV trace/JSON
ordering, not frames).

Also recorded the map-mutation cache-invalidation TODO on the FOV cache fields
(`game/mod.rs`) and in `docs/PERFORMANCE.md`, left for later by request.

Full suite green (540 tests).

---

## 2026-09 — Test the FOV prototypes and fix the budget's initialization

### perf: test FOV cache/budget, fix budget initialization
Added three tests that enable the prototypes directly (they were default-off and
untested): `test_fov_cache_matches_fresh_computation`,
`test_fov_cache_invalidates_when_player_moves`, and
`test_fov_cumulative_budget_is_a_fidelity_dial`.

Fixed a bug in prototype B: `remaining_distance` was initialized to `radius`,
so the budget's magnitude was ignored — every budget ≥ radius behaved
identically (that is why budgets 8–48 had looked flat). It now initializes from
the budget, and the per-hop extent stays `radius` (gate-only, never shrinking a
hop's own view). B is now a real speed/fidelity dial: budget 4/8/16/32/1000 →
13.7/16.1/32.1/43.0/46.6 ms/FOV on racetrack; A + B(8) = 7.7 ms/frame.

The tests compare an order-insensitive FOV signature rather than screen
buffers, because of a side finding: the FOV's sub-view order is
non-deterministic (visible portals are collected into a `HashMap` and iterated
to build `transformed_sub_fovs`), and the renderer picks glyphs first-match, so
frames are not byte-identical. This is unrelated to the cache but defeats
roadmap W.A's "byte-identical frame" promise; recorded in
`docs/PERFORMANCE.md`.

Full suite green (539 tests).

---

## 2026-09 — Expose the FOV prototypes on the game binary

### game: add --fov-cache / --fov-budget CLI flags
The FOV prototypes were only reachable from the profiling example. Added
`FovToggles` and a third `do_everything` argument, applied to the game after
map setup or snapshot load, plus `--fov-cache` and `--fov-budget <n>` (or
`--fov-budget=<n>`) in `main.rs`'s arg parser and usage text.

Both default off, so normal play is unchanged. The `maps/*.sh` launchers now
forward extra args, so `./maps/racetrack.sh --fov-cache --fov-budget 16` works;
`./play-game --map racetrack --fov-cache` works directly. Verified the game
starts and renders under a pty with both flags set.

---

## 2026-09 — Prototype FOV fixes for the racetrack frame time

### perf: prototype FOV cache and cumulative distance budget behind flags
Implemented prototypes A and B from `docs/PERFORMANCE.md` behind default-off
runtime toggles on `Game`:

- **A** (`set_fov_cache_enabled`): cache the player FOV per player square. The
  FOV is render-only and a pure function of the player square plus the static
  map (blocks/portals never change at runtime, facing is irrelevant), so it
  only recomputes when the player moves. Served at the draw seam by
  `player_fov_for_draw`.
- **B** (`set_fov_cumulative_distance_budget`): thread `FovOptions` +
  `remaining_distance` through the FOV recursion
  (`field_of_view_within_arc_in_single_octant_impl`). Each portal crossing
  spends the straight-line separation between sub-view centers, and a crossing
  that overruns the budget is skipped instead of recursed. This is a distance
  budget, not a depth cap. Public wrappers keep legacy per-hop-only behavior
  via `FovOptions::default()`.

The harness gains `--cache`, `--budget=<n>`, and a coarse `vis` mode.
Racetrack, release: 71.2 → 23.6 ms/frame (A), 28.0 (B at budget 16), 10.8
(A+B). B's curve is flat for budgets 8–48. Caveat: B changes visibility (a
coarse 11x7 probe goes from 14 to 35 invisible squares), so it must be tuned
and validated against goldens before enabling. Default behavior is unchanged;
all 267 game tests pass.

Recorded the results, the float-key memoization caveat, and the staged plan in
`docs/PERFORMANCE.md`.

---

## 2026-09 — Profile the racetrack map; FOV recursion is the hotspot

### perf: add racetrack profiling harness; FOV recursion dominates
Added `crates/game/examples/profile_racetrack.rs`, a headless harness that
replays the real loop (`tick_realtime_effects` + a headless draw per frame) and
can time the player FOV alone. Used it with `gprof` to rank hotspots.

Racetrack renders at 71 ms/frame (release) against the 21 ms budget — ~2.2x
slower than demo/hallways (29/33 ms). All time is in `Game::draw`. The driver
is the portal-recursive FOV (`field_of_view_within_arc_in_single_octant`):
~545k recursive calls/frame vs 72–135k on other maps, and a single player-FOV
computation costs 47 ms. The FOV is recomputed from scratch every draw
(`game/mod.rs:601`) with no memoization and no recursion depth cap or
visited-portal set; the racetrack's 19-face L portal and 3-wide two-way corners
give it many branching crossings. Secondary costs are the angle-interval/trig
math feeding the recursion, angled-block glyph mapping over point tuples, and
general `WorldSquare` SipHash.

Wrote `docs/PERFORMANCE.md` with the numbers and method, and linked it from the
ARCHITECTURE profiling section. Root cause overlaps roadmap W.C ("no depth
cap"); this quantifies its frame-time impact.

---

## 2026-09 — Document which profilers actually run in the sandbox

### docs: note available profiling tooling in ARCHITECTURE
The `flake.nix` dev shell lists `cargo-flamegraph`, `cargo-profiler` and
`uftrace`, but in this sandbox only some resolve. Replaced the stale
`flamegraph.svg` mention in "Testing & Tooling" with a table of what actually
runs: `uftrace` (verified via dynamic tracing of `map_diagram racetrack`),
`gprof` (sampling from `gmon.out`), and `cargo-nextest` work; `cargo-flamegraph`
and `cargo-profiler` do not, because `perf` and `valgrind` are absent (as are
gdb/lldb/rr). Noted that `.cargo/config.toml` already builds with
`-Zinstrument-mcount`, and that the TTY game loop must be profiled through a
headless harness (`map_diagram`, `draw_headless_now`, or a frame-loop test).

---

## 2026-09 — Build wide racetrack portal bands from one transform

### game: derive every wide-band strip from one portal transform
Replaced the map's hand-laid multi-square portals with a single helper,
`place_wide_portal_from_transform(entrance, exit, width)`: caller gives the
center strip and the helper derives every other strip's exit from that
portal's rigid transform. The corners (width 3), both shuttle flips (width
3) and the 19-wide L portal now all use it, so a band is one coherent window
by construction — including turns (180° flips, 90° corners) that reverse the
wall's lateral direction. This supersedes the manual `-d` mirror and the
manually reversed L exit ordering.

Removed `test_every_map_has_coherent_portal_bands` and the L-specific
coherence test: asserting coherent bands as an invariant is too strong, since
unorthodox portal arrangements may be intentional. Coherence now comes from
the construction helper; behavior stays covered by the lap, shuttle and
L-render tests.

`place_wide_corner_portal` is gone (folded into the new helper).

---

## 2026-09 — Racetrack shuttle band sheared; audit all map portal bands

### game: mirror the racetrack shuttle's 3-wide exit band
The same shear as the L portal, one square over: a 180° flip reverses a
wall's lateral direction, so a 3-wide entrance band's exit band must be its
mirror. The shuttle offset both ends of each flip by `+d`, so the three
strips each got a different transform and the window twisted. Exit offsets
now use `-d` for both shuttle walls.

### game: assert every map's portal bands share one transform
Added `test_every_map_has_coherent_portal_bands`, which walks demo,
racetrack, hallways and test_map and asserts that entrance strips laid side
by side (adjacent along the axis perpendicular to their shared entrance
direction) are `is_coherent_with` each other. It fails on the shuttle before
the mirror fix (`racetrack: portal band shears: (19,10) -> (19,14) vs
(20,10) -> (20,14)`) and passes after. Adjacency along the travel axis is
deliberately excluded — those are separate windows, not one band. Demo,
hallways and test_map were already coherent.

---

## 2026-09 — Racetrack L portal sheared across its strips

### game: make the racetrack's big L portal one coherent window
The "L" exhibit places a 19-face vertical entrance wall (x = base.x+22,
facing right) turning 90° onto a 19-face horizontal exit wall at
y = base.y+7 (facing up). The turn is a +90° (anticlockwise) rotation, so
the entrance wall's "up" tangent maps to "left": the exit wall must run
right-to-left as the entrance runs bottom-to-top. The code walked the exit
wall left-to-right (`base.x + 2 + i`), so each of the 19 strips got its own
rigid transform (rotation centres stepping along a diagonal) instead of one
shared transform. The wall was therefore a glide-reflection, not a portal —
it rendered with the "weird turns and breaks" of a sheared surface, and the
per-strip exits were mirrored. Fixed to `base.x + 20 - i` (exit x = 44 down
to 26 as the entrance climbs y = 4..22).

New regression test `test_racetrack_l_portal_strips_are_one_coherent_portal`
asserts every strip `is_coherent_with` the first (it failed before the fix).
Updated `test_racetrack_stationary_cubes_render_at_l_portal_wall`: the
bottom entrance's sliver now emerges at the right end of the exit wall
`(44,20)` instead of the mirrored `(26,20)`.

---

## 2026-09 — Racetrack bottom-left corner portal placement

### game: fix bottom-left racetrack corner exit off-by-one
The racetrack's four 3-wide turning portals must each exit two squares past
their corner square: at one square the 3-wide exit band overlaps the 3-wide
entrance band (sharing a corner square), and the resulting lap is asymmetric.
The bottom-left corner alone used `bottom_row_y + 1`, so its exit row (y=12)
met its entrance column (x=28) at `(28,12)`, and the left straightaway ran a
square longer than the right. Corrected to `+ 2`, giving a symmetric 9x5 path
with the exit bands clear of the entrance bands.

The unintuitive placement was masked by tests that had been written to the
asymmetric lap: it also made the lap length 29 rather than the true 28. Updated
`test_racetrack_map_cubes_loop_back_after_one_lap` (7.25s -> 7.0s),
`test_racetrack_map_cubes_survive_frame_rate_ticks` (345 -> 333 frames), the
`test_portal_aware_move_racetrack_lap_closes` geometry (bottom-left exit
`(10,6)` -> `(10,7)`, move 29 -> 28), and the map's doc comment (lap 29 -> 28,
plus the lap direction: up-right-down-left is clockwise, not counter-).

---

## 2026-09 — Black diagonal portal-seam artifact

### fov: merge adjacent portal-slice view cones as a set (fixes black diagonal seam)
Root cause of `issues/black-diagonal-portal-seam/`: standing on one of a
stacked pair of east-facing portals, a square on the 45-degree seam between
their openings had only one partial visibility and rendered as an
`OUT_OF_SIGHT` black diagonal. The item-12 merge (`combined_with_unioning_arcs`)
carried a single `view_arc`; when two same-root slices did not touch it kept one
arc but the other's squares, so a later touching slice unioned only with the
retained arc and the dropped slice's squares were recomputed under an arc that
no longer covered them (order-dependent, since `combined_sub_fovs` reduces a
`HashMap` group). `FieldOfViewResult` now carries `view_arcs:
Vec<AngleInterval>`; `combined_main_view_only` merges touching/overlapping
fragments (`merge_contiguous_arc_intervals`) and recomputes squares under the
merged set (`visibility_of_square_under_arc_intervals`), while
blocker-separated arcs stay distinct. All seam cells `rel(k,-k)` are now fully
visible. Regression tests `test_stacked_portal_slices_union_to_full_visibility`
and `stacked_portal_seam_has_no_out_of_sight_partial`; full suite green
(536 passed / 9 skipped).

### game: issue capture + minimized repro for the black diagonal seam
New `issues/black-diagonal-portal-seam/` with the snapshot, a write-up
(symptom, observed cells, minimal repro, mechanism), and `debug/` outputs from
`snapshot_tool` (render/diff/cells/fov-trace/explain/invariants). The minimizer
reduced the capture to **player + 2 portals**. The repro was first written with
`--no-screen-crop` because the crop candidate crashed on an odd-width bug (see
next entry); that workaround and its false diagnosis ("halls of mirrors") were
later corrected.

### game: fix odd-width screen crop + clip off-screen draws
The virtual-screen crop panicked (`Tried to draw character off screen`) because
`screen_crop_candidate` returned `2 * (dx + margin) + 1` — always an odd width.
One world square is two char columns addressed by even left columns, so an odd
width's last column is a half-visible square whose right half is off-screen;
`Screen::all_screen_squares` yielded it and `draw_glyphs_straight_to_screen_square`
panicked. Large crops only appeared to work because their last column fell
outside the sight radius. Fix: `screen_crop_candidate` now returns an even
width, and off-screen character columns are clipped instead of panicking
(`Screen::draw_glyph_straight_to_screen_buffer`, `draw_string_to_screen`;
roadmap item 5). The minimized state crops to 22x13. Tests:
`drawing_an_odd_width_edge_square_clips_instead_of_panicking` and the
even-width assertion in `screen_crop_candidate_bounds_artifact_with_margin`.
Superseded/reverted the earlier false fix (portal-square bounding,
`catch_unwind`, late crop).

---

## 2026-09 — Debug tooling wishlist (W.A–W.G)

Implemented the debug-tooling wishlist from the front of
[ROADMAP.md](ROADMAP.md), motivated by the portal-depth partial-visibility
artifact in `issues/black-block-deep-in-portal/`. All workspace tests green.

### fov: union portal-slice view cones before merging (fixes black-block artifact)
Root cause: sub-FOVs reaching the same transformed root through adjacent
portal-face slices were merged by combining their per-square half-planes
(`combined_increasing_visibility`), which cannot represent the union of two
non-complementary partials; the uncovered part rendered as an `OUT_OF_SIGHT`
(black) partial. Carry the view cone on `FieldOfViewResult::view_arc` and, when
`combined_sub_fovs` merges same-root results, union the arcs and recompute
affected squares under the unioned cone (`combined_with_unioning_arcs`); the
top-level octant fold and blocker splits keep their arcs. The artifact cell
`(49,37)` now renders as a fully-visible tinted floor. Added regression test
`test_portal_slice_arcs_union_to_full_visibility`; full workspace suite green
(238 game lib). Regenerated the issue debug outputs (analysis post-fix;
minimizer outputs moved to `debug/pre-fix/`).

### game: minimize portals too, with --keep-portals opt-out (W.E)
The minimizer previously protected all portals, leaving 21 in the black-block
repro. It now removes portal entries by default; the strict anchor predicate
(same relative square + depth + absolute square) keeps only the artifact's own
chain, so the repro drops to **2 portals** (`[41,44]`/`[41,45]`, both
`dir[1,0] -> [37,44/45]`). `MinimizeOptions.keep_portals` /
`snapshot_tool minimize --keep-portals` restores the old behavior (21 portals).
Regenerated the issue debug outputs, added a `--keep-portals` variant, and
updated `debug/README.md`. Tests green (238 lib).

### docs: add post-minimization renders to the black-block debug outputs
The first pass rendered only the original snapshot; the minimized state existed
only embedded in the review transcripts. Materialized `debug/minimized/` and
`debug/minimized-nocrop/` as full snapshot dirs (`game_state.json` +
`screen.txt`) and added `render-minimized.txt`, `render-minimized-nocrop.txt`,
`cells-minimized.txt`, `explain-minimized.txt` (artifact moves to buffer
`(32,4)` in the 73×11 frame), and `diff-minimized.txt`. Verified the review
transcript's final frame equals the standalone minimized render.

### docs: capture all snapshot_tool debug outputs for the black-block issue
Generated `issues/black-block-deep-in-portal/debug/` from the issue snapshot:
`render`, `diff`, `cells`, `fov-trace` (+JSON), `explain 49 37`, `invariants`,
and the minimizer with each review variant (`--review`, `--review-plain`,
`--review-explain`, `--no-screen-crop`) plus the minimized JSONs. Added a
`debug/README.md` index with the regeneration commands.

### game: virtual-screen crop + review transcript for the minimizer (W.E)
The minimizer now anchors the artifact to the player (relative square + portal
depth + absolute square) instead of a fixed buffer cell, so it survives a
resize. New early step crops the virtual screen to the `{player, artifact}`
bounding box plus a margin (default 4 squares), changing only
`screen.terminal_width/height` (board and world coordinates untouched; rejected
if the artifact would leave the buffer). Entity removal then runs as before.
`snapshot_tool minimize` gains `--review[=<path>]` (screen-by-screen transcript:
frame, then a one-line change summary, then the next frame), `--review-explain`
(embed the full explain block per step), `--review-plain` (strip ANSI), and
`--crop-margin`/`--no-screen-crop`. On the black-block snapshot: 141×78 → 73×11,
then the three death cubes removed, artifact intact throughout. Tests:
crop geometry, anchor derivation error, review-step formatting; full game suite
green (238 lib tests).

### docs: drop export guidance from AGENTS.md
Removed the extra review-pause export note from `AGENTS.md` and the matching
changelog reference.

### docs: changelog/AGENTS cleanup
Final wording pass so the changelog no longer quotes the removed guidance.

### docs: add repo AGENTS.md changelog policy
Added `AGENTS.md` noting that sandbox commits are ephemeral and that every
commit's subject/body must be mirrored into `docs/CHANGELOG.md`.

### game: add minimal live debug overlay (W.G)
`Graphics.debug_overlay` (`screen_center`, `screen_origin`) draws magenta
markers after the FOV composite; `Game::set_debug_overlay` toggles it.
Test covers the center marker.
_Deferred:_ keybindings, depth heatmap, draw-order readout, mouse-hover →
`explain_screen_cell`.

### game: add snapshot minimizer (W.E)
`debug::minimize_snapshot` greedily removes entity entries while the
`OUT_OF_SIGHT`-tinted partial persists at a target cell, preserving portals
and player. `snapshot_tool minimize <dir> X Y [out]`. Reduces the black-block
snapshot to player + 21 portals with the artifact intact.
_Deferred:_ coordinate/board shrink and chunked delta-debugging.

### game: add FOV visibility-consistency invariant (W.D)
`fov_visibility_consistency_violations` groups visibilities by absolute square
across relative squares and flags a square that is fully visible via one portal
depth but partially visible via another — the black-block signature. Exposed via
`Game::fov_invariant_violations` and `snapshot_tool invariants`. Detects
`rel(15,1) abs(37,45)` on the issue snapshot.
_Deferred:_ the ray-cast differential reference oracle.

### game: add explain_screen_cell provenance query (W.B)
`Game::explain_screen_cell` reports the final glyph, the world/FOV-relative
square, and every FOV visibility (absolute square, portal depth, rotation,
absolute/relative mask, draw-buffer drawable) that could contribute to a screen
cell. `snapshot_tool` gains an `explain <dir> X Y` mode. On the black-block
snapshot it reproduces the issue's observed cell exactly (depth 3, abs(37,45),
final fg(165,89,89) bg(77,0,0)). Test added.

### game: add portal-recursion FOV trace (W.C)
Thread `depth` + an optional `FovTrace` through
`field_of_view_within_arc_in_single_octant` and expose traced entry points
(`single_octant_field_of_view_traced`,
`portal_aware_field_of_view_from_square_traced`,
`Game::player_field_of_view_traced`). Each node records the crossed portal
square, child incoming arc, parent-frame arc, transformed center, and rotation.
`snapshot_tool` gains `fov-trace` and `fov-trace-json` modes. 236 lib tests
green.

### game: inject LogicalTime + seeded serialized RNG (W.A)
Replace `std::time::Instant` with a serializable `LogicalTime(Duration)`
throughout `Game`/`Graphics`/animations, stamp spawned animations from the
frame's logical time, and confine wall-clock reads to the driver seam.
`Game::new` seeds the world clock from its `start_time`; snapshot load no longer
rebases to `Instant::now()`.

Gameplay randomness (turret fire, shotgun spread, random subordinate spawns)
now draws from a `ChaCha8Rng` on `Game` whose state is serialized in
`game_state.json` (`rng_state`), so loading resumes the exact stream.

Adds a test asserting no `Instant::now()` survives outside the driver seam.
game/utility/terminal_rendering suites green (235 lib tests).

### docs: record W.F landed and W.A partial in roadmap wishlist
Updated the roadmap wishlist statuses.

### game: seed world clock from start_time; stabilize StaticBoard time (W.A)
`Game::new` set `world_start_time`/`world_time` to independent `Instant::now()`
reads instead of the caller-provided anchor. `StaticBoard::start_time` returned
a fresh `Instant::now()` per call. Also drops the dead
`Graphics::time_since_start` and adds a headless-render determinism test.

### game: thread frame time into death-cube draw (W.A leak fix)
`draw_death_cube` used `Instant::now()` for technicolor, ignoring the frame time
threaded through `draw`/`populate_draw_buffer`. Headless `snapshot_tool` now
renders at the captured `world_time_seconds`; the only remaining diff against
the pre-fix checked-in snapshot is the ~2 ms wall-clock skew the old code baked
into the capture.

### game: add feature-gated headless snapshot_tool (W.F)
Added a default-off `debug-tools` feature, `pub mod game::snapshot::debug`
(descendant module so it reaches the private DTO/loader without widening the
crate API), and `crates/game/src/bin/snapshot_tool.rs` with
`render`/`diff`/`bless`/`cells` subcommands, an ANSI `screen_text` parser, and a
per-cell diff report. Manifest switched to explicit `[[bin]]` entries +
`autobins = false`; `snapshot_tool` has `required-features = ["debug-tools"]`.
Tests: parser round-trip against the screen buffer; cross-load render
determinism guard.

### docs: add debug tooling wishlist to roadmap front
Inserted the W.A–W.G wishlist section before `## Open` in
[ROADMAP.md](ROADMAP.md), grounded in the black-block issue.
