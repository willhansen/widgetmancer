# `snapshot_review` testing plan

The goal is confidence in the **user-visible event -> effect -> draw path**, with
most tests fast and in-process and a small PTY suite for real terminal behavior.
Regression-test evidence follows the rules in `AGENTS.md` (pre-fix failure for
bug fixes with an existing contract; green-to-green for refactors; acceptance,
invariant, or semantic screen tests for new UX/contracts; deterministic
structural assertions for performance).

## Layers

1. **In-process event-loop harness (primary).** Drive `InputEvent`s through the
   same `process_event` path as the TUI, render into an in-memory cell grid, and
   assert both state and visible output. Loop invariant: if an input changes
   state/messages/status, a frame is drawn after the event. This catches missing
   redraws, invisible confirmations, focus mistakes, and modal/save transitions.
2. **Command/keymap contract.** One keymap table drives dispatch, the complete
   `?` help panel list, and `--help`, while focus-aware contextual hints are
   derived from the same rows. Contract tests verify every advertised binding
   maps to its declared command in each pane/help/prompt context, that
   focus-gated keys do not silently become text, that key labels cover every
   bound key token, that contextual hints stay focus-aware and fit 80/120/200
   columns without truncation or `F1`, and that the `?` list includes every
   registry action.
3. **Layout-level gesture matrix.** Exercise region gestures through genuinely
   rendered layouts (80x24, 120x40, larger): empty-area click for 1×1 regions
   (with focus-only click suppression), interior/corner/edge drags, thin (1×N,
   2-wide) and 1×1 regions, thin-edge resizing, label-drag move, shared
   numbering, pointer capture outside the pane, clamping, right-drag panning,
   and Esc cancel/restore. Selected-region rendering is tint/label only, with
   no frame border.
4. **Raw input decoding.** `game::input_decode` unit tests cover SGR mouse
   parsing (left/right/middle/wheel, motion, Shift/Ctrl/Alt bits, release),
   CSI/SS3 keys, UTF-8, and lone-escape flushing. A PTY test sends raw
   right-button SGR sequences through the real binary to prove the TUI uses the
   decoder rather than Termion 2's mouse parser (which drops right-button
   motion and modifier bits).
5. **Focused PTY integration.** Keep real-binary PTY tests for raw-mode/alternate
   screen, key/escape parsing, SGR mouse streams, SIGWINCH resize, input/event
   coalescing, and clean terminal restoration. Use a small virtual-screen parser
   for semantic screen assertions, not raw byte substrings.
6. **Named human-reviewed UI state snapshots.** `snapshot_review ui-states`
   renders deterministic synthetic UI states through the normal draw path into
   checked-in plain-text screens (`crates/game/tests/ui_states/`):
   `image-focus-clean`, `note-editor-dirty`, `regions-selected`,
   `region-drag-preview`, `save-confirmation`, `quit-prompt`,
   `approve-prompt`, `narrow-80-controls`, `no-diff-confused`,
   `long-notes-no-regions`, `regions-recreate-two`, `region-delete`,
   `narrow-long-context`, `help-panel`, `queue-status-colors`. `verify` runs in
   tests and fails on layout/copy drift;
   `show <name>` renders truecolor for human inspection (or `show --all` /
   multiple names to print them sequentially with headers); `bless <name>
   --reviewer NAME --note TEXT` writes an updated screen and approval record
   (`approvals.json`), and stale approvals fail verification. Colors/focus
   dimming are additionally pinned by cell-style unit tests.

## Borrowed game-test patterns

- Headless state+render assertions (`Game` + `draw_headless_now` + screen buffer)
  become review session + event + in-memory frame grid.
- `HeadlessSession` scripting (`input_key`, `script`, `expect_cell`) informs a
  review test harness/scripted session for reproducible bug reports.
- Shared key constants + legend contract test (`legend_hints_use_the_input_key_constants`)
  become a single command/keymap registry with dispatch/controls/`--help`
  contract tests.
- Live loop mouse coalescing (collapse consecutive `Hold` events to the latest
  position) is copied into the review event loop and tested with burst-event/
  redraw-count assertions.
- Raw-input pipe tests (`PausableInput`, escape-sequence tails) cover key/escape
  and SGR mouse latency without PTY overhead.
- Fixture builders/screen-cell assertions provide focused setup and semantic
  grid checks.
- Named UI state snapshots are reviewed like snapshot approvals; not every frame
  is a golden.
- Deterministic performance assertions prefer redraw counts, event coalescing,
  and metrics-cache hit/avoidance over wall-clock timing budgets in CI.

## Test inventory to maintain

- `snapshot_review/tests.rs` (configuration `mod tests`): domain/store/modal/
  gesture invariants plus in-process harness tests for loop/redraw/save/hotkey/
  focus/dimming/pan/pointer capture/shared-region-numbering/contextual-hints,
  direct notes editing/revert and virtual-tail newline, sidebar selected-pane
  expansion, frame-drag width resize, pane click+wheel scrolling, full-color
  unfocused image, notes word-editing shortcuts and input decoding, off-crop
  diff counting, dirty leave/quit prompts, no-diff guidance, warning-status
  wrapping, tier prominence cell styles, unified switching,
  save-and-leave confirmation, nearest-first prefetch ordering, and
  per-snapshot undo of saves/approvals across snapshot switches (with new
  snapshot creation non-undoable).
- `snapshot_review/harness.rs` (`cfg/test`): `TestSession` over `ReviewApp`:
  synthetic events including `InputEvent` modifiers/buttons, immediate redraw,
  semantic screen text/cell assertions, persistent result/message inspection.
- `snapshot_review/keymap.rs` tests: table-driven binding/command contract,
  focus gating (including `?` typing in notes and opening help elsewhere),
  focus-aware contextual hints, and the complete `?` help list.
- `snapshot_review/model.rs`/`render.rs`/`draw.rs`/`input.rs`: pure region/
  metrics/crop/overlay helpers, sidebar/layout geometry, drawing, and
  event/gesture dispatch; unit coverage lives in `tests.rs`.
- `snapshot_review/ui_states.rs` tests + `crates/game/tests/snapshot_review_ui_states.rs`:
  deterministic state renders, key UI contracts, bless/verify/approval flow,
  CLI parsing, and checked-in snapshot verification.
- `crates/game/src/input_decode.rs` tests: raw byte decoder, SGR mouse motion and
  modifier parsing, key sequences, escape flushing.
- `crates/game/tests/snapshot_review_tui.rs`: focused PTY smoke tests with
  semantic screen assertions (direct notes save/redraw, hotkeys, focus cycle,
  region delete/right SGR gestures, pan reset, contextual hints/help panel and
  default-visible LLM notes, sidebar frame drag, dirty quit prompt, resize,
  clean exit) and persistence/note tests.
- `crates/game/tests/support/pty.rs`: self-tested harness with virtual screen
  parsing and wait-for-settled helpers.

## Execution phases

1. Harness + loop redraw invariant; ^s immediate redraw, visible save
   confirmation, dirty/clean title update; save-and-next primary flow.
2. Command/keymap registry, contract tests, focus behavior, focus-aware
   contextual hints and `?` help panel replacing the exhaustive controls block.
3. Region gesture state machine: click-to-create 1×1, focus-only click
   suppression, corner/interior/edge/thin/1×1/label hit rules, shared numbering,
   preview/commit equality, pointer capture/clamping, right-drag pan + Esc reset,
   real-layout matrix.
4. Raw stdin/SGR decoder + input coalescing + metrics cache/redraw suppression;
   deterministic burst and cache tests.
5. Editable human-notes pane, separate regions/queue/LLM sidebar panes,
   persisted baseline/direct save semantics, and read-only LLM analysis with
   width/scroll tests.
6. PTY screen parser + semantic PTY tests with raw SGR modifier/right-motion
   sequences; docs/README/keymap updates.
7. Named UI state snapshots + `ui-states` CLI and human review/approval flow.
