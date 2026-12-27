//! Opt-in render provenance for debugging screen-cell composition.
//!
//! Tracing is only active when `Graphics::begin_frame_trace` is called; normal
//! rendering never allocates or records events. Passes record semantic
//! contributions (what layer, source square/frame/mask, applied/clipped/
//! rejected, and the target glyphs before/after) so `explain --layers` can
//! answer “why does this cell look like this?” without re-instrumenting code.

use std::collections::HashSet;

use terminal_rendering::{DoubleGlyph, ScreenBufferSquare};
use utility::coordinate_frame_conversions::{WorldSquare, WorldStep};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LayerKind {
    Base,
    Top,
    Wall,
    SupplementalWall,
    PortalVoidBackground,
    Starfield,
    FloatingEntity,
    Player,
    Ui,
}

impl LayerKind {
    pub fn as_str(self) -> &'static str {
        match self {
            LayerKind::Base => "base",
            LayerKind::Top => "top",
            LayerKind::Wall => "wall",
            LayerKind::SupplementalWall => "supplemental_wall",
            LayerKind::PortalVoidBackground => "portal_void_background",
            LayerKind::Starfield => "starfield",
            LayerKind::FloatingEntity => "floating_entity",
            LayerKind::Player => "player",
            LayerKind::Ui => "ui",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LayerAction {
    Applied,
    Clipped,
    Rejected,
    Skipped,
}

impl LayerAction {
    pub fn as_str(self) -> &'static str {
        match self {
            LayerAction::Applied => "applied",
            LayerAction::Clipped => "clipped",
            LayerAction::Rejected => "rejected",
            LayerAction::Skipped => "skipped",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TraceViewFrame {
    pub root: [i32; 2],
    pub rotation_quarter_turns: i32,
    pub altitude_offset: i32,
}

#[derive(Debug, Clone)]
pub struct TraceEvent {
    pub order: u32,
    pub cell: ScreenBufferSquare,
    pub kind: LayerKind,
    pub action: LayerAction,
    pub source_square: Option<WorldSquare>,
    pub source_relative: Option<WorldStep>,
    pub frame: Option<TraceViewFrame>,
    pub z: Option<i32>,
    pub mask: String,
    pub detail: String,
    pub glyph_before: Option<DoubleGlyph>,
    pub glyph_after: Option<DoubleGlyph>,
}

#[derive(Debug, Clone, Default)]
pub struct FrameTrace {
    pub frame_id: u64,
    pub events: Vec<TraceEvent>,
    pub dropped_count: u32,
    /// Optional cell filter; `None` records all cells up to `event_cap`.
    pub cell_filter: Option<HashSet<ScreenBufferSquare>>,
    pub event_cap: usize,
    pub truncated: bool,
}

impl FrameTrace {
    pub fn new(
        frame_id: u64,
        cell_filter: Option<HashSet<ScreenBufferSquare>>,
        event_cap: usize,
    ) -> Self {
        FrameTrace {
            frame_id,
            events: Vec::new(),
            dropped_count: 0,
            cell_filter,
            event_cap: event_cap.max(1),
            truncated: false,
        }
    }

    pub fn should_record(&self, cell: ScreenBufferSquare) -> bool {
        if self.truncated {
            return false;
        }
        if let Some(filter) = &self.cell_filter {
            filter.contains(&cell)
        } else {
            true
        }
    }

    pub fn record(&mut self, mut event: TraceEvent) {
        if self.events.len() >= self.event_cap {
            self.truncated = true;
            return;
        }
        event.order = self.events.len() as u32;
        if event.action == LayerAction::Rejected {
            self.dropped_count += 1;
        }
        self.events.push(event);
    }

    pub fn events_for_cell(&self, cell: ScreenBufferSquare) -> Vec<&TraceEvent> {
        self.events.iter().filter(|event| event.cell == cell).collect()
    }
}
