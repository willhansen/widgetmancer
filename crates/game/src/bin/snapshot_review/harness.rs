//! In-process test harness: drives the same `process_event` + `draw` path as the
//! TUI loop, using an in-memory terminal grid instead of a real terminal.

use std::collections::HashMap;

use termion::event::{Event, Key, MouseButton, MouseEvent};
use terminal_rendering::glyph::Glyph;

use super::*;

pub(crate) struct TestSession {
    pub(crate) app: ReviewApp,
    pub(crate) width: u16,
    pub(crate) height: u16,
    pub(crate) outcomes: Vec<NoteOutcome>,
    pub(crate) frames: u64,
}

#[allow(dead_code)]
impl TestSession {
    pub(crate) fn new(mut app: ReviewApp, width: u16, height: u16) -> Self {
        app.term_width = width;
        app.term_height = height;
        app.dirty = true;
        let mut out = Vec::new();
        app.draw(&mut out).expect("initial draw");
        TestSession {
            app,
            width,
            height,
            outcomes: Vec::new(),
            frames: 1,
        }
    }

    pub(crate) fn send(&mut self, event: impl Into<InputEvent>) -> (Vec<NoteOutcome>, bool) {
        let event = event.into();
        let (outcomes, exit) = self.app.process_event(event);
        self.outcomes.extend(outcomes.iter().cloned());
        if self.app.dirty {
            let mut out = Vec::new();
            self.app.draw(&mut out).expect("draw");
            self.frames += 1;
        }
        (outcomes, exit)
    }

    pub(crate) fn key(&mut self, key: Key) -> (Vec<NoteOutcome>, bool) {
        self.send(Event::Key(key))
    }

    pub(crate) fn key_char(&mut self, c: char) -> (Vec<NoteOutcome>, bool) {
        self.key(Key::Char(c))
    }

    pub(crate) fn key_ctrl(&mut self, c: char) -> (Vec<NoteOutcome>, bool) {
        self.key(Key::Ctrl(c))
    }

    pub(crate) fn mouse(&mut self, event: MouseEvent) -> (Vec<NoteOutcome>, bool) {
        self.send(Event::Mouse(event))
    }

    pub(crate) fn mouse_input(&mut self, mouse: MouseInput) -> (Vec<NoteOutcome>, bool) {
        self.send(InputEvent::Mouse(mouse))
    }

    pub(crate) fn drag_with_modifiers(
        &mut self,
        button: MouseButton,
        from: (u16, u16),
        to: (u16, u16),
        modifiers: input_decode::Modifiers,
    ) {
        self.mouse_input(MouseInput {
            kind: MouseKind::Press,
            button: Some(button),
            x: from.0,
            y: from.1,
            modifiers,
        });
        self.mouse_input(MouseInput {
            kind: MouseKind::Hold,
            button: Some(button),
            x: to.0,
            y: to.1,
            modifiers,
        });
        self.mouse_input(MouseInput {
            kind: MouseKind::Release,
            button: Some(button),
            x: to.0,
            y: to.1,
            modifiers,
        });
    }

    pub(crate) fn click(&mut self, sx: u16, sy: u16) {
        self.mouse(MouseEvent::Press(MouseButton::Left, sx, sy));
        self.mouse(MouseEvent::Release(sx, sy));
    }

    pub(crate) fn drag(&mut self, button: MouseButton, from: (u16, u16), to: (u16, u16)) {
        self.mouse(MouseEvent::Press(button, from.0, from.1));
        self.mouse(MouseEvent::Hold(to.0, to.1));
        self.mouse(MouseEvent::Release(to.0, to.1));
    }

    pub(crate) fn cells(&self) -> &HashMap<(u16, u16), Glyph> {
        &self.app.last
    }

    pub(crate) fn screen_text(&self) -> String {
        let mut rows = Vec::new();
        for y in 0..self.height {
            let row: String = (0..self.width)
                .map(|x| {
                    self.app
                        .last
                        .get(&(x, y))
                        .map(|glyph| glyph.character)
                        .unwrap_or(' ')
                })
                .collect();
            rows.push(row.trim_end().to_string());
        }
        rows.join("\n")
    }

    pub(crate) fn row(&self, y: u16) -> String {
        (0..self.width)
            .map(|x| {
                self.app
                    .last
                    .get(&(x, y))
                    .map(|glyph| glyph.character)
                    .unwrap_or(' ')
            })
            .collect()
    }

    pub(crate) fn screen_contains(&self, needle: &str) -> bool {
        self.screen_text().contains(needle)
    }

    pub(crate) fn last_result(&self) -> Option<&str> {
        self.app.last_result.as_deref()
    }
}
