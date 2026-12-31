//! Raw stdin decoder for the review TUI (and reusable by other terminal UIs).
//!
//! Termion 2 understands basic SGR mouse presses but drops motion events with
//! right/middle button bits and modifier bits, which makes right-drag panning,
//! modifier gestures impossible. This decoder keeps
//! Termion's `Key` vocabulary while parsing mouse SGR sequences itself.

use std::collections::VecDeque;
use std::os::unix::io::RawFd;

use termion::event::{Key, MouseButton};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Modifiers {
    pub shift: bool,
    pub ctrl: bool,
    pub alt: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum MouseKind {
    Press,
    Hold,
    Release,
    WheelUp,
    WheelDown,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct MouseInput {
    pub kind: MouseKind,
    pub button: Option<MouseButton>,
    pub x: u16,
    pub y: u16,
    pub modifiers: Modifiers,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum InputEvent {
    Key(Key),
    Mouse(MouseInput),
    /// Standard word/line editing commands decoded from modified key sequences
    /// (Ctrl/Alt+Backspace, Ctrl+Delete, Ctrl+Left/Right, Ctrl+Home/End).
    WordLeft,
    WordRight,
    DeleteWordBack,
    DeleteWordForward,
    BufferStart,
    BufferEnd,
    Unsupported,
    Closed,
}

impl From<termion::event::Event> for InputEvent {
    fn from(event: termion::event::Event) -> Self {
        match event {
            termion::event::Event::Key(key) => InputEvent::Key(key),
            termion::event::Event::Mouse(mouse) => match mouse {
                termion::event::MouseEvent::Press(button, x, y) => InputEvent::Mouse(MouseInput {
                    kind: if matches!(button, MouseButton::WheelUp) {
                        MouseKind::WheelUp
                    } else if matches!(button, MouseButton::WheelDown) {
                        MouseKind::WheelDown
                    } else {
                        MouseKind::Press
                    },
                    button: Some(button),
                    x,
                    y,
                    modifiers: Modifiers::default(),
                }),
                termion::event::MouseEvent::Hold(x, y) => InputEvent::Mouse(MouseInput {
                    kind: MouseKind::Hold,
                    button: None,
                    x,
                    y,
                    modifiers: Modifiers::default(),
                }),
                termion::event::MouseEvent::Release(x, y) => InputEvent::Mouse(MouseInput {
                    kind: MouseKind::Release,
                    button: None,
                    x,
                    y,
                    modifiers: Modifiers::default(),
                }),
            },
            _ => InputEvent::Unsupported,
        }
    }
}

#[derive(Debug, PartialEq, Eq)]
enum ParseResult {
    Event(InputEvent, usize),
    NeedMore,
}

fn decode_sgr_mouse(seq: &[u8]) -> Option<MouseInput> {
    // seq is "<cb;cx;cyM" or "...m"
    if seq.len() < 5 || seq[0] != b'<' {
        return None;
    }
    let final_byte = *seq.last()?;
    if final_byte != b'M' && final_byte != b'm' {
        return None;
    }
    let body = std::str::from_utf8(&seq[1..seq.len() - 1]).ok()?;
    let mut parts = body.split(';');
    let cb: u16 = parts.next()?.parse().ok()?;
    let x: u16 = parts.next()?.parse().ok()?;
    let y: u16 = parts.next()?.parse().ok()?;
    let modifiers = Modifiers {
        shift: cb & 4 != 0,
        alt: cb & 8 != 0,
        ctrl: cb & 16 != 0,
    };
    let motion = cb & 32 != 0;
    let wheel = cb & 64 != 0;
    let button_bits = cb & 3;
    if wheel {
        let kind = match button_bits {
            0 => MouseKind::WheelUp,
            1 => MouseKind::WheelDown,
            _ => return None,
        };
        return Some(MouseInput {
            kind,
            button: Some(if button_bits == 0 {
                MouseButton::WheelUp
            } else {
                MouseButton::WheelDown
            }),
            x,
            y,
            modifiers,
        });
    }
    let button = match button_bits {
        0 => Some(MouseButton::Left),
        1 => Some(MouseButton::Middle),
        2 => Some(MouseButton::Right),
        _ => None,
    };
    let kind = if final_byte == b'm' {
        MouseKind::Release
    } else if motion {
        MouseKind::Hold
    } else {
        MouseKind::Press
    };
    Some(MouseInput {
        kind,
        button,
        x,
        y,
        modifiers,
    })
}

fn parse_one(bytes: &[u8]) -> ParseResult {
    let first = bytes[0];
    if first == 0x1b {
        if bytes.len() == 1 {
            return ParseResult::NeedMore;
        }
        match bytes[1] {
            b'[' => {
                if bytes.len() >= 3 && bytes[2] == b'<' {
                    if let Some(end) = bytes
                        .iter()
                        .position(|b| *b == b'M' || *b == b'm')
                    {
                        if let Some(mouse) = decode_sgr_mouse(&bytes[2..=end]) {
                            return ParseResult::Event(InputEvent::Mouse(mouse), end + 1);
                        }
                        return ParseResult::Event(InputEvent::Unsupported, end + 1);
                    }
                    return ParseResult::NeedMore;
                }
                let end = bytes
                    .iter()
                    .enumerate()
                    .skip(2)
                    .find(|(_, b)| (0x40..=0x7e).contains(*b));
                let Some((end, _)) = end else {
                    return ParseResult::NeedMore;
                };
                let final_byte = bytes[end];
                let params = std::str::from_utf8(&bytes[2..end]).unwrap_or("");
                let mut parts = params.split(';');
                let first = parts.next().unwrap_or("");
                let modifier = parts.next().and_then(|part| part.parse::<u16>().ok());
                // xterm modifier values are 1 + bitmask: shift=1, alt=2, ctrl=4.
                let ctrl = modifier.is_some_and(|value| value >= 5 && (value - 1) & 4 != 0);
                let event: Option<InputEvent> = match final_byte {
                    b'A' => Some(InputEvent::Key(Key::Up)),
                    b'B' => Some(InputEvent::Key(Key::Down)),
                    b'C' => Some(if ctrl {
                        InputEvent::WordRight
                    } else {
                        InputEvent::Key(Key::Right)
                    }),
                    b'D' => Some(if ctrl {
                        InputEvent::WordLeft
                    } else {
                        InputEvent::Key(Key::Left)
                    }),
                    b'H' => Some(if ctrl {
                        InputEvent::BufferStart
                    } else {
                        InputEvent::Key(Key::Home)
                    }),
                    b'F' => Some(if ctrl {
                        InputEvent::BufferEnd
                    } else {
                        InputEvent::Key(Key::End)
                    }),
                    b'~' => match first.parse::<u8>().ok() {
                        Some(1) | Some(7) if ctrl => Some(InputEvent::BufferStart),
                        Some(4) | Some(8) if ctrl => Some(InputEvent::BufferEnd),
                        Some(3) if ctrl => Some(InputEvent::DeleteWordForward),
                        Some(1) | Some(7) => Some(InputEvent::Key(Key::Home)),
                        Some(4) | Some(8) => Some(InputEvent::Key(Key::End)),
                        Some(2) => Some(InputEvent::Key(Key::Insert)),
                        Some(3) => Some(InputEvent::Key(Key::Delete)),
                        Some(5) => Some(InputEvent::Key(Key::PageUp)),
                        Some(6) => Some(InputEvent::Key(Key::PageDown)),
                        Some(n @ 11..=24) => Some(InputEvent::Key(Key::F(n - 10))),
                        _ => None,
                    },
                    b'u' => match first.parse::<u8>().ok() {
                        Some(127) | Some(8) if ctrl => Some(InputEvent::DeleteWordBack),
                        Some(3) if ctrl => Some(InputEvent::DeleteWordForward),
                        Some(1) | Some(7) if ctrl => Some(InputEvent::BufferStart),
                        Some(4) | Some(8) if ctrl => Some(InputEvent::BufferEnd),
                        _ => None,
                    },
                    _ => None,
                };
                return ParseResult::Event(event.unwrap_or(InputEvent::Unsupported), end + 1);
            }
            b'O' => {
                if bytes.len() < 3 {
                    return ParseResult::NeedMore;
                }
                let key = match bytes[2] {
                    b'P' => Some(Key::F(1)),
                    b'Q' => Some(Key::F(2)),
                    b'R' => Some(Key::F(3)),
                    b'S' => Some(Key::F(4)),
                    b'A' => Some(Key::Up),
                    b'B' => Some(Key::Down),
                    b'C' => Some(Key::Right),
                    b'D' => Some(Key::Left),
                    _ => None,
                };
                return ParseResult::Event(
                    key.map(InputEvent::Key).unwrap_or(InputEvent::Unsupported),
                    3,
                );
            }
            b'\x7f' | b'\x08' => {
                return ParseResult::Event(InputEvent::DeleteWordBack, 2);
            }
            _ => {
                // ESC followed by an unknown byte: emit Esc and let the next
                // byte be processed on its own.
                return ParseResult::Event(InputEvent::Key(Key::Esc), 1);
            }
        }
    }
    match first {
        0x09 => return ParseResult::Event(InputEvent::Key(Key::Char('\t')), 1),
        0x0a | 0x0d => {
            return ParseResult::Event(InputEvent::Key(Key::Char('\n')), 1)
        }
        0x7f => return ParseResult::Event(InputEvent::Key(Key::Backspace), 1),
        // Ctrl+Backspace commonly arrives as 0x08; Ctrl+W is the readline
        // word-delete chord and is decoded to the same semantic command.
        0x08 | 0x17 => return ParseResult::Event(InputEvent::DeleteWordBack, 1),
        0x01..=0x1a => {
            let ch = (b'a' + (first - 1)) as char;
            return ParseResult::Event(InputEvent::Key(Key::Ctrl(ch)), 1);
        }
        0x00 | 0x1c..=0x1f => return ParseResult::Event(InputEvent::Unsupported, 1),
        b if b < 0x80 => {
            return ParseResult::Event(InputEvent::Key(Key::Char(b as char)), 1)
        }
        _ => {}
    }
    let width = if first & 0b1110_0000 == 0b1100_0000 {
        2
    } else if first & 0b1111_0000 == 0b1110_0000 {
        3
    } else if first & 0b1111_1000 == 0b1111_0000 {
        4
    } else {
        return ParseResult::Event(InputEvent::Unsupported, 1);
    };
    if bytes.len() < width {
        return ParseResult::NeedMore;
    }
    match std::str::from_utf8(&bytes[..width]) {
        Ok(text) => {
            let ch = text.chars().next().unwrap_or('\u{fffd}');
            ParseResult::Event(InputEvent::Key(Key::Char(ch)), width)
        }
        Err(_) => ParseResult::Event(InputEvent::Unsupported, 1),
    }
}

pub struct Decoder {
    bytes: VecDeque<u8>,
}

impl Decoder {
    pub(crate) fn new() -> Self {
        Decoder {
            bytes: VecDeque::new(),
        }
    }

    pub(crate) fn push(&mut self, data: &[u8]) {
        self.bytes.extend(data.iter().copied());
    }

    /// Returns queued events. With `flush_esc`, a lone/short ESC prefix is
    /// emitted as `Key::Esc` instead of waiting for more bytes.
    pub(crate) fn drain(&mut self, flush_esc: bool) -> Vec<InputEvent> {
        let mut events = Vec::new();
        loop {
            if self.bytes.is_empty() {
                break;
            }
            let slice: Vec<u8> = self.bytes.iter().copied().collect();
            match parse_one(&slice) {
                ParseResult::Event(event, used) => {
                    for _ in 0..used {
                        self.bytes.pop_front();
                    }
                    events.push(event);
                }
                ParseResult::NeedMore => {
                    if flush_esc {
                        self.bytes.pop_front();
                        events.push(InputEvent::Key(Key::Esc));
                        continue;
                    }
                    break;
                }
            }
        }
        events
    }

    pub(crate) fn has_pending_escape(&self) -> bool {
        self.bytes.front() == Some(&0x1b)
    }
}

/// Read raw stdin events forever on a dedicated thread.
pub fn spawn_stdin_reader<F>(fd: RawFd, mut on_event: F) -> std::thread::JoinHandle<()>
where
    F: FnMut(InputEvent) -> bool + Send + 'static,
{
    std::thread::spawn(move || {
        let mut decoder = Decoder::new();
        let mut buffer = [0u8; 4096];
        loop {
            for event in decoder.drain(false) {
                if !on_event(event) {
                    return;
                }
            }
            let timeout_ms: libc::c_int = if decoder.has_pending_escape() { 25 } else { -1 };
            let mut poll_fd = libc::pollfd {
                fd,
                events: libc::POLLIN,
                revents: 0,
            };
            let ready = unsafe { libc::poll(&mut poll_fd, 1, timeout_ms) };
            if ready < 0 {
                if std::io::Error::last_os_error().kind() == std::io::ErrorKind::Interrupted {
                    continue;
                }
                return;
            }
            if ready == 0 {
                for event in decoder.drain(true) {
                    if !on_event(event) {
                        return;
                    }
                }
                continue;
            }
            let read = unsafe { libc::read(fd, buffer.as_mut_ptr().cast(), buffer.len()) };
            if read < 0 {
                if std::io::Error::last_os_error().kind() == std::io::ErrorKind::Interrupted {
                    continue;
                }
                return;
            }
            if read == 0 {
                for event in decoder.drain(true) {
                    let _ = on_event(event);
                }
                let _ = on_event(InputEvent::Closed);
                return;
            }
            decoder.push(&buffer[..read as usize]);
        }
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn decode_all(bytes: &[u8]) -> Vec<InputEvent> {
        let mut decoder = Decoder::new();
        decoder.push(bytes);
        decoder.drain(true)
    }

    #[test]
    fn parses_right_drag_motion_with_shift_modifier() {
        let events = decode_all(b"\x1b[<38;10;8M\x1b[<38;12;9M\x1b[<2;12;9m");
        assert_eq!(events.len(), 3);
        match &events[0] {
            InputEvent::Mouse(mouse) => {
                assert_eq!(mouse.kind, MouseKind::Hold);
                assert_eq!(mouse.button, Some(MouseButton::Right));
                assert!(mouse.modifiers.shift);
                assert_eq!((mouse.x, mouse.y), (10, 8));
            }
            other => panic!("{other:?}"),
        }
        assert!(matches!(&events[2], InputEvent::Mouse(m) if m.kind == MouseKind::Release));
    }

    #[test]
    fn parses_shift_left_drag_and_function_keys_and_ctrl() {
        let events = decode_all(b"\x1b[<4;5;6M\x1b[<36;7;8M\x1bOP\x1bOQ\x13");
        assert!(matches!(&events[0], InputEvent::Mouse(m) if m.kind == MouseKind::Press && m.modifiers.shift && m.button == Some(MouseButton::Left)));
        assert!(matches!(&events[1], InputEvent::Mouse(m) if m.kind == MouseKind::Hold && m.modifiers.shift));
        assert_eq!(events[2], InputEvent::Key(Key::F(1)));
        assert_eq!(events[3], InputEvent::Key(Key::F(2)));
        assert_eq!(events[4], InputEvent::Key(Key::Ctrl('s')));
    }

    #[test]
    fn decodes_word_editing_shortcuts() {
        let events = decode_all(
            b"\x1b[1;5D\x1b[1;5C\x1b[3;5~\x1b[127;5u\x1b\x7f\x08\x17\x1b[1;5H\x1b[1;5F\x1b[3;5~\x1b[3~",
        );
        assert_eq!(
            events,
            vec![
                InputEvent::WordLeft,
                InputEvent::WordRight,
                InputEvent::DeleteWordForward,
                InputEvent::DeleteWordBack,
                InputEvent::DeleteWordBack,
                InputEvent::DeleteWordBack,
                InputEvent::DeleteWordBack,
                InputEvent::BufferStart,
                InputEvent::BufferEnd,
                InputEvent::DeleteWordForward,
                InputEvent::Key(Key::Delete),
            ]
        );
    }

    #[test]
    fn lone_escape_emits_after_flush_and_sequences_wait_for_more() {
        let mut decoder = Decoder::new();
        decoder.push(b"\x1b[");
        assert!(decoder.drain(false).is_empty());
        decoder.push(b"5~");
        assert_eq!(decoder.drain(true), vec![InputEvent::Key(Key::PageUp)]);
        let mut decoder = Decoder::new();
        decoder.push(b"\x1b");
        assert!(decoder.drain(false).is_empty());
        assert_eq!(decoder.drain(true), vec![InputEvent::Key(Key::Esc)]);
    }
}
