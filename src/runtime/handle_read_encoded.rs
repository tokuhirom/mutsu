//! `.readchars` and `.getc` of a handle opened with an encoding other than
//! UTF-8 or UTF-16, whose readers live in `handle_read_chars.rs`.

use super::*;
use std::io::Seek;

/// The most bytes one character of `encoding` takes, `None` for an encoding
/// this reader does not handle.
// Cost: O(1).
fn longest_character(encoding: &str) -> Option<usize> {
    match crate::builtins::normalize_builtin_encoding_label(encoding)?.as_str() {
        "ascii" | "iso-8859-1" | "windows-1251" | "windows-1252" => Some(1),
        "windows-932" | "gb2312" => Some(2),
        "gb18030" => Some(4),
        _ => None,
    }
}

impl Interpreter {
    /// The next `count` characters (all that are left without a count) of a
    /// handle in one of the encodings [`longest_character`] knows, `None` for
    /// a handle in any other. A CRLF is one character, as in every text read.
    // Cost: O(n), n = bytes read.
    pub(super) fn read_encoded_chars(
        &mut self,
        handle: &Value,
        count: Option<usize>,
    ) -> Result<Option<String>, RuntimeError> {
        let encoding = self.with_handle_mut(handle, |state| Ok(state.encoding.clone()))?;
        let Some(longest) = longest_character(&encoding) else {
            return Ok(None);
        };
        let mut chars = 0;
        let mut text = String::new();
        while count.is_none_or(|count| chars < count) {
            let left = count.map_or(8192, |count| count - chars);
            let (piece, at_end) = if longest == 1 {
                let bytes = self.read_bytes_from_handle_value(handle, left)?;
                (self.decode_with_encoding(&bytes, &encoding)?, bytes.is_empty())
            } else {
                let piece = self.read_one_encoded_char(handle, &encoding, longest)?;
                let at_end = piece.is_empty();
                (piece, at_end)
            };
            if at_end {
                break;
            }
            // The two halves of a CRLF may come in different pieces.
            let split = text.ends_with('\r') && piece.starts_with('\n');
            chars += piece.chars().count() - piece.matches("\r\n").count() - usize::from(split);
            text.push_str(&piece);
        }
        if count.is_some() && text.ends_with('\r') {
            text.push_str(&self.take_line_feed(handle)?);
        }
        Ok(Some(crate::runtime::utils::translate_nl_in(text)))
    }

    /// One character of a multi-byte encoding: bytes are added until they
    /// decode. Empty at the end of the handle.
    // Cost: O(1), a character has at most four bytes.
    fn read_one_encoded_char(
        &mut self,
        handle: &Value,
        encoding: &str,
        longest: usize,
    ) -> Result<String, RuntimeError> {
        let mut bytes = Vec::with_capacity(longest);
        loop {
            let next = self.read_bytes_from_handle_value(handle, 1)?;
            let at_end = next.is_empty();
            bytes.extend(next);
            match self.decode_with_encoding(&bytes, encoding) {
                Err(_) if !at_end && bytes.len() < longest => {}
                decoded => return decoded,
            }
        }
    }

    /// The line feed right after a carriage return just read, or nothing: any
    /// other byte stays in the file. Only a file can give a byte back.
    // Cost: O(1).
    fn take_line_feed(&mut self, handle: &Value) -> Result<&'static str, RuntimeError> {
        let is_file = self
            .with_handle_mut(handle, |state| Ok(matches!(state.target, IoHandleTarget::File)))?;
        if !is_file {
            return Ok("");
        }
        match self.read_bytes_from_handle_value(handle, 1)?.as_slice() {
            [] => Ok(""),
            [b'\n'] => Ok("\n"),
            _ => self.with_handle_mut(handle, |state| {
                if let Some(file) = state.file.as_mut() {
                    file.seek(std::io::SeekFrom::Current(-1)).map_err(|err| {
                        super::exit_aware_read::read_error(err, "Reading from filehandle failed")
                    })?;
                }
                Ok("")
            }),
        }
    }
}
