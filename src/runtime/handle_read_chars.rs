//! Interpreter-side handle character reading and UTF-8/UTF-16 decoding.
use super::*;

impl Interpreter {
    pub(crate) fn read_utf8_char<R: Read>(reader: &mut R) -> Result<Option<String>, RuntimeError> {
        let mut first = [0u8; 1];
        let n = reader
            .read(&mut first)
            .map_err(|err| super::exit_aware_read::read_error(err, "Failed to read"))?;
        if n == 0 {
            return Ok(None);
        }

        let expected_len = match first[0] {
            0x00..=0x7F => 1usize,
            0xC0..=0xDF => 2usize,
            0xE0..=0xEF => 3usize,
            0xF0..=0xF7 => 4usize,
            _ => 1usize,
        };

        let mut bytes = vec![first[0]];
        if expected_len > 1 {
            let mut rest = vec![0u8; expected_len - 1];
            let mut total = 0usize;
            while total < rest.len() {
                let read = reader
                    .read(&mut rest[total..])
                    .map_err(|err| super::exit_aware_read::read_error(err, "Failed to read"))?;
                if read == 0 {
                    break;
                }
                total += read;
            }
            bytes.extend_from_slice(&rest[..total]);
        }

        crate::builtins::decode_utf8_code_point(&bytes).map(Some)
    }

    /// Read one character from a `utf8-c8` (UTF-8 Clean-8) stream. Valid UTF-8
    /// decodes normally; a byte that cannot start/complete a valid sequence
    /// becomes one synthetic grapheme (`decode_utf8_c8`). Continuation bytes of a
    /// rejected sequence are rewound (Seek) so the next read re-examines them.
    fn read_utf8_c8_char<R: Read + std::io::Seek>(
        reader: &mut R,
    ) -> Result<Option<String>, RuntimeError> {
        let io_err = |err| super::exit_aware_read::read_error(err, "Failed to read");
        let mut first = [0u8; 1];
        let n = reader.read(&mut first).map_err(io_err)?;
        if n == 0 {
            return Ok(None);
        }
        let lead = first[0];
        let expected_len = match lead {
            0x00..=0x7F => return Ok(Some((lead as char).to_string())),
            0xC2..=0xDF => 2usize,
            0xE0..=0xEF => 3usize,
            0xF0..=0xF4 => 4usize,
            // Invalid lead byte (lone continuation, 0xC0/0xC1, 0xF5+): one
            // synthetic grapheme for this single byte.
            _ => return Ok(Some(crate::runtime::utf8_c8::decode_utf8_c8(&[lead]))),
        };
        let mut rest = vec![0u8; expected_len - 1];
        let mut total = 0usize;
        while total < rest.len() {
            let r = reader.read(&mut rest[total..]).map_err(io_err)?;
            if r == 0 {
                break;
            }
            total += r;
        }
        let mut bytes = vec![lead];
        bytes.extend_from_slice(&rest[..total]);
        match std::str::from_utf8(&bytes) {
            Ok(s) => Ok(Some(s.to_string())),
            Err(_) => {
                // Invalid sequence: emit a synthetic grapheme for the lead byte
                // and rewind the continuation bytes for the next read.
                reader
                    .seek(std::io::SeekFrom::Current(-(total as i64)))
                    .map_err(io_err)?;
                Ok(Some(crate::runtime::utf8_c8::decode_utf8_c8(&[lead])))
            }
        }
    }

    /// Read one character from a UTF-16 stream.
    /// `big_endian` controls byte order. Handles surrogate pairs.
    fn read_utf16_char<R: Read>(
        reader: &mut R,
        big_endian: bool,
    ) -> Result<Option<String>, RuntimeError> {
        let mut buf = [0u8; 2];
        let n = reader
            .read(&mut buf)
            .map_err(|err| super::exit_aware_read::read_error(err, "Failed to read"))?;
        if n == 0 {
            return Ok(None);
        }
        if n < 2 {
            // Incomplete code unit — replacement char
            return Ok(Some("\u{FFFD}".to_string()));
        }
        let unit = if big_endian {
            u16::from_be_bytes(buf)
        } else {
            u16::from_le_bytes(buf)
        };
        // Check for surrogate pair
        if (0xD800..=0xDBFF).contains(&unit) {
            // High surrogate — read low surrogate
            let mut buf2 = [0u8; 2];
            let n2 = reader
                .read(&mut buf2)
                .map_err(|err| super::exit_aware_read::read_error(err, "Failed to read"))?;
            if n2 < 2 {
                return Ok(Some("\u{FFFD}".to_string()));
            }
            let low = if big_endian {
                u16::from_be_bytes(buf2)
            } else {
                u16::from_le_bytes(buf2)
            };
            let codepoint = 0x10000 + ((unit as u32 - 0xD800) << 10) + (low as u32 - 0xDC00);
            match char::from_u32(codepoint) {
                Some(ch) => Ok(Some(ch.to_string())),
                None => Ok(Some("\u{FFFD}".to_string())),
            }
        } else {
            match char::from_u32(unit as u32) {
                Some(ch) => Ok(Some(ch.to_string())),
                None => Ok(Some("\u{FFFD}".to_string())),
            }
        }
    }

    pub(super) fn read_chars_from_handle_value(
        &mut self,
        handle_value: &Value,
        count: Option<usize>,
    ) -> Result<String, RuntimeError> {
        let out = self.read_chars_from_handle_value_raw(handle_value, count)?;
        // A text-mode read decodes CRLF to a single "\n" (see `translate_nl_in`),
        // so `.readchars(4)` of "a\r\nb\r\n" yields "a\nb\n" like Rakudo.
        Ok(crate::runtime::utils::translate_nl_in(out))
    }

    fn read_chars_from_handle_value_raw(
        &mut self,
        handle_value: &Value,
        count: Option<usize>,
    ) -> Result<String, RuntimeError> {
        let table = std::sync::Arc::clone(&self.io.io_handles);
        self.with_handle_mut(handle_value, |state| {
            if state.closed {
                return Err(RuntimeError::io_closed("handle operation"));
            }
            state.read_attempted = true;
            let encoding = state.encoding.to_lowercase();
            // Determine if this is a utf16 stream and its byte order
            let utf16_auto = matches!(encoding.as_str(), "utf-16" | "utf16");
            let utf16_mode = match encoding.as_str() {
                "utf-16be" | "utf16be" => Some(true),  // big endian
                "utf-16le" | "utf16le" => Some(false), // little endian
                "utf-16" | "utf16" => {
                    // Use previously detected endianness, or default to native
                    Some(
                        state
                            .utf16_detected_be
                            .unwrap_or(cfg!(target_endian = "big")),
                    )
                }
                _ => None,
            };
            match state.target {
                IoHandleTarget::Stdout | IoHandleTarget::Stderr => {
                    Err(RuntimeError::new("Handle not readable"))
                }
                IoHandleTarget::Stdin => table.with_stdin(|mut stdin| {
                    if let Some(limit) = count {
                        if limit == 0 {
                            return Ok(String::new());
                        }
                        let mut out = String::new();
                        for _ in 0..limit {
                            let Some(ch) = Self::read_utf8_char(&mut stdin)? else {
                                state.stream_hit_eof = true;
                                break;
                            };
                            out.push_str(&ch);
                        }
                        Ok(crate::grapheme_break::escape_literal_marker_owned(crate::builtins::nfc(out)))
                    } else {
                        let mut bytes = Vec::new();
                        stdin
                            .read_to_end(&mut bytes)
                            .map_err(|err| super::exit_aware_read::read_error(err, "Failed to read"))?;
                        // Reading to the end consumed the whole stream.
                        state.stream_hit_eof = true;
                        crate::builtins::decode_utf8_handle_text(&bytes)
                    }
                }),
                IoHandleTarget::File => {
                    let file = state
                        .file
                        .as_mut()
                        .ok_or_else(|| RuntimeError::new("IO::Handle is not attached to a file"))?;
                    if let Some(mut big_endian) = utf16_mode {
                        // For utf16 auto-detect: detect BOM on first read
                        if utf16_auto && state.utf16_detected_be.is_none() {
                            let mut bom_buf = [0u8; 2];
                            let n = file.read(&mut bom_buf).map_err(|err| {
                                super::exit_aware_read::read_error(err, "Failed to read")
                            })?;
                            if n >= 2 {
                                if bom_buf[0] == 0xFE && bom_buf[1] == 0xFF {
                                    big_endian = true;
                                    state.utf16_detected_be = Some(true);
                                    // BOM consumed, don't include in output
                                } else if bom_buf[0] == 0xFF && bom_buf[1] == 0xFE {
                                    big_endian = false;
                                    state.utf16_detected_be = Some(false);
                                    // BOM consumed, don't include in output
                                } else {
                                    // No BOM, seek back
                                    state.utf16_detected_be = Some(cfg!(target_endian = "big"));
                                    use std::io::Seek;
                                    let _ = file.seek(std::io::SeekFrom::Current(-2));
                                }
                            }
                        }
                        if let Some(limit) = count {
                            if limit == 0 {
                                return Ok(String::new());
                            }
                            let mut out = String::new();
                            for _ in 0..limit {
                                let Some(ch) = Self::read_utf16_char(file, big_endian)? else {
                                    break;
                                };
                                out.push_str(&ch);
                            }
                            Ok(out)
                        } else {
                            let mut bytes = Vec::new();
                            file.read_to_end(&mut bytes).map_err(|err| {
                                super::exit_aware_read::read_error(err, "Failed to read")
                            })?;
                            // Decode all bytes using the utf16 decoder
                            let units: Vec<u16> = bytes
                                .as_chunks::<2>()
                                .0
                                .iter()
                                .map(|&c| {
                                    if big_endian {
                                        u16::from_be_bytes(c)
                                    } else {
                                        u16::from_le_bytes(c)
                                    }
                                })
                                .collect();
                            Ok(String::from_utf16_lossy(&units))
                        }
                    } else if let Some(limit) = count {
                        if limit == 0 {
                            return Ok(String::new());
                        }
                        let is_c8 = encoding == "utf8-c8";
                        let mut out = String::new();
                        for _ in 0..limit {
                            let ch = if is_c8 {
                                Self::read_utf8_c8_char(file)?
                            } else {
                                Self::read_utf8_char(file)?
                            };
                            let Some(ch) = ch else {
                                break;
                            };
                            out.push_str(&ch);
                        }
                        Ok(if is_c8 {
                            out
                        } else {
                            crate::grapheme_break::escape_literal_marker_owned(crate::builtins::nfc(out))
                        })
                    } else if encoding == "utf8-c8" {
                        let mut bytes = Vec::new();
                        file.read_to_end(&mut bytes)
                            .map_err(|err| super::exit_aware_read::read_error(err, "Failed to read"))?;
                        Ok(crate::runtime::utf8_c8::decode_utf8_c8(&bytes))
                    } else {
                        let mut bytes = Vec::new();
                        file.read_to_end(&mut bytes)
                            .map_err(|err| super::exit_aware_read::read_error(err, "Failed to read"))?;
                        crate::builtins::decode_utf8_handle_text(&bytes)
                    }
                }
                IoHandleTarget::Socket => {
                    let sock = state
                        .socket
                        .as_mut()
                        .ok_or_else(|| RuntimeError::new("Socket not connected"))?;
                    if let Some(limit) = count {
                        if limit == 0 {
                            return Ok(String::new());
                        }
                        let mut out = String::new();
                        for _ in 0..limit {
                            let Some(ch) = Self::read_utf8_char(sock)? else {
                                break;
                            };
                            out.push_str(&ch);
                        }
                        Ok(crate::grapheme_break::escape_literal_marker_owned(crate::builtins::nfc(out)))
                    } else {
                        let mut bytes = Vec::new();
                        sock.read_to_end(&mut bytes)
                            .map_err(|err| super::exit_aware_read::read_error(err, "Failed to read"))?;
                        crate::builtins::decode_utf8_handle_text(&bytes)
                    }
                }
            }
        })
    }

    /// Read up to `count` **grapheme clusters** from a seekable file handle for
    /// `.getc`/`.readchars`: each is a base codepoint plus any codepoints that
    /// extend the same grapheme (combining marks, ZWJ sequences, ...), matching
    /// Rakudo's NFG semantics and mutsu's own grapheme-based `.chars`/`.comb`.
    /// The one codepoint that begins the *next* grapheme is over-read to find
    /// the boundary and then seeked back, so no cross-read pushback state is
    /// needed and a subsequent read sees the correct position.
    ///
    /// Returns `Ok(None)` when this fast path does not apply (non-file target or
    /// a non-default encoding); the caller then falls back to a codepoint read.
    /// Fewer than `count` clusters (incl. `Ok(Some(""))`) means EOF.
    pub(super) fn read_grapheme_from_handle_value(
        &mut self,
        handle_value: &Value,
        count: usize,
    ) -> Result<Option<String>, RuntimeError> {
        use std::io::Seek;
        use crate::grapheme_break::UnicodeSegmentation;
        self.with_handle_mut(handle_value, |state| {
            if state.closed {
                return Err(RuntimeError::io_closed("handle operation"));
            }
            let enc = state.encoding.to_lowercase();
            let is_default_utf8 = enc.is_empty() || enc == "utf-8" || enc == "utf8";
            if !is_default_utf8 || !matches!(state.target, IoHandleTarget::File) {
                // Grapheme-aware read only covers seekable default-utf8 files;
                // let the caller use the plain codepoint path otherwise.
                return Ok(None);
            }
            state.read_attempted = true;
            let file = state
                .file
                .as_mut()
                .ok_or_else(|| RuntimeError::new("IO::Handle is not attached to a file"))?;
            let mut out = String::new();
            for _ in 0..count {
                let Some(mut cluster) = Self::read_utf8_char(file)? else {
                    break; // EOF
                };
                loop {
                    let Some(ch) = Self::read_utf8_char(file)? else {
                        break; // EOF: the cluster ends here
                    };
                    let combined = format!("{cluster}{ch}");
                    if combined.graphemes(true).count() == 1 {
                        // `ch` extends the current grapheme.
                        cluster = combined;
                    } else {
                        // `ch` begins the next grapheme — put it back.
                        file.seek(std::io::SeekFrom::Current(-(ch.len() as i64)))
                            .map_err(|err| RuntimeError::new(format!("Failed to seek: {}", err)))?;
                        break;
                    }
                }
                out.push_str(&cluster);
            }
            // `\r\n` is a single grapheme cluster, so the requested cluster count
            // is preserved when the text-mode decode normalizes it to "\n".
            Ok(Some(crate::runtime::utils::translate_nl_in(
                crate::grapheme_break::escape_literal_marker_owned(crate::builtins::nfc(out)),
            )))
        })
    }
}
