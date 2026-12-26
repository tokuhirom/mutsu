use super::*;

impl Interpreter {

    /// Encode to a buffer whose element width matches the encoding's contract.
    // Cost: O(n + p + r), n = input bytes, p = replacement bytes, r = output bytes.
    pub(crate) fn encode_string_buffer(
        &self,
        input: &str,
        written: &str,
        replacement: Option<&str>,
    ) -> Result<Value, RuntimeError> {
        let encoding = self
            .io.find_encoding(written)
            .map(|e| e.name.as_str())
            .unwrap_or(written)
            .to_lowercase();
        let class = match encoding.as_str() {
            "utf16" | "utf-16" => "utf16",
            "utf8" | "utf-8" => "utf8",
            _ => "Blob[uint8]",
        };
        let bytes = self.encode_with_encoding_and_replacement(input, written, replacement)?;
        Ok(crate::value::value_buf::make_buf_from_raw_bytes(
            Symbol::intern(class),
            bytes,
        ))
    }

    pub(super) fn encode_with_encoding_and_replacement(
        &self,
        input: &str,
        encoding_name: &str,
        replacement: Option<&str>,
    ) -> Result<Vec<u8>, RuntimeError> {
        let encoding = self
            .io.find_encoding(encoding_name)
            .map(|e| e.name.as_str())
            .unwrap_or(encoding_name)
            .to_lowercase();

        if let Some(repl) = replacement {
            // Unicode encodings represent every input character; encoding_rs
            // deliberately encodes UTF-16 labels as UTF-8, so do not send the
            // UTF-16 replacement path through its encoder.
            if matches!(
                encoding.as_str(),
                "utf8" | "utf-8" | "utf8-c8" | "utf16" | "utf-16"
                    | "utf16le" | "utf-16le" | "utf16be" | "utf-16be"
            ) {
                return self.encode_with_encoding(input, &encoding);
            }
            // A replacement is text in the target codec, and must itself be
            // encodable, even when the input needs no replacement.
            let repl_encoded = self.encode_with_encoding(repl, encoding_name)?;
            match encoding.as_str() {
                "ascii" => {
                    return Ok(input
                        .chars()
                        .flat_map(|ch| {
                            if (ch as u32) <= 0x7F {
                                vec![ch as u8]
                            } else {
                                repl_encoded.clone()
                            }
                        })
                        .collect());
                }
                "iso-8859-1" => {
                    return Ok(input
                        .chars()
                        .flat_map(|ch| {
                            if (ch as u32) <= 0xFF {
                                vec![ch as u8]
                            } else {
                                repl_encoded.clone()
                            }
                        })
                        .collect());
                }
                _ => {
                    if let Some(enc) = crate::runtime::methods_string_codec::lookup_encoding_rs_codec(&encoding) {
                        let mut result = Vec::new();
                        for ch in input.chars() {
                            let s = ch.to_string();
                            let (encoded, _enc, had_errors) = enc.encode(&s);
                            if had_errors || !crate::runtime::methods_string_codec::char_is_encodable(ch, &encoded, enc) {
                                result.extend_from_slice(&repl_encoded);
                            } else {
                                result.extend_from_slice(&encoded);
                            }
                        }
                        return Ok(result);
                    }
                }
            }
        }
        self.encode_with_encoding(input, encoding_name)
    }



    // Cost: O(n + e), n = input bytes, e = encoding registry name bytes.
    pub(crate) fn encode_with_encoding(
        &self,
        input: &str,
        encoding_name: &str,
    ) -> Result<Vec<u8>, RuntimeError> {
        let encoding = self
            .io.find_encoding(encoding_name)
            .map(|e| e.name.as_str())
            .unwrap_or(encoding_name)
            .to_lowercase();

        // The exposed codepoints: a doubled marker is one literal U+10FFFD
        // (ADR-17800); utf8-c8 reads the escape itself.
        let exposed = if encoding == "utf8-c8" {
            std::borrow::Cow::Borrowed(input)
        } else {
            super::utf8_c8::unescape_literal_marker(input)
        };
        let input: &str = &exposed;
        match encoding.as_str() {
            "utf8-c8" => Ok(super::utf8_c8::encode_utf8_c8(input)),
            "ascii" => {
                for ch in input.chars() {
                    if (ch as u32) > 0x7F {
                        return Err(encode_codepoint_error("ascii", ch));
                    }
                }
                Ok(input.bytes().collect())
            }
            "iso-8859-1" => {
                for ch in input.chars() {
                    if (ch as u32) > 0xFF {
                        return Err(encode_codepoint_error("iso-8859-1", ch));
                    }
                }
                Ok(input.chars().map(|c| c as u8).collect())
            }
            "utf16" | "utf16le" | "utf-16" | "utf-16le" => {
                Ok(input.encode_utf16().flat_map(|u| u.to_le_bytes()).collect())
            }
            "utf16be" | "utf-16be" => Ok(input.encode_utf16().flat_map(|u| u.to_be_bytes()).collect()),
            _ => {
                if let Some(enc) = crate::runtime::methods_string_codec::lookup_encoding_rs_codec(&encoding) {
                    for ch in input.chars() {
                        let s = ch.to_string();
                        let (encoded, _, had_errors) = enc.encode(&s);
                        if had_errors || !crate::runtime::methods_string_codec::char_is_encodable(ch, &encoded, enc) {
                            return Err(encode_codepoint_error(&encoding, ch));
                        }
                    }
                    if matches!(encoding.as_str(), "windows-1251" | "windows-1252") {
                        return Ok(crate::runtime::methods_string_codec::encode_single_byte_with_encoding_rs(input, enc));
                    }
                    let (encoded, _used_encoding, _had_errors) = enc.encode(input);
                    return Ok(encoded.into_owned());
                }
                if self.io.find_encoding(encoding_name).is_none() {
                    return Err(unknown_encoding_error(encoding_name));
                }
                Ok(input.as_bytes().to_vec())
            }
        }
    }


    /// Decode `bytes` for an IO read, a socket, a `Proc` or `.decode`: the
    /// label is first resolved through the user encoding registry, then decoded
    /// by the one builtin decoder `Blob.decode` and `nqp::decode` use
    /// (`builtins::decode_bytes_with_encoding_label`, ADR-0118 §2.4), which
    /// also NFC-normalizes the result as rakudo's NFG strings are. This used
    /// to be a second copy of that decoder minus the normalization, so a
    /// slurped file and a decoded Blob of the same bytes differed.
    // Cost: O(n), n = bytes.
    pub(super) fn decode_with_encoding(
        &self,
        bytes: &[u8],
        encoding_name: &str,
    ) -> Result<String, RuntimeError> {
        let encoding = self
            .io.find_encoding(encoding_name)
            .map(|e| e.name.as_str())
            .unwrap_or(encoding_name)
            .to_lowercase();
        if let Some(decoded) = crate::builtins::decode_bytes_with_encoding_label(bytes, &encoding) {
            return decoded;
        }
        // A label the builtin table does not know: an encoding_rs codec, else
        // lossy UTF-8 (an IO handle opened with an unrecognised name).
        if let Some(enc) = crate::runtime::methods_string_codec::lookup_encoding_rs_codec(&encoding) {
            let (decoded, _used_encoding, _had_errors) = enc.decode(bytes);
            return Ok(crate::grapheme_break::escape_literal_marker_owned(crate::builtins::nfc(
                decoded.into_owned(),
            )));
        }
        Ok(crate::grapheme_break::escape_literal_marker_owned(crate::builtins::nfc(
            String::from_utf8_lossy(bytes).into_owned(),
        )))
    }

    /// [`Self::decode_with_encoding`] of a buffer that is there as a whole
    /// (`Blob.decode`, `IO::Path.slurp`), not read off a handle: rakudo reads
    /// a byte ASCII has no character for as signed there, and says so.
    // Cost: O(n), n = bytes.
    pub(super) fn decode_whole_with_encoding(
        &self,
        bytes: &[u8],
        encoding_name: &str,
    ) -> Result<String, RuntimeError> {
        let ascii = self
            .io.find_encoding(encoding_name)
            .map_or(encoding_name, |e| e.name.as_str())
            .eq_ignore_ascii_case("ascii");
        if ascii && let Some(byte) = bytes.iter().find(|b| !b.is_ascii()) {
            return Err(RuntimeError::new(format!(
                "Will not decode invalid ASCII (code point ({}) < 0 found)",
                byte.cast_signed()
            )));
        }
        self.decode_with_encoding(bytes, encoding_name)
    }

    /// Decode bytes with an optional replacement string for unmappable/invalid
    /// sequences.  When `replacement` is `None` and the input contains errors,
    /// a `RuntimeError` is raised (Raku strict-decode semantics).  When
    /// `replacement` is `Some(r)`, every error sequence is replaced by `r`.
    pub(crate) fn decode_with_encoding_and_replacement(
        &self,
        bytes: &[u8],
        encoding_name: &str,
        replacement: Option<&str>,
    ) -> Result<String, RuntimeError> {
        // Without a replacement this IS the strict decode.
        let Some(repl) = replacement else {
            return self.decode_whole_with_encoding(bytes, encoding_name);
        };
        let c8 = self
            .io.find_encoding(encoding_name)
            .map_or(encoding_name, |e| e.name.as_str())
            .eq_ignore_ascii_case("utf8-c8");
        // utf8-c8 escapes its own valid codepoints beside its synthetics;
        // every other decode escapes a literal U+10FFFD here (ADR-17800).
        self.decode_with_replacement(bytes, encoding_name, repl)
            .map(|s| {
                let s = crate::builtins::nfc(s);
                if c8 { s } else { crate::grapheme_break::escape_literal_marker_owned(s) }
            })
    }

    /// The lenient half of [`Self::decode_with_encoding_and_replacement`]:
    /// every invalid sequence becomes `replacement`. Normalized by the caller.
    fn decode_with_replacement(
        &self,
        bytes: &[u8],
        encoding_name: &str,
        repl: &str,
    ) -> Result<String, RuntimeError> {
        let replacement = Some(repl);
        let encoding = self
            .io.find_encoding(encoding_name)
            .map(|e| e.name.as_str())
            .unwrap_or(encoding_name)
            .to_lowercase();

        match encoding.as_str() {
            "utf8-c8" => Ok(super::utf8_c8::decode_utf8_c8(bytes)),
            "ascii" => Ok(bytes
                .iter()
                .map(|b| {
                    if *b <= 0x7F {
                        (*b as char).to_string()
                    } else {
                        repl.to_string()
                    }
                })
                .collect()),
            "iso-8859-1" => Ok(bytes.iter().map(|b| *b as char).collect()),
            "utf-16" | "utf16" => {
                let (data, be) = if bytes.len() >= 2 && bytes[0] == 0xFE && bytes[1] == 0xFF {
                    (&bytes[2..], true)
                } else if bytes.len() >= 2 && bytes[0] == 0xFF && bytes[1] == 0xFE {
                    (&bytes[2..], false)
                } else {
                    (bytes, false)
                };
                if !data.len().is_multiple_of(2) {
                    return Err(RuntimeError::new(
                        "Malformed UTF-16 stream: odd byte length (terminated mid-code-unit)",
                    ));
                }
                let units: Vec<u16> = data
                    .as_chunks::<2>()
                    .0
                    .iter()
                    .map(|&c| {
                        if be {
                            u16::from_be_bytes(c)
                        } else {
                            u16::from_le_bytes(c)
                        }
                    })
                    .collect();
                decode_utf16_units(&units, replacement)
            }
            "utf-16le" | "utf16le" => {
                if !bytes.len().is_multiple_of(2) {
                    return Err(RuntimeError::new(
                        "Malformed UTF-16 stream: odd byte length (terminated mid-code-unit)",
                    ));
                }
                let units: Vec<u16> = bytes
                    .as_chunks::<2>()
                    .0
                    .iter()
                    .map(|&c| u16::from_le_bytes(c))
                    .collect();
                decode_utf16_units(&units, replacement)
            }
            "utf-16be" | "utf16be" => {
                if !bytes.len().is_multiple_of(2) {
                    return Err(RuntimeError::new(
                        "Malformed UTF-16BE stream: odd byte length (terminated mid-code-unit)",
                    ));
                }
                let units: Vec<u16> = bytes
                    .as_chunks::<2>()
                    .0
                    .iter()
                    .map(|&c| u16::from_be_bytes(c))
                    .collect();
                decode_utf16_units(&units, replacement)
            }
            "utf-8" | "utf8" => match std::str::from_utf8(bytes) {
                Ok(s) => Ok(s.strip_prefix('\u{FEFF}').unwrap_or(s).to_string()),
                Err(_) => Ok(crate::runtime::methods_string_codec::decode_utf8_with_replacement(bytes, repl)),
            },
            _ => {
                if let Some(enc) = crate::runtime::methods_string_codec::lookup_encoding_rs_codec(&encoding) {
                    return Self::decode_encoding_rs(enc, bytes, replacement);
                }
                Ok(String::from_utf8_lossy(bytes).into_owned())
            }
        }
    }
}

/// Shared replacement policy for `Str.encode` and builtin encoders.
pub(super) fn encoding_replacement(value: Option<&Value>) -> Option<String> {
    match value.map(Value::view) {
        Some(ValueView::Bool(false)) | None => None,
        Some(ValueView::Bool(true)) => Some("?".to_string()),
        _ => value.map(Value::to_string_value),
    }
}

/// Raku's human-readable name for an encoding, used in encode error
/// messages (e.g. `ascii` -> `ASCII`, `windows-1252` -> `Windows-1252`).
fn encoding_display_name(enc: &str) -> String {
    match enc {
        "ascii" => "ASCII".to_string(),
        "iso-8859-1" | "latin1" => "Latin-1".to_string(),
        _ if enc.starts_with("windows-") => format!("Windows-{}", &enc["windows-".len()..]),
        _ if enc.starts_with("utf") => enc.to_uppercase(),
        _ => enc.to_string(),
    }
}

impl Interpreter {
    /// Dies with `X::Encoding::Unknown` unless `name` names an encoding.
    // Cost: O(e), e = registered encodings.
    pub(crate) fn require_encoding(&self, name: &str) -> Result<(), RuntimeError> {
        let known = name == "bin"
            || self.io.find_encoding(name).is_some()
            || crate::runtime::methods_string_codec::lookup_encoding_rs_codec(&name.to_lowercase())
                .is_some();
        if known {
            Ok(())
        } else {
            Err(unknown_encoding_error(name))
        }
    }

    /// [`Self::require_encoding`] of the `:enc` among `args`, if there is one.
    // Cost: O(a + e), a = arguments, e = registered encodings.
    pub(crate) fn require_named_encoding(&self, args: &[Value]) -> Result<(), RuntimeError> {
        for arg in args {
            if let ValueView::Pair(key, name) = arg.view()
                && key == "enc"
                && let Some(name) = encoding_option(name)
            {
                self.require_encoding(&name)?;
            }
        }
        Ok(())
    }
}

/// The encoding an `:enc` option names; an undefined one (`:enc(Str)`) names
/// none, as if it were not given.
// Cost: O(n), n = bytes of the name.
pub(crate) fn encoding_option(value: &Value) -> Option<String> {
    crate::runtime::types::value_is_defined(value).then(|| value.to_string_value())
}

/// The `X::Encoding::Unknown` of a name no encoding has.
// Cost: O(n), n = bytes of `name`.
fn unknown_encoding_error(name: &str) -> RuntimeError {
    let mut attrs = crate::value::ValueMap::default();
    attrs.insert(
        "message".to_string(),
        Value::str(format!("Unknown string encoding '{name}'")),
    );
    attrs.insert("name".to_string(), Value::str_from(name));
    RuntimeError::typed("X::Encoding::Unknown", attrs)
}

/// The `X::AdHoc` message Raku raises when a codepoint cannot be encoded.
fn encode_codepoint_error(enc: &str, ch: char) -> RuntimeError {
    RuntimeError::new(format!(
        "Error encoding {} string: could not encode codepoint {}",
        encoding_display_name(enc),
        ch as u32
    ))
}

/// Strict ASCII decode: every byte must be <= 0x7F, otherwise Raku throws
/// `X::Str::Encode`-style "Will not decode invalid ASCII" rather than
/// silently substituting a replacement character.
/// Decode UTF-16 code units. Without a `replacement`, an unpaired surrogate
/// is malformed and throws (matching Rakudo, which strictly rejects invalid
/// UTF-16); with one, each invalid unit becomes the replacement string.
fn decode_utf16_units(
    units: &[u16],
    replacement: Option<&str>,
) -> Result<String, RuntimeError> {
    match replacement {
        Some(repl) => Ok(char::decode_utf16(units.iter().copied())
            .map(|r| r.map(String::from).unwrap_or_else(|_| repl.to_string()))
            .collect()),
        None => char::decode_utf16(units.iter().copied())
            .map(|r| r.map_err(|_| ()))
            .collect::<Result<String, ()>>()
            .map_err(|()| {
                RuntimeError::new("Malformed UTF-16 string: unpaired surrogate (line 1)")
            }),
    }
}
