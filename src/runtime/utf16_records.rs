//! Reading one record (`.get`, `.lines`) of a UTF-16 text file.
//!
//! A line separator is text, so it is looked for as the code units it has in
//! the file: two bytes each, in the file's byte order, at an even offset.

use super::handle_read::read_record_bytes;
use super::*;

/// Whether `encoding` is one of the UTF-16 encodings.
// Cost: O(1).
pub(super) fn is_utf16(encoding: &str) -> bool {
    matches!(
        encoding.to_ascii_lowercase().as_str(),
        "utf16" | "utf-16" | "utf16le" | "utf-16le" | "utf16be" | "utf-16be"
    )
}

/// The next record of the file handle `state`; `None` at the end of the file.
/// Plain `utf16` takes its byte order from a byte order mark at the start,
/// and is little-endian without one.
// Cost: O(b), b = bytes of the record.
pub(super) fn read(
    state: &mut IoHandleState,
    encoding: &str,
) -> Result<Option<String>, RuntimeError> {
    let IoHandleState {
        file,
        seq_reader,
        line_separators,
        line_chomp,
        utf16_detected_be,
        ..
    } = state;
    let mut first = Vec::new();
    let be = match encoding.to_ascii_lowercase().as_str() {
        "utf16be" | "utf-16be" => true,
        "utf16le" | "utf-16le" => false,
        _ => match *utf16_detected_be {
            Some(be) => be,
            None => {
                let mut mark = [0u8; 2];
                let mut have = 0;
                while have < 2 {
                    let n = match (seq_reader.as_mut(), file.as_mut()) {
                        (Some(reader), _) => reader.read(&mut mark[have..]),
                        (None, Some(file)) => file.read(&mut mark[have..]),
                        (None, None) => Ok(0),
                    }
                    .map_err(|err| exit_aware_read::read_error(err, "Reading from filehandle failed"))?;
                    if n == 0 {
                        break;
                    }
                    have += n;
                }
                let be = have == 2 && mark == [0xFE, 0xFF];
                if have > 0 {
                    *utf16_detected_be = Some(be);
                }
                if !be && mark != [0xFF, 0xFE] {
                    first = mark[..have].to_vec();
                }
                be
            }
        },
    };
    // As in rakudo, the decoder of UTF-16 keeps a CR-LF as the two characters
    // it is: `\n` ends a line, and `\r` stays in it.
    let separators: Vec<Vec<u8>> = line_separators
        .iter()
        .filter(|sep| !sep.ends_with(b"\r\n"))
        .map(|sep| {
            String::from_utf8_lossy(sep)
                .encode_utf16()
                .flat_map(|unit| if be { unit.to_be_bytes() } else { unit.to_le_bytes() })
                .collect()
        })
        .collect();
    let chomp = *line_chomp;
    let record = match (seq_reader.as_mut(), file.as_mut()) {
        (Some(reader), _) => {
            read_record_bytes(&mut first.as_slice().chain(reader), &separators, chomp, 2)?
        }
        (None, Some(file)) if first.is_empty() => {
            handle_record_read::read_file_record(file, &separators, chomp, 2)?
        }
        (None, Some(file)) => {
            read_record_bytes(&mut first.as_slice().chain(file), &separators, chomp, 2)?
        }
        (None, None) => {
            return Err(RuntimeError::new("IO::Handle is not attached to a file"));
        }
    };
    let Some(bytes) = record else {
        return Ok(None);
    };
    let (units, rest) = bytes.as_chunks::<2>();
    if !rest.is_empty() {
        return Err(RuntimeError::new(
            "Malformed UTF-16 stream: odd byte length (terminated mid-code-unit)",
        ));
    }
    let units = units.iter().map(|&unit| {
        if be {
            u16::from_be_bytes(unit)
        } else {
            u16::from_le_bytes(unit)
        }
    });
    let text = char::decode_utf16(units)
        .collect::<Result<String, _>>()
        .map_err(|_| RuntimeError::new("Malformed UTF-16; unpaired surrogate"))?;
    Ok(Some(crate::grapheme_break::escape_literal_marker_owned(
        crate::builtins::nfc(text),
    )))
}
