//! Reading one record (`$fh.get`, a user handle's `.lines`) out of a file.
//!
//! A user handle can `.seek`/`.tell`/`.write`/`.read` between two reads, so
//! what a record read leaves behind is the kernel's file offset, exactly
//! after the record. A regular file is read a block at a time and the offset
//! moved back over what follows the record: a few syscalls per record instead
//! of one per byte. Anything else (a pipe, a terminal, a device) cannot give
//! bytes back and is read byte by byte.

use super::handle_read::read_record_bytes;
use super::*;
use std::io::{Seek, SeekFrom};

/// The first block read for a record; each further block doubles the total.
const FIRST_BLOCK: usize = 512;

/// The end of the first record in `buffer` and the length of the separator
/// closing it, trying ends after `from`: the answer `read_record_bytes` gives
/// by testing the separators after every code unit (`unit` bytes).
// Cost: O(n * s), n = bytes tried, s = separators (a byte that ends none of
// them costs one compare each).
fn record_end(
    buffer: &[u8],
    from: usize,
    separators: &[Vec<u8>],
    unit: usize,
) -> Option<(usize, usize)> {
    (from..buffer.len()).filter(|i| (i + 1).is_multiple_of(unit)).find_map(|i| {
        separators
            .iter()
            .filter(|sep| sep.last() == Some(&buffer[i]) && buffer[..=i].ends_with(sep))
            .map(Vec::len)
            .max()
            .map(|matched| (i + 1, matched))
    })
}

/// `read_record_bytes` of a file, leaving its offset right after the record.
// Cost: O(b), b = bytes of the record; O(log b) reads and one seek for a
// regular file, one read per byte for anything else.
pub(super) fn read_file_record(
    file: &mut fs::File,
    separators: &[Vec<u8>],
    chomp: bool,
    unit: usize,
) -> Result<Option<Vec<u8>>, RuntimeError> {
    let regular = file.metadata().is_ok_and(|meta| meta.is_file());
    if !regular || separators.iter().any(Vec::is_empty) {
        return read_record_bytes(file, separators, chomp, unit);
    }
    let failed = |err| super::exit_aware_read::read_error(err, "Reading from filehandle failed");
    let mut buffer = Vec::new();
    loop {
        let have = buffer.len();
        buffer.resize((have * 2).max(FIRST_BLOCK), 0);
        let n = file.read(&mut buffer[have..]).map_err(failed)?;
        buffer.truncate(have + n);
        if n == 0 {
            return Ok((!buffer.is_empty()).then_some(buffer));
        }
        if let Some((end, matched)) = record_end(&buffer, have, separators, unit) {
            let after = buffer.len() - end;
            if after > 0 {
                file.seek(SeekFrom::Current(-(after as i64)))
                    .map_err(failed)?;
            }
            buffer.truncate(if chomp { end - matched } else { end });
            return Ok(Some(buffer));
        }
    }
}

impl super::IoHandleState {
    /// Move past a UTF-8 byte order mark at the very start of a regular file
    /// read as UTF-8 text, and say whether there was one.
    // Cost: O(1); up to four system calls at the start of the file, one after.
    pub(super) fn skip_leading_bom(&mut self) -> Result<bool, RuntimeError> {
        const BOM: &[u8] = b"\xEF\xBB\xBF";
        let utf8 = matches!(self.encoding.to_lowercase().as_str(), "" | "utf-8" | "utf8");
        let Some(file) = self.file.as_mut().filter(|_| utf8 && !self.bin) else {
            return Ok(false);
        };
        // A pipe or a device has no position to go back to.
        if !matches!(file.stream_position(), Ok(0))
            || !file.metadata().is_ok_and(|meta| meta.is_file())
        {
            return Ok(false);
        }
        let failed =
            |err| super::exit_aware_read::read_error(err, "Reading from filehandle failed");
        let mut start = Vec::with_capacity(BOM.len());
        Read::by_ref(file)
            .take(BOM.len() as u64)
            .read_to_end(&mut start)
            .map_err(failed)?;
        let found = start == BOM;
        if !found {
            file.seek(std::io::SeekFrom::Start(0)).map_err(failed)?;
        }
        Ok(found)
    }
}
