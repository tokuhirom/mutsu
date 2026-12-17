//! The stored rule plans of a precompiled module (ADR-17640 §2.2).
//!
//! `{hash}.plans` holds the plans of the static rule bodies a module declares,
//! with the questions each parse asked (`PlanInputs`). It is written after the
//! module's mainline has run, when every grammar it declares is registered,
//! and read at the start of the next load. It is bound to the interpreter
//! version and to the module source's content hash, and ignored (and removed)
//! when either differs. Binding to the source is enough: a stored plan is used
//! only when its text matches and every recorded answer still holds where it
//! is offered, so a plans file can never install a plan its inputs do not
//! justify.
//!
//! Read and written under the same private-file rules as the other entries
//! (ADR-11756). A malformed, truncated or damaged file is a miss: the body
//! carries its own checksum.
//!
//! Layout: magic, the source content hash (u64 LE), the version length (u32
//! LE) and text, the body checksum (u64 LE), the body.

use super::{cache_dir, interpreter_version, path_hash, private_files, warn_cache_unavailable};
use std::fs;
use std::path::{Path, PathBuf};

const PLANS_MAGIC: &[u8; 4] = b"MTSP";

// Cost: O(1) (a canonicalize and a hash of the path).
fn plans_file(source_path: &Path) -> Option<PathBuf> {
    // A built-in core module names no file to key a cache entry by.
    if crate::bundle_paths::is_builtin(source_path) {
        return None;
    }
    let canonical = source_path.canonicalize().ok()?;
    let dir = cache_dir().ok()?;
    Some(dir.join(format!("{}.plans", path_hash(&canonical))))
}

// Cost: O(n), n = body bytes.
fn body_checksum(body: &[u8]) -> u64 {
    use std::hash::Hasher;
    let mut hasher = rustc_hash::FxHasher::default();
    hasher.write_usize(body.len());
    hasher.write(body);
    hasher.finish()
}

/// The plans body stored for `source_path` with content hash `source_hash`,
/// if there is an intact one.
// Cost: O(n), n = size of the file.
pub(crate) fn load_plans(source_path: &Path, source_hash: u64) -> Option<Vec<u8>> {
    let file = plans_file(source_path)?;
    let data = private_files::read_private(&file).ok()?;
    let parsed = parse(&data, source_hash);
    if parsed.is_none() {
        let _ = fs::remove_file(&file);
    }
    parsed.map(<[u8]>::to_vec)
}

// Cost: O(n), n = size of `data`.
fn parse(data: &[u8], source_hash: u64) -> Option<&[u8]> {
    let rest = data.strip_prefix(PLANS_MAGIC.as_slice())?;
    let (hash, rest) = take_u64(rest)?;
    if hash != source_hash {
        return None;
    }
    let len = u32::from_le_bytes(rest.get(..4)?.try_into().ok()?) as usize;
    let rest = rest.get(4..)?;
    let version = std::str::from_utf8(rest.get(..len)?).ok()?;
    if version != interpreter_version() {
        return None;
    }
    let (sum, body) = take_u64(rest.get(len..)?)?;
    (body_checksum(body) == sum).then_some(body)
}

// Cost: O(1).
fn take_u64(data: &[u8]) -> Option<(u64, &[u8])> {
    let value = u64::from_le_bytes(data.get(..8)?.try_into().ok()?);
    Some((value, data.get(8..)?))
}

/// Store `body` as the plans of `source_path` with content hash
/// `source_hash`. Best effort: a failure leaves no file, and the next load
/// that compiles the module writes one again.
// Cost: O(n), n = body bytes.
pub(crate) fn save_plans(source_path: &Path, source_hash: u64, body: &[u8]) {
    let Some(file) = plans_file(source_path) else {
        return;
    };
    if let Err(err) = private_files::write_private(&file, &frame(source_hash, body)) {
        warn_cache_unavailable(&err);
    }
}

// Cost: O(n), n = body bytes.
fn frame(source_hash: u64, body: &[u8]) -> Vec<u8> {
    let version = interpreter_version();
    let mut data = Vec::with_capacity(28 + version.len() + body.len());
    data.extend_from_slice(PLANS_MAGIC);
    data.extend_from_slice(&source_hash.to_le_bytes());
    data.extend_from_slice(&(version.len() as u32).to_le_bytes());
    data.extend_from_slice(version.as_bytes());
    data.extend_from_slice(&body_checksum(body).to_le_bytes());
    data.extend_from_slice(body);
    data
}

#[cfg(test)]
mod tests {
    use super::{frame, parse};

    #[test]
    fn an_intact_file_for_its_source_parses() {
        assert_eq!(parse(&frame(7, b"plans"), 7), Some(&b"plans"[..]));
    }

    #[test]
    fn another_source_or_a_damaged_file_is_a_miss() {
        assert_eq!(parse(&frame(7, b"plans"), 8), None);
        let mut damaged = frame(7, b"plans");
        if let Some(last) = damaged.last_mut() {
            *last ^= 1;
        }
        assert_eq!(parse(&damaged, 7), None);
        let whole = frame(7, b"plans");
        assert_eq!(parse(&whole[..whole.len() - 1], 7), None);
        assert_eq!(parse(b"MTSP", 7), None);
    }
}
