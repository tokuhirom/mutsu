//! The checksum-bound registration-effect log of a compiled module entry.
//!
//! The `.code` entry is written before its mainline runs; the registration
//! effects learned by that run are stored afterwards in a separate `.subreg`
//! file. It has the same private-file, version, length and checksum rules as
//! the BEGIN effect log, but a distinct magic and suffix.

use std::path::Path;

const REGISTRATION_MAGIC: &[u8; 4] = b"MTSR";

/// Load an intact registration log for this compiled entry, if present.
// Cost: O(n), n = file bytes.
pub(crate) fn load_registration_log(source_path: &Path, checksum: u64) -> Option<Vec<u8>> {
    super::begin_log::load_effect_log(source_path, checksum, REGISTRATION_MAGIC, "subreg")
}

/// Save registration effects only after a successful module-mainline run.
// Cost: O(n), n = body bytes.
pub(crate) fn save_registration_log(source_path: &Path, checksum: u64, body: &[u8]) {
    super::begin_log::save_effect_log(source_path, checksum, body, REGISTRATION_MAGIC, "subreg");
}
