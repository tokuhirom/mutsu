//! Linking a forward-linked `CallGen` site at its first call (ADR-19656).
//! The site's data, and why it can be linked at all, are
//! `trir_ir::forward`'s.

use super::TrForward;

/// `TrForward` methods kept beside their callers: `TrForward` lives in `mutsu-core`,
/// and an inherent method has to live in its type's crate (ADR-22524 D2).
pub(crate) trait TrForwardForwardExt: Sized {
    fn observe(&self, cf: &crate::opcode::CompiledFunction);
}

impl TrForwardForwardExt for TrForward {
    /// Link the site when the generic dispatch reached the proved callee.
    // Cost: O(1).
    fn observe(&self, cf: &crate::opcode::CompiledFunction) {
        if self.is_linked() || self.target() != Some(cf.fingerprint) {
            return;
        }
        let Some(chunk) = &cf.trir else {
            return;
        };
        self.link(chunk, super::entry::trir_body_package(cf));
    }
}
