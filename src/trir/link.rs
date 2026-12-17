//! [`TrLink`]'s linking and staleness check (#9072); the type itself is
//! `trir_ir::TrLink`.

use super::TrLink;
use crate::symbol::Symbol;

/// `TrLink` methods kept beside their callers: `TrLink` lives in `mutsu-core`,
/// and an inherent method has to live in its type's crate (ADR-22524 D2).
pub(crate) trait TrLinkLinkExt: Sized {
    fn to(key: Symbol, cf: &crate::opcode::CompiledFunction) -> Option<Self>;
    fn current_in(&self, fns: &crate::opcode::CompiledFns) -> bool;
}

impl TrLinkLinkExt for TrLink {
    /// Link to `cf`, registered under `key`, when it has a chunk.
    fn to(key: Symbol, cf: &crate::opcode::CompiledFunction) -> Option<Self> {
        if let Some(chunk) = &cf.trir {
            chunk.note_def_file(cf);
        }
        Some(TrLink {
            key,
            fingerprint: cf.fingerprint,
            chunk: cf.trir.clone()?,
            pkg: super::entry::trir_body_package(cf),
        })
    }

    /// Whether the table in hand still agrees with this link. A table that
    /// holds the key under a different body means the routine has been
    /// replaced since it was linked; a table that does not hold the key at
    /// all (a module routine's nested-sub table) has nothing to say, and the
    /// link stands.
    #[inline]
    fn current_in(&self, fns: &crate::opcode::CompiledFns) -> bool {
        fns.get(&self.key)
            .is_none_or(|cf| cf.fingerprint == self.fingerprint)
    }
}
