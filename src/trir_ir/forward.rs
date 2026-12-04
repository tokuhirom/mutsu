//! Forward-linked `CallGen` sites: a call to a `my sub` declared later in
//! the same block (ADR-19656).
//!
//! A TRIR body is compiled where its routine is declared, so a call to a
//! routine declared AFTER it cannot be a `CallTr`: the callee has no chunk
//! yet. It compiles to a `CallGen`, which `gen_link.rs` links at run time,
//! keyed by everything a by-name resolution reads. That key has to be
//! recomputed and probed on every call (JSON::Fast: `parse-obj` and
//! `parse-array` call `parse-thing`, `parse-string` calls
//! `parse-string-slow`, which calls `unjsonify-string`; about 90k calls per
//! decode run).
//!
//! The by-name resolution of such a call is not open, though. When the block
//! that declares the calling routine also declares exactly one plain `my sub`
//! of that name, the name denotes that routine wherever the caller runs: a
//! lexical binding is fixed at compile time, and nothing at run time can make
//! the call site see a different `&name`. The compiler proves this when the
//! block's scope closes (`compiler/trir_forward.rs`) and records the callee's
//! fingerprint on the site ([`TrForward::set_target`]).
//!
//! The run time then links the site once. The first call still dispatches
//! generically; when what it reached is the recorded routine
//! (`TrForward::observe`, in `trir::forward`), the site keeps a weak reference to that routine's
//! chunk, and every later call runs the chunk through the `CallGen` link's
//! own binder with no resolution state to recompute. A weak reference,
//! because the callee may link back (`parse-thing` calls `parse-obj`
//! statically), and two `Arc`s would never be freed.

use std::sync::{Arc, OnceLock, Weak};

use super::TrChunk;
use crate::symbol::Symbol;

/// What the declaring scope proved and what the first call linked. Shared by
/// every copy of the site (an inlined callee's calls are cloned into its
/// caller), so a copy made before the scope closed sees the proof too.
#[derive(Default)]
struct ForwardCell {
    /// The callee's body fingerprint, set when the declaring scope closes.
    target: OnceLock<u64>,
    /// The callee's chunk and the package its body resolves names in, set
    /// by the first call that reached the target.
    linked: OnceLock<(Weak<TrChunk>, Option<Symbol>)>,
}

/// A `CallGen` site's forward link (ADR-19656). Empty for a site the
/// compiler did not prove lexically fixed.
#[derive(Clone, Default)]
pub(crate) struct TrForward(Arc<ForwardCell>);

impl std::fmt::Debug for TrForward {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("TrForward")
            .field("target", &self.0.target.get())
            .field("linked", &self.0.linked.get().is_some())
            .finish()
    }
}

impl TrForward {
    /// Record the routine the call's name lexically denotes. Only the scope
    /// exit that proved it calls this, once per site.
    // Cost: O(1).
    pub(crate) fn set_target(&self, fingerprint: u64) {
        let _ = self.0.target.set(fingerprint);
    }

    /// The proved callee's fingerprint, if the site has one.
    // Cost: O(1).
    pub(crate) fn target(&self) -> Option<u64> {
        self.0.target.get().copied()
    }

    /// Whether the first call already linked the site.
    // Cost: O(1).
    pub(crate) fn is_linked(&self) -> bool {
        self.0.linked.get().is_some()
    }

    /// Link the site to `chunk`, whose body resolves names in `pkg`. Only
    /// the first link sticks (`trir::forward`'s `observe` makes it).
    // Cost: O(1).
    pub(crate) fn link(&self, chunk: &Arc<TrChunk>, pkg: Option<Symbol>) {
        let _ = self.0.linked.set((Arc::downgrade(chunk), pkg));
    }

    /// The linked callee and its body package.
    // Cost: O(1).
    #[inline]
    pub(crate) fn linked(&self) -> Option<(Arc<TrChunk>, Option<Symbol>)> {
        let (chunk, pkg) = self.0.linked.get()?;
        Some((chunk.upgrade()?, *pkg))
    }
}

/// Only the proof travels through precompilation: the link is to a chunk of
/// this process, and the first call after loading makes it again.
impl bincode::Encode for TrForward {
    fn encode<E: bincode::enc::Encoder>(
        &self,
        encoder: &mut E,
    ) -> Result<(), bincode::error::EncodeError> {
        self.target().encode(encoder)
    }
}

impl bincode::Decode<crate::precomp_codec::DecodeCtx> for TrForward {
    fn decode<D: bincode::de::Decoder<Context = crate::precomp_codec::DecodeCtx>>(
        decoder: &mut D,
    ) -> Result<Self, bincode::error::DecodeError> {
        let target: Option<u64> = bincode::Decode::decode(decoder)?;
        let fwd = TrForward::default();
        if let Some(fp) = target {
            fwd.set_target(fp);
        }
        Ok(fwd)
    }
}
bincode::impl_borrow_decode_with_context!(TrForward, crate::precomp_codec::DecodeCtx);
