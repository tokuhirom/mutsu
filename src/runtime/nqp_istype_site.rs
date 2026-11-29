//! `nqp::istype(EXPR, Type)` with a constant type operand: a per-site inline
//! cache in front of the type-check memo.
//!
//! A type dispatcher written in nqp asks a chain of these of every value it
//! sees: JSON::Fast's `jsonify` runs up to fifteen in a row per value it
//! writes, each against a type object the compiler already folded to a
//! constant. The general op re-derived the same answer every time: the
//! `NqpOp` arm's bookkeeping, the operand probes, then the type-check memo
//! (`type_object_accepts_resolved`: the receiver's memo key, the type name's
//! shape test and a hash probe of a three-part key) -- ~360 instructions for
//! a check whose answer, for a built-in scalar or a plain container, is one
//! bit per (receiver kind, type).
//!
//! The site keeps a few such bits. It never decides an answer itself: an
//! entry is a copy of the memo's own entry, taken right after the general
//! path answered, and only when the memo now holds that very key with that
//! answer. It is valid for the registry write generation the memo entry was
//! valid for, so whatever drops the memo entry (any registry write) also
//! retires the copy. Generations are process-wide unique
//! (`registry_gen::next_generation`), so an entry one interpreter took is
//! never mistaken for another's state, exactly as for
//! [`ClassOperandSite`](crate::trir::class_operand::ClassOperandSite).
//!
//! Receivers the memo keys by built-in kind only (`builtin_scalar_kind`,
//! `builtin_container_kind`) are served: a user-class instance, a type object,
//! a `VarRef` or `Proxy` operand and everything else take the general op.

use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::Value;

/// Cached answers per site. A dispatcher's site sees a handful of receiver
/// kinds (`Str`, `Int`, `Hash`, an itemized `Array`, ...).
const WAYS: usize = 4;

/// One `nqp::istype` site whose type operand is a constant type object.
#[derive(Debug)]
pub(crate) struct NqpIsTypeSite {
    /// The type operand, as the compiler folded it (a `Package`).
    pub(crate) ty: Value,
    /// The type object's name: the memo's type key.
    pub(crate) type_name: Symbol,
    cache: std::sync::Mutex<SiteCache>,
}

#[derive(Debug, Default, Clone, Copy)]
struct SiteCache {
    /// `(registry write generation, receiver kind, answer)`.
    ways: [Option<(u64, Symbol, bool)>; WAYS],
    /// The way the next miss overwrites.
    next: u8,
}

impl NqpIsTypeSite {
    /// A site for the type object `type_name`.
    pub(crate) fn new(type_name: Symbol) -> Self {
        Self {
            ty: Value::package(type_name),
            type_name,
            cache: std::sync::Mutex::new(SiteCache::default()),
        }
    }

    /// The remembered answer for receiver kind `kind` under `generation`.
    // Cost: O(WAYS), WAYS = 4.
    fn cached(&self, generation: u64, kind: Symbol) -> Option<bool> {
        let cache = self.cache.lock().ok()?;
        cache
            .ways
            .iter()
            .flatten()
            .find(|(g, k, _)| *g == generation && *k == kind)
            .map(|(_, _, answer)| *answer)
    }

    /// Remember `answer` for `kind` under `generation`, replacing the oldest
    /// way.
    // Cost: O(1).
    fn remember(&self, generation: u64, kind: Symbol, answer: bool) {
        if let Ok(mut cache) = self.cache.lock() {
            let i = usize::from(cache.next) % WAYS;
            cache.ways[i] = Some((generation, kind, answer));
            cache.next = ((i + 1) % WAYS) as u8;
        }
    }
}

impl Clone for NqpIsTypeSite {
    /// A copied site starts cold.
    fn clone(&self) -> Self {
        Self::new(self.type_name)
    }
}

impl Interpreter {
    /// `nqp::istype(v, site.ty)` for a decontainerized `v` that is neither a
    /// `VarRef` nor a `Proxy`: the site's copy of the memo's answer when it
    /// has one, else the one implementation (`nqp_istype_answer`), whose
    /// answer the site copies when the memo kept it. `None` for a receiver
    /// the memo does not key by built-in kind; the caller takes the general
    /// op.
    // Cost: O(1) on a site hit; a miss is `nqp_istype_answer`'s cost.
    pub(crate) fn nqp_istype_site_answer(
        &mut self,
        v: &Value,
        site: &NqpIsTypeSite,
    ) -> Option<bool> {
        let kind = Self::type_memo_builtin_kind(v)?;
        let generation = self.registry_write_generation();
        if let Some(answer) = site.cached(generation, kind) {
            return Some(answer);
        }
        let answer = self.nqp_istype_answer(v, &site.ty);
        if self.registry_write_generation() == generation
            && self.remembered_scalar_type_check(kind, site.type_name) == Some(answer)
        {
            site.remember(generation, kind, answer);
        }
        Some(answer)
    }

    /// The built-in kind the type-check memo keys `v` by, if any.
    // Cost: O(1).
    fn type_memo_builtin_kind(v: &Value) -> Option<Symbol> {
        Self::builtin_scalar_kind(v).or_else(|| Self::builtin_container_kind(v))
    }

    /// The memo's answer for a receiver of built-in kind `kind` against
    /// `type_name` under the current registry generation.
    // Cost: O(1) expected.
    fn remembered_scalar_type_check(&self, kind: Symbol, type_name: Symbol) -> Option<bool> {
        self.remembered_type_check(&(
            kind,
            type_name,
            crate::runtime::resolution_caches::MemoCheck::ScalarAccepts,
        ))
    }
}
