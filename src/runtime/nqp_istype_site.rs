//! The run-time half of an `NqpIsTypeC` site (`crate::nqp_istype_site`):
//! answering from the site's cache, and filling it from the type-check memo.

use crate::nqp_istype_site::NqpIsTypeSite;
use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::Value;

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
        let kind = type_memo_builtin_kind(v)?;
        let generation = self.types.registry_write_generation();
        if let Some(answer) = site.cached(generation, kind) {
            return Some(answer);
        }
        let answer = self.nqp_istype_answer(v, &site.ty);
        if self.types.registry_write_generation() == generation
            && self.remembered_scalar_type_check(kind, site.type_name) == Some(answer)
        {
            site.remember(generation, kind, answer);
        }
        Some(answer)
    }

    /// The site's remembered answer for `v` (decontainerized, neither a
    /// `VarRef` nor a `Proxy`), or `None` when it has none: a pure read that
    /// runs nothing and reports nothing, so a hit needs no bookkeeping.
    // Cost: O(1).
    #[inline]
    pub(crate) fn nqp_istype_site_hit(&self, v: &Value, site: &NqpIsTypeSite) -> Option<bool> {
        let kind = type_memo_builtin_kind(v)?;
        site.cached(self.types.registry_write_generation(), kind)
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

/// The built-in kind the type-check memo keys `v` by, if any.
// Cost: O(1).
fn type_memo_builtin_kind(v: &Value) -> Option<Symbol> {
    crate::runtime::Interpreter::builtin_scalar_kind(v).or_else(|| crate::runtime::Interpreter::builtin_container_kind(v))
}
