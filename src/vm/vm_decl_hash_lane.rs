//! The `my %h = <pairs>` declaration lane: a fresh untyped hash declared from
//! a Pair, a finite list of Pairs or another plain hash (`my %b = f()`), as
//! `vm_decl_array_lane.rs` serves `my @x = <list>`.
//!
//! The general store runs the whole associative cascade for it: Proxy and
//! Seq handling, the typed-container and QuantHash-trait probes, the object
//! hash key rebuild, the `Nil` decay to the element default, the shared
//! snapshot of a source hash, and the frame-env mirror under the main-alias
//! spelling. `my %children = $k => $v` in a loop spent ~9.7k instructions
//! there per declaration.
//!
//! For the shape below, all of it reduces to `coerce_to_hash`, which the
//! general store ends in too:
//!
//! * a declaration carrying only its own marks (no bind, rebind, constant,
//!   shaped declaration, `array_share` or trait initializer);
//! * a plain `%` lexical whose declaration in this chunk is untyped, with the
//!   static env-free checks ([`ENV_FREE_DECL_HASH`]) and the dynamic ones
//!   holding, and the same env-mirror rule as the array lane;
//! * a slot that does not hold a container cell or a hash carrying type
//!   metadata, a default or a composed role;
//! * a right-hand side that is a Pair with a `Str` key, or an unitemized
//!   eager `List`/`Array` of such Pairs, whose values are no `Nil` (which
//!   decays to the element default), no container (a Proxy, a variable
//!   reference or an element cell: the general path fetches them) and not the
//!   slot's previous hash (a circular store);
//! * or a right-hand side that is a plain `Hash` (no type metadata, default,
//!   object keys, role or bare values, so no `Map`) whose stored values are
//!   none of those either. An itemized value is what a hash slot stores, so
//!   it is copied as it is. The entries are copied into a new hash, which is
//!   the copy the general store ends with.
//!
//! The declaration bookkeeping the general store runs unconditionally runs
//! here too, and the container is stamped with its variable name
//! (`%h.VAR.name`), as `exec_set_local_op_body` stamps it.
//!
//! [`ENV_FREE_DECL_HASH`]: crate::opcode::ENV_FREE_DECL_HASH

use super::*;
use crate::binding_desc::DeclaredConstraint;

type HashGc = crate::gc::Gc<crate::value::HashData>;

/// A value a hash slot stores as it is given, when the slot's hash replaces
/// `old`.
// Cost: O(1).
fn hash_slot_storable(v: &Value, old: Option<&HashGc>) -> bool {
    !(v.is_nil()
        || matches!(
            v.view(),
            ValueView::Proxy { .. }
                | ValueView::VarRef { .. }
                | ValueView::ContainerRef(..)
                | ValueView::ContainerView(..)
                | ValueView::HashEntryRef { .. }
                | ValueView::LazyThunk(..)
                | ValueView::Slip(..)
        )
        || old.is_some_and(
            |old| matches!(v.view(), ValueView::Hash(g) if crate::gc::Gc::ptr_eq(&g, old)),
        ))
}

/// The fresh Hash `my %h = src` stores when `src` is a plain hash whose
/// entries are all stored as they are; `None` for any other source. `old` is
/// the hash the variable held.
// Cost: O(n), n = entries.
pub(super) fn plain_hash_copy(src: &Value, old: Option<&HashGc>) -> Option<Value> {
    let ValueView::Hash(src) = src.view() else {
        return None;
    };
    let plain = !(src.has_type_meta()
        || src.default.is_some()
        || src.original_keys.is_some()
        || src.composition.is_composed()
        || src.bare_values
        || src.storage_cells
        || old.is_some_and(|old| crate::gc::Gc::ptr_eq(&src, old)))
        && src.map.values().all(|v| match v.view() {
            ValueView::Scalar(inner) => hash_slot_storable(inner, old),
            _ => hash_slot_storable(v, old),
        });
    plain.then(|| Value::hash(src.map.clone()))
}

impl Interpreter {
    /// Try the lane for the `SetLocal` of slot `idx`; `true` when the store
    /// was done (the value popped), `false` with nothing consumed.
    // Cost: O(n), n = Pairs or entries of the right-hand side, plus O(1) of
    // flag and slot probes.
    pub(super) fn exec_set_local_decl_hash_fast(&mut self, code: &CompiledCode, idx: u32) -> bool {
        let idx = idx as usize;
        if !self.mark_ctx.only_declaration_marks()
            || self.array_share_context().get()
            || self.trait_init_context().get()
        {
            return false;
        }
        let Some(desc) = code.binding_descs.get(idx) else {
            return false;
        };
        if !desc.flags.simple_hash_local()
            || code.declared_constraint(idx) != DeclaredConstraint::Untyped
        {
            return false;
        }
        let Some(name) = code.locals.get(idx) else {
            return false;
        };
        if self.env_free_hash_decl_slot(code, name, idx).is_none()
            || !self.set_local_scalar_metadata_lanes_clear(code, idx, desc)
        {
            return false;
        }
        let Some(sym) = code.locals_sym.get(idx).copied() else {
            return false;
        };
        let synced = code.env_free_decl_static(idx) & crate::opcode::ENV_FREE_DECL_HASH_SYNCED != 0;
        if crate::symbol::maybe_env_key(sym)
            && if synced {
                self.env()
                    .get_for(name, Some(sym))
                    .is_some_and(Value::is_container_ref)
            } else {
                self.env().contains_key_sym(sym)
            }
        {
            return false;
        }
        let old_gc = match self.locals[idx].view() {
            ValueView::Hash(gc) => {
                if gc.has_type_meta()
                    || gc.default.is_some()
                    || gc.original_keys.is_some()
                    || gc.composition.is_composed()
                {
                    return false;
                }
                Some((*gc).clone())
            }
            ValueView::ContainerRef(_) => return false,
            _ => None,
        };
        let Some(rhs) = self.stack.last() else {
            return false;
        };
        let storable = |v: &Value| hash_slot_storable(v, old_gc.as_ref());
        // A pair made of a variable (`:$j` of a captured or `is copy` one)
        // holds its container: `coerce_to_hash` stores what it holds now.
        let held_scalar = |v: &Value| {
            let held = v.deref_container();
            held.is_inert_scalar_store_payload() && !held.is_nil()
        };
        let plain_value = |v: &Value| match v.view() {
            ValueView::Scalar(..) => false,
            ValueView::ContainerRef(..) => held_scalar(v),
            _ => storable(v),
        };
        // A Pair with a string key: `Pair` keeps the key as a string, and a
        // `ValuePair` (`$k => $v` with a computed key) holding a `Str` key is
        // the same entry to `coerce_to_hash`.
        let pair_ok = |p: &Value| match p.view() {
            ValueView::Pair(_, v) => plain_value(v),
            ValueView::ValuePair(k, v) => matches!(k.view(), ValueView::Str(_)) && plain_value(v),
            _ => false,
        };
        // Another thread may be restructuring a hash it shares: read its
        // entries from the snapshot the general store takes.
        let snapshot = match rhs.view() {
            ValueView::Hash(_) => crate::value::container_read::shared_snapshot(rhs),
            _ => None,
        };
        let rhs = snapshot.as_ref().unwrap_or(rhs);
        let mut copied = None;
        let ok = match rhs.view() {
            ValueView::Hash(_) => {
                copied = plain_hash_copy(rhs, old_gc.as_ref());
                copied.is_some()
            }
            ValueView::Pair(..) | ValueView::ValuePair(..) => pair_ok(rhs),
            ValueView::Array(items, kind) => {
                matches!(kind, ArrayKind::Array | ArrayKind::List)
                    && !items.is_lazy()
                    && items.iter().all(pair_ok)
            }
            _ => false,
        };
        if !ok {
            return false;
        }
        drop(old_gc);
        // -- committed: from here the store cannot fall back --
        let rhs = self.stack.pop().unwrap_or(Value::NIL);
        self.mark_ctx.consume_for_store();
        self.clear_decl_name_markers(name, Some(sym));
        let mut stored = copied.unwrap_or_else(|| crate::runtime::utils::coerce_to_hash(rhs));
        stored.stamp_descriptor_name(name);
        if synced {
            // As the array lane: the env mirror of a fresh `my %h`.
            self.set_env_plain_lexical(name, Some(sym), stored.clone());
        }
        self.locals[idx] = stored;
        true
    }

    /// [`Self::env_free_decl_slot`] for a plain `%` lexical's `my %h = ...`
    /// declaration, whose store [`Self::exec_set_local_decl_hash_fast`]
    /// serves.
    // Cost: O(1), as `env_free_decl_slot`.
    #[inline]
    fn env_free_hash_decl_slot(
        &self,
        code: &CompiledCode,
        name: &str,
        idx: usize,
    ) -> Option<usize> {
        self.env_free_slot(
            code,
            name,
            (false, false, false),
            crate::opcode::ENV_FREE_DECL_HASH,
            Some(idx as u32),
        )
    }
}
