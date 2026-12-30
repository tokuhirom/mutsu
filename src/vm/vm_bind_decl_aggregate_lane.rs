//! The lane for `my @b := @a` and `my %g := %h`: a declaration bound to
//! another array or hash variable of the frame, both living in their slots
//! (`vm_bind_decl_lane` is the same for `$` variables).
//!
//! The general store seats one shared cell in both slots, which makes them the
//! same container, and records the pair by name for code that reads either name
//! through the env. Nothing does for a slot that is its variable's only home,
//! and a slot a method call reads by name (`needs_env_sync`) gets the mirror
//! the general store writes.
use super::*;
use crate::opcode::{
    ENV_FREE_DECL_ARRAY, ENV_FREE_DECL_ARRAY_SYNCED, ENV_FREE_DECL_HASH, ENV_FREE_DECL_HASH_SYNCED,
};

impl Interpreter {
    /// The `SetLocalDecl` store of `my @b := @a` / `my %g := %h`; `false`,
    /// with nothing consumed, for anything else: a typed container or target,
    /// a `List` or `Map` behind the source, a readonly source, a name the env
    /// holds another binding for.
    // Cost: O(1) expected (flag, slot and hash-set probes).
    pub(super) fn exec_set_local_bind_decl_aggregate_fast(
        &mut self,
        code: &CompiledCode,
        idx: u32,
    ) -> bool {
        let idx = idx as usize;
        if !self.mark_ctx.only_var_bind_declaration_marks() || self.array_share_source_pending() {
            return false;
        }
        let Some(top) = self.stack.last() else {
            return false;
        };
        let (ValueView::VarRef { name: src_sym, .. }, Some(src)) = (top.view(), top.varref_slot())
        else {
            return false;
        };
        let src = src as usize;
        if src == idx
            || idx >= self.locals.len()
            || code.locals_sym.get(src).copied() != Some(src_sym)
        {
            return false;
        }
        let (Some(desc), Some(name), Some(src_name), Some(sym)) = (
            code.binding_descs.get(idx),
            code.locals.get(idx),
            code.locals.get(src),
            code.locals_sym.get(idx).copied(),
        ) else {
            return false;
        };
        // A bind declaration settles no constraint for its slot, so a name that
        // some typed variable has as well is left to the general store.
        if code.declared_constraint(idx) != crate::binding_desc::DeclaredConstraint::Untyped
            && crate::runtime::runtime_var_meta::env_type_constraint_seen_for(sym)
        {
            return false;
        }
        let is_array = name.starts_with('@');
        let (home, mirrored) = if is_array {
            (ENV_FREE_DECL_ARRAY, ENV_FREE_DECL_ARRAY_SYNCED)
        } else {
            (ENV_FREE_DECL_HASH, ENV_FREE_DECL_HASH_SYNCED)
        };
        let bits = code.env_free_decl_static(idx);
        let src_bits = code.env_free_decl_static(src);
        if bits & src_bits & home == 0
            || !self.env_free_name_checks(code, name, idx, (false, false))
            || !self.env_free_name_checks(code, src_name, src, (false, false))
            || self.slot_holds_hoist_pending_cell(idx)
            || self.slot_holds_hoist_pending_cell(src)
            || !self.set_local_scalar_metadata_lanes_clear(code, idx, desc)
            || self.lexicals.readonly_kind_sym(src_sym).is_some()
        {
            return false;
        }
        // A slot nothing reads by name gets no mirror, so a name the env holds
        // is left to the general store, which replaces what is there.
        let (mirror, src_mirror) = (bits & mirrored != 0, src_bits & mirrored != 0);
        let env_has = |sym| crate::symbol::maybe_env_key(sym) && self.env().contains_key_sym(sym);
        if (!mirror && env_has(sym)) || (!src_mirror && env_has(src_sym)) {
            return false;
        }
        let source = &self.locals[src];
        let is_cell = source.is_container_ref();
        if is_cell && (source.container_ref_is_itemized() || Self::binding_cell_of(source).is_some())
        {
            return false;
        }
        let held = source.deref_container();
        let plain = match held.view() {
            ValueView::Array(_, kind) => is_array && kind.is_real_array() && !kind.is_itemized(),
            ValueView::Hash(_) => {
                !is_array && !held.hash_is_itemized() && !held.is_immutable_map()
            }
            _ => false,
        };
        if !plain || self.types.has_container_type_metadata(&held) {
            return false;
        }
        // -- committed: from here the store cannot fall back --
        self.stack.pop();
        self.mark_ctx.consume_for_store();
        self.clear_decl_name_markers(name, Some(sym));
        if !is_cell {
            self.locals[src] = held.into_container_ref();
        }
        let shared = self.locals[src].clone();
        if src_mirror {
            self.set_env_plain_lexical(src_name, Some(src_sym), shared.clone());
        }
        if mirror {
            self.set_env_plain_lexical(name, Some(sym), shared.clone());
        }
        self.locals[idx] = shared;
        true
    }
}
