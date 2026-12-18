//! `CompiledCode::fixed_container_locals`: the `@`/`%` locals whose binding
//! nothing can change once declared, so a closure may capture the container
//! by value (ADR-12529 §2.1; the runtime half is `capture_upvalues` in
//! `vm/vm_register_ops.rs`, #19693). A `my &name` local passes the same
//! analysis: its declaration is its only write (any `&name = ...` is a slot
//! store, which refuses it), so the code value it holds is its binding, and
//! a closure calling `&name(...)` captures that value (#18267).
//!
//! Every in-place mutation of an Array or Hash (`push`, an element store, and
//! since #19758 a whole-container `=` that stores into the existing container)
//! writes through the shared node, so a handle to the container sees it. What
//! a handle cannot follow is a NEW binding of the name. This analysis admits a
//! name only when no such rebinding can reach it, and it decides that
//! conservatively:
//!
//! - one declaration at most (a parameter has none of its own), and no other
//!   store to its slot: no `SetLocal` / `AssignExprLocal` (a whole-container
//!   `=` is in place today, except for a lazy list, #19760), no `state`
//!   initialization, no `temp` / `let` save, no `:=` rebind;
//! - no by-name write of the name here or in a nested closure, and no rebind
//!   from one;
//! - never handed on as a container (`WrapVarRef`: an `is rw` / `is raw`
//!   argument, a block's return value recovered by name);
//! - no other local shares the name, it is not `our`, and it carries no
//!   twigil (`@*x`, `@!x`, `@.x`);
//! - the chunk does not name lexicals by run-time string and runs no body
//!   against the live env by name (`needs_reflective_capture`), and no named
//!   sub writes the name (`needs_cell_named_sub`).

use super::{CompiledCode, OpCode};
use crate::symbol::Symbol;

impl CompiledCode {
    /// Fill `fixed_container_locals`. Run once the chunk's locals, ops and
    /// nested closures are final (after `compute_free_vars`).
    // Cost: O(L * (O + N)), L = `@`/`%` locals, O = ops of this chunk and its
    // nested closures, N = names in the folded write/rebind sets.
    pub fn compute_fixed_container_locals(&mut self) {
        self.fixed_container_locals.clear();
        if self.needs_reflective_capture || self.static_name_lookup {
            return;
        }
        let mut fixed = rustc_hash::FxHashSet::default();
        for (slot, name) in self.locals.iter().enumerate() {
            if !Self::is_plain_container_name(name) {
                continue;
            }
            let sym = Symbol::intern(name);
            if self.container_binding_fixed(slot as u32, name, sym) {
                fixed.insert(sym);
            }
        }
        self.fixed_container_locals = fixed;
    }

    /// `@name` / `%name` / `&name` with an ordinary identifier: no twigil,
    /// no package qualification, not an anonymous container slot.
    // Cost: O(len).
    fn is_plain_container_name(name: &str) -> bool {
        let Some(rest) = name.strip_prefix(['@', '%', '&']) else {
            return false;
        };
        rest.chars()
            .next()
            .is_some_and(|c| c.is_alphabetic() || c == '_')
            && !crate::qualified::is_qualified_str(rest)
            && !crate::str_scan::has_anon_marker(name)
    }

    // Cost: O(O + N), as for `compute_fixed_container_locals`, per name.
    fn container_binding_fixed(&self, slot: u32, name: &str, sym: Symbol) -> bool {
        if self.locals.iter().filter(|l| l.as_str() == name).count() != 1
            || self.our_locals.iter().any(|(s, _)| *s == slot as usize)
            || self.rebound_slots.contains(&slot)
            || self.needs_cell_named_sub.contains(&sym)
            || self.free_var_rebinds.contains(&sym)
        {
            return false;
        }
        let mut decls = 0usize;
        for op in &self.ops {
            match op {
                OpCode::SetLocalDecl { slot: s, .. } if *s == slot => decls += 1,
                OpCode::SetLocal(s)
                | OpCode::SetLocalRaw(s)
                | OpCode::AssignExprLocal(s)
                | OpCode::ConcatAssignLocal(s, _)
                | OpCode::StateVarInit(s, _)
                    if *s == slot =>
                {
                    return false;
                }
                OpCode::GetLocalMetaAssign { slot: s, .. } if *s == slot => return false,
                OpCode::LetSave {
                    name_idx, slot: s, ..
                } if *s == Some(slot) || self.const_names(*name_idx, sym) => {
                    return false;
                }
                OpCode::BindCallerVar { .. } | OpCode::IndirectSymbolBind(_) => return false,
                _ => {
                    if self
                        .op_name_write_const_idx(op)
                        .is_some_and(|idx| self.const_names(idx, sym))
                    {
                        return false;
                    }
                }
            }
        }
        if decls > 1 {
            return false;
        }
        // A nested closure's by-name writes and rebinds of a name it does not
        // declare are folded into its free-variable sets.
        !self.closure_compiled_codes.iter().any(|nested| {
            nested.free_var_writes.contains(&sym) || nested.free_var_rebinds.contains(&sym)
        }) && !self.wraps_var_named(sym)
    }

    /// Whether constant `idx` is the string naming `sym`.
    // Cost: O(1).
    fn const_names(&self, idx: u32, sym: Symbol) -> bool {
        self.constants.get(idx as usize).is_some() && self.const_sym(idx) == sym
    }
}
