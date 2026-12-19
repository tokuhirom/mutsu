//! `CompiledCode::readonly_loop_params`: the readonly `for` loop parameters a
//! closure may capture by value (#19406; the runtime half is
//! `capture_upvalues` in `vm/vm_register_ops.rs`).
//!
//! The compiler records each candidate when it compiles the loop (a readonly
//! scalar parameter that the body never `:=`-rebinds). Two questions can only
//! be answered once the chunk is final, so they are asked here:
//!
//! - does any other local of the chunk share the name? The set is keyed by
//!   name, as `capture_upvalues` asks it, so a `my $t` elsewhere in the same
//!   code (whose capture must keep tracking its writes) disqualifies the name;
//! - is the name ever handed on as a container (`WrapVarRef`: a block's return
//!   value, an `is rw`/`is raw` argument), here or in a nested closure? Such a
//!   capture is recovered by name later (ADR-0032 D3a), so it keeps the by-name
//!   read.

use super::{CompiledCode, OpCode};
use crate::symbol::Symbol;

impl CompiledCode {
    /// Move the qualifying `readonly_loop_param_candidates` into
    /// `readonly_loop_params`. Idempotent: a second call finds no candidates.
    // Cost: O(c * (L + O)), c = candidates, L = locals, O = ops of this chunk
    // and its nested closures.
    pub fn compute_readonly_loop_params(&mut self) {
        if self.readonly_loop_param_candidates.is_empty() {
            return;
        }
        let candidates = std::mem::take(&mut self.readonly_loop_param_candidates);
        for &(sym, _) in &candidates {
            if self.readonly_loop_params.contains(&sym) {
                continue;
            }
            let own_slots = || {
                candidates
                    .iter()
                    .filter(move |(s, _)| *s == sym)
                    .map(|&(_, slot)| slot as usize)
            };
            let name = sym.as_str();
            let shared = self
                .locals
                .iter()
                .enumerate()
                .any(|(slot, local)| local == name && !own_slots().any(|own| own == slot));
            if shared || self.wraps_var_named(sym) {
                continue;
            }
            self.readonly_loop_params.insert(sym);
        }
    }

    /// Whether a `WrapVarRef` of this chunk or of a nested closure names `sym`.
    // Cost: O(O), O = ops of this chunk and its nested closures.
    pub(super) fn wraps_var_named(&self, sym: Symbol) -> bool {
        self.ops.iter().any(|op| {
            // A fused `:=` (ADR-9291 D3/D11) holds the `WrapVarRef` of its
            // source.
            matches!(op, OpCode::WrapVarRef { name_idx, .. } | OpCode::BindLocalScalar { name_idx, .. }
                if self.constants.get(*name_idx as usize).is_some()
                    && self.const_sym(*name_idx) == sym)
        }) || self
            .closure_compiled_codes
            .iter()
            .any(|nested| nested.wraps_var_named(sym))
    }
}
