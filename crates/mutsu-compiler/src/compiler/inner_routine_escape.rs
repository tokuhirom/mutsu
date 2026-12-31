//! Whether a closure made in a routine body can name one of the routines
//! that body registers (#20997).
//!
//! A routine body that declares a routine of its own registers it while the
//! body runs and restores the routine registry on return, so the inner
//! routine is lexical to the call. A closure made during the call that calls
//! the inner routine by name, and outlives the call (handed to `.tap`, stored
//! in an attribute), still needs the registry entry: the call paths skip the
//! restore when a closure was made during the call
//! (`crate::runtime::Interpreter::closures_created`).
//!
//! That test is coarse: a closure that names none of the body's routines (a
//! `.wrap` wrapper, a `.map` block) kept them registered after the call too,
//! and a name lookup from outside then found them. This pass settles, from
//! the compiled chunks, whether any closure lexically inside the body (or
//! inside a routine the body declares) mentions one of those routines, or
//! runs code (`EVAL`) that could. Only then may the restore be skipped.

use super::frame_lexical_routines::{scan_chunk, visit_code};
use super::*;
use crate::opcode::{CompiledCode, CompiledTokenDeclPlan, InnerRoutineEscape};
use crate::value::ValueView;
use std::collections::HashSet;

/// Whether `code` calls `EVAL`/`EVALFILE` by name, which could name any
/// routine of the scope.
// Cost: O(o), o = ops of the chunk.
fn calls_eval(code: &CompiledCode) -> bool {
    code.ops.iter().any(|op| {
        CompiledCode::op_callee_name_const_idx(op).is_some_and(|idx| {
            matches!(
                code.constants.get(idx as usize).map(Value::view),
                Some(ValueView::Str(s)) if matches!(s.as_str(), "EVAL" | "EVALFILE")
            )
        })
    })
}

/// Whether some closure chunk nested in `code` (not `code` itself) mentions
/// one of `names` or calls `EVAL`.
// Cost: O(c), c = size of the nested closure chunks.
fn closures_mention(code: &CompiledCode, names: &HashSet<Symbol>) -> bool {
    let mut found = false;
    for nested in &code.closure_compiled_codes {
        visit_code(nested, &mut |c| {
            if found {
                return;
            }
            let (called, bad) = scan_chunk(c, names);
            found = !called.is_empty() || !bad.is_empty() || calls_eval(c);
        });
        if found {
            return true;
        }
    }
    false
}

impl Compiler {
    /// Set [`CompiledCode::inner_routine_escape`] on this routine
    /// body's chunk. Runs once the body and the routines it declares are
    /// compiled, after the frame-lexical pass (whose routines never enter the
    /// registry).
    // Cost: O(c), c = size of the body's chunks and its routines' chunks.
    pub(super) fn resolve_closures_naming_inner_routines(&mut self) {
        // A subset the body declares outlives the call as a type. Its `where`
        // is one of the body's closures and is not compiled to read the
        // routines through their bindings, so it must name none of them.
        let declares_subset = self
            .code
            .ops
            .iter()
            .any(|op| matches!(op, OpCode::RegisterSubset { .. }));
        let names: HashSet<Symbol> = self
            .code
            .sub_decl_plans
            .iter()
            .filter(|plan| plan.frame_lexical.is_none())
            .map(|plan| plan.name)
            .chain(self.code.lexical_rule_names())
            .collect();
        if names.is_empty() {
            self.code.inner_routine_escape = InnerRoutineEscape::Returned;
            return;
        }
        if self.inner_routines_are_bound(&names)
            && !(declares_subset && closures_mention(&self.code, &names))
        {
            self.code.inner_routine_escape = InnerRoutineEscape::Bound;
            return;
        }
        if closures_mention(&self.code, &names) {
            self.code.inner_routine_escape = InnerRoutineEscape::Captured;
            return;
        }
        // A closure made by a routine the body declares can name a sibling
        // (or the routine itself) and outlive the call as well.
        let owned: Vec<Symbol> = self
            .code
            .sub_decl_plans
            .iter()
            .flat_map(|plan| plan.compiled_routine_keys.iter().copied())
            .collect();
        let captured = owned.iter().any(|key| {
            self.compiled_functions
                .get(key)
                .is_some_and(|cf| closures_mention(&cf.code, &names))
        });
        self.code.inner_routine_escape = if captured {
            InnerRoutineEscape::Captured
        } else {
            InnerRoutineEscape::Returned
        };
    }

    /// Whether everything that can outlive a call of this body reaches the
    /// registered routines `names` through their bindings
    /// (`note_registered_lexsubs`): its closures were compiled that way, and
    /// a `&name` read binds the siblings the routine calls.
    // Cost: O(n * r), n = `names`, r = the routines noted.
    fn inner_routines_are_bound(&self, names: &HashSet<Symbol>) -> bool {
        self.code
            .token_decl_plans
            .iter()
            .all(CompiledTokenDeclPlan::is_lexical_binding)
            && names
                .iter()
                .all(|name| self.registered_lexsubs.contains(name))
    }
}
