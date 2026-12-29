//! The `multi` candidates a routine declares are lexical to it (#25475).
//!
//! They are rows of the flat routine registry while a call of the routine
//! runs. A routine the call reaches that declares a family of the same name
//! joined those rows:
//!
//! ```raku
//! sub one { multi f(Int $x) { "1" }; f(4) }
//! sub two { multi f(Int $x) { "2" }; one() ~ f(6) }
//! say two();   # rakudo: 12; `f(4)` was an ambiguous call
//! ```
//!
//! So the first candidate a unit-level routine registers takes the rows of
//! other running routines out. The registry goes back to what the caller had
//! when the call returns (`restore_routine_registry`), and a closure of the
//! caller reads its family through its `&f` binding meanwhile
//! (`note_registered_lexsubs`).

use super::*;
use crate::compiled_lazy::RoutineBodySlot;
use crate::opcode::{CompiledFns, CompiledSubDeclPlan, InnerRoutineEscape};
use crate::runtime::block_routine_shadow::is_unit_level_routine;

impl Interpreter {
    /// Take out the candidates of `plan`'s family that another running
    /// routine declared, before the routine body `code` registers `plan`.
    ///
    /// Only for a unit-level routine: no other routine is around it, so every
    /// candidate a routine declared is either its own or foreign. A body whose
    /// registry is not put back when it returns keeps the rows.
    // Cost: O(1) unless `plan` is a unit-level routine's `multi`; else
    // O(k * p), k = the family's rows, p = `code`'s declarations of the name.
    pub(super) fn hide_foreign_candidates(
        &mut self,
        code: &CompiledCode,
        plan: &CompiledSubDeclPlan,
        compiled_fns: &CompiledFns,
    ) {
        if !plan.multi
            || !plan.scope.is_lexical()
            || plan.name_chunk.is_some()
            || !is_unit_level_routine(code)
            || code.inner_routine_escape == InnerRoutineEscape::Captured
        {
            return;
        }
        let keys = plan.name.with_str(|name| self.fn_keys_for_base(name));
        let package = self.current_package_sym();
        let foreign: Vec<Symbol> = {
            let routines = self.types.routines();
            keys.iter()
                .copied()
                .filter(|key| {
                    let Some(def) = routines.function_def(*key) else {
                        return false;
                    };
                    let Some(body) = def.routine_body() else {
                        return false;
                    };
                    def.package == package
                        && body.get().code.declared_in_routine
                        && !code
                            .sub_decl_plans_named(plan.name)
                            .flat_map(|own| &own.compiled_routine_keys)
                            .filter_map(|own| compiled_fns.get_lazy(own))
                            .any(|own| Arc::ptr_eq(own, body.source()))
                })
                .collect()
        };
        if foreign.is_empty() {
            return;
        }
        {
            let mut routines = self.types.routines_mut();
            for key in &foreign {
                routines.functions_mut().remove(key);
            }
        }
        self.invalidate_fn_resolution_for_keys([plan.name]);
    }
}
