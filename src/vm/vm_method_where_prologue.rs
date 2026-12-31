//! The `where` clauses of an only method on the method fast binder (#22733).
//!
//! The fast binder binds every parameter before the method frame exists, and
//! a `where` clause is code that runs inside it, so a method with one used to
//! take the general binder on every call. As for a computed default
//! (`vm_method_default_prologue`), the binder leaves the clause for the
//! finished frame and runs it there, right before the body. Which clauses may
//! wait that long is what the light sub call asks too
//! (`crate::opcode::positional_prologue`): one that names a later parameter,
//! writes an outer variable or matches a regex keeps the general binder.
//!
//! A clause that is one comparison with an `Int` does not get here when the
//! argument is an `Int`: the call plan asks it as its guard
//! (`only_method_where_guard`).

use super::vm_method_default_prologue::DeferredDefault;
use super::vm_param_values::ParamValues;
use super::*;
use crate::param_code::ParamCode;

/// Whether the lean frame may run the `where` clause of `pd`, parameter `idx`
/// of `def`: one the fast binder may (`MethodDef::where_prologue`) that uses
/// no more of the frame than a lean body may.
// Cost: O(w) after the first call per method, w = the clauses it may run.
pub(super) fn lean_where_deferred(
    def: &crate::runtime::MethodDef,
    idx: usize,
    pd: &crate::ast::ParamDef,
) -> bool {
    pd.where_constraint.is_some()
        && def.where_prologue().contains(&(idx as u32))
        && pd
            .code
            .chunks()
            .and_then(|chunks| chunks.where_chunk.as_ref())
            .is_some_and(|chunk| {
                !chunk
                    .code
                    .frame_needs()
                    .any_of(super::vm_method_lean_frame::LEAN_CHUNK_REFUSES)
            })
}

/// The parameters of `def` whose `where` clause this call has to run, each
/// with the value it bound.
// Cost: O(w), w = such clauses; nothing for a method without any.
pub(super) fn where_values(
    def: &crate::runtime::MethodDef,
    bound: &ParamValues<'_>,
) -> Vec<(usize, Value)> {
    let values: Vec<(usize, Value)> = def
        .where_prologue()
        .iter()
        .filter_map(|&idx| {
            let idx = idx as usize;
            let sym = def.param_syms()[idx];
            let at = match bound.position_of(idx) {
                Some(at) => at?,
                None => bound.iter().position(|(_, s, _)| *s == sym)?,
            };
            Some((idx, bound[at].2.clone().into_deref()))
        })
        .collect();
    // Only a required parameter is listed, so the binder bound each one: a
    // clause left out here would never be asked.
    debug_assert_eq!(values.len(), def.where_prologue().len());
    values
}

impl Interpreter {
    /// Run the defaults the fast binder deferred and the `where` clauses of
    /// `wheres`, both in parameter order, inside the method frame.
    // Cost: as `run_method_default_prologue`, plus running each clause.
    #[inline(never)]
    pub(super) fn run_method_where_prologue(
        &mut self,
        (def, owner_sym, cc): (&crate::runtime::MethodDef, Symbol, &CompiledCode),
        defaults: &[DeferredDefault],
        wheres: &[(usize, Value)],
    ) -> Result<(), RuntimeError> {
        let mut defaults = defaults;
        for (idx, value) in wheres {
            let before = defaults.partition_point(|d| d.param_idx < *idx);
            let (now, later) = defaults.split_at(before);
            self.run_method_default_prologue(def, owner_sym, cc, now)?;
            defaults = later;
            let pd = &def.param_defs[*idx];
            if let Some(cmp) = pd.code.chunks().and_then(|chunks| chunks.where_int_compare)
                && self.topic_int_compare_holds(cmp, value) == Some(true)
            {
                continue;
            }
            self.check_positional_param_where_constraint(
                pd,
                &pd.name,
                def.param_syms()[*idx],
                value,
                false,
                false,
                false,
            )?;
        }
        self.run_method_default_prologue(def, owner_sym, cc, defaults)
    }
}
