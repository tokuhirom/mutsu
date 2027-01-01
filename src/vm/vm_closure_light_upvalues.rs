//! What a light closure call reads its captured variables from.
//!
//! `capture_upvalues` records a capture by index only when it is a shared cell
//! or a binding nothing can change. A plain scalar the compiler sees no write
//! to is left out (`None`), because its analysis can miss one, and the full
//! call reads it by name instead: from the closure's own capture, which it
//! installs under its frame. The light call has no such frame, so it makes
//! that read itself, once per call, before the body starts.

use super::*;
use crate::light_closure_shape::LightClosureShape;
use std::borrow::Cow;

impl Interpreter {
    /// The captured variables of `data` by upvalue index, with every entry
    /// the light body `shape` reads present; `None` when one of them has no
    /// answer here and the full call has to look for it.
    ///
    /// A by-name read asks the stores of a compunit's file-scope and `our`
    /// variables before the capture, so a missing entry is read from the
    /// capture only when they cannot answer: a routine around the closure
    /// declares the variable (`running_code_routine_scoped`), or none of
    /// them holds the name.
    // Cost: O(u) when every entry is recorded, u = upvalues the body reads;
    // else a copy of the closure's upvalues and a probe of its capture for
    // each entry that is not, after a hash probe of each store.
    pub(super) fn light_upvalues<'d>(
        &self,
        data: &'d crate::value::SubData,
        cc: &CompiledCode,
        shape: &LightClosureShape,
    ) -> Option<Cow<'d, [Option<Value>]>> {
        let recorded = &data.upvalues;
        let missing = |index: &&u32| !matches!(recorded.get(**index as usize), Some(Some(_)));
        if !shape.upvalues.iter().any(|index| missing(&index)) {
            return Some(Cow::Borrowed(recorded));
        }
        if cc.declared_in_routine {
            return None;
        }
        let mut filled = recorded.clone();
        for index in shape.upvalues.iter().filter(missing) {
            let sym = *cc.upvalue_syms.get(*index as usize)?;
            *filled.get_mut(*index as usize)? =
                Some(self.unrecorded_capture(data, cc, shape, sym)?);
        }
        Some(Cow::Owned(filled))
    }

    /// The value of the captured variable `sym` of `data` that
    /// `capture_upvalues` left out; `None` when the full call has to look for
    /// it ([`Self::light_upvalues`]).
    // Cost: O(1), a hash probe of each store that may hold the name and one of
    // the capture.
    pub(super) fn unrecorded_capture(
        &self,
        data: &crate::value::SubData,
        cc: &CompiledCode,
        shape: &LightClosureShape,
        sym: crate::symbol::Symbol,
    ) -> Option<Value> {
        if let Some(value) = self.package_body_capture(data, cc, shape, sym) {
            return Some(value);
        }
        let from_capture = sym.with_str(|name| {
            name.starts_with(|c: char| c.is_alphabetic())
                && !crate::qualified::is_qualified(sym)
                && (cc.is_routine_scoped_free(sym)
                    || (!self.lexicals.unit_lexicals.read().contains_name(name)
                        && self.env_read_frame_probes_miss(name, sym)))
        });
        if !from_capture {
            return None;
        }
        let value = data.env.get_sym(sym)?;
        value.is_plain_local_read().then(|| value.clone())
    }

    /// The variable `sym` of the package body the routine `data` is declared
    /// in, which the by-name read of a routine asks first
    /// (`package_body_routine_read`). That read asks it of the running frame;
    /// here the closure's is not pushed yet, so the same questions go to the
    /// closure's package and code. `None` also when one of them has no answer
    /// before the call: a role's body, a unit made by `EVAL`, a `for`
    /// parameter of the name around the call, a name the body writes.
    // Cost: one `is_empty` test while no package body declares a variable;
    // else O(l + f), l = names of the running `for` parameters, f = names the
    // closure's code and capture list, plus the store's probe.
    fn package_body_capture(
        &self,
        data: &crate::value::SubData,
        cc: &CompiledCode,
        shape: &LightClosureShape,
        sym: crate::symbol::Symbol,
    ) -> Option<Value> {
        if !cc.is_routine || self.lexicals.package_lexicals.read().is_empty() {
            return None;
        }
        if crate::qualified::is_global_package(data.package)
            || crate::qualified::is_routine_scoped_package(data.package)
            || crate::qualified::is_qualified(sym)
            || data.fixtures.as_ref().is_some_and(|f| f.role.is_some())
            || !self.lexicals.mainline_lexical_subs.is_empty()
            || shape.named_captures.contains(&sym)
            || cc.is_routine_scoped_free(sym)
            || cc.our_over_my.contains(&sym)
            || cc.body_block_free.contains(&sym)
            || cc.my_over_our.contains(&sym)
            || data.authoritative_captures.contains(&sym)
            || data.own_cell_captures.contains(&sym)
            || cc.authoritative_free_vars.contains(&sym)
        {
            return None;
        }
        sym.with_str(|name| {
            if self.topic_state.name_bound_by_loop_param(name) {
                return None;
            }
            let table = self.lexicals.package_lexicals.read();
            let package = cc.package_home(sym).unwrap_or(data.package);
            table.get(package.as_str())?.get(name).cloned()
        })
    }
}
