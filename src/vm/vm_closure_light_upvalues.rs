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
            if !value.is_plain_local_read() {
                return None;
            }
            *filled.get_mut(*index as usize)? = Some(value.clone());
        }
        Some(Cow::Owned(filled))
    }
}
