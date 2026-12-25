//! `GetLexFree` in a compiled body (`vm_spec_body`): a nested `my sub`'s read
//! of a variable of the routine that declares it (`vm_lexsub_free_slot`).
//!
//! The frame's op takes the binding on the first read of a call and keeps it
//! in a hidden local. A run takes every binding its body reads as the body
//! starts, right after the call's cells were selected: which binding a call
//! reads is fixed from then on, only its content changes. A read then asks
//! the guards the frame's filled read asks, and copies the content. Whatever
//! the frame would read by name (no binding, a failing guard, a content the
//! by-name read reshapes) stops the run, and the frame does that read.

use super::vm_lexsub_free_slot::lex_free_servable;
use super::vm_spec_exec::SpecRun;
use super::*;
use crate::opcode::LexFreeKind;

/// One variable of the declaring routine that a compiled body reads.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct SpecFree {
    name_idx: u32,
    kind: LexFreeKind,
}

impl SpecFree {
    /// The variable's name, with its sigil.
    // Cost: O(1).
    pub(super) fn name(self, code: &CompiledCode) -> Symbol {
        code.const_sym(self.name_idx)
    }
}

/// The index in `frees` of the variable that `op` reads, entered there on its
/// first read; `None` when `op` is not a read this tier takes. (A constant is
/// not one: its first read of a call goes by name.)
// Cost: O(f), f = variables entered so far.
pub(super) fn free_read_index(op: &OpCode, frees: &mut Vec<SpecFree>) -> Option<u16> {
    let OpCode::GetLexFree { name_idx, kind, .. } = *op else {
        return None;
    };
    if kind == LexFreeKind::Constant {
        return None;
    }
    let free = SpecFree { name_idx, kind };
    let at = frees.iter().position(|f| *f == free).unwrap_or_else(|| {
        frees.push(free);
        frees.len() - 1
    });
    u16::try_from(at).ok()
}

/// The index in `frees` of the variable of name constant `.0`, read as `.1`.
// Cost: O(f), f = `frees`.
pub(super) fn read_index(frees: &[SpecFree], (name_idx, kind): (u32, LexFreeKind)) -> Option<u16> {
    let free = SpecFree { name_idx, kind };
    u16::try_from(frees.iter().position(|f| *f == free)?).ok()
}

impl Interpreter {
    /// The bindings of `frees` for the running call, whose routine frame is
    /// pushed and whose cells are selected.
    // Cost: O(f * v), f = `frees`, v = the sub's free variables.
    pub(super) fn spec_free_bindings(
        &self,
        code: &CompiledCode,
        frees: &[SpecFree],
    ) -> Vec<Option<Value>> {
        frees
            .iter()
            .map(|f| self.lex_free_binding(code, f.name_idx, f.kind))
            .collect()
    }

    /// The value `SOp::Free(i)` pushes; `None` when the frame has to read it.
    // Cost: O(1); O(l) while `for` parameters run, l = their names.
    #[inline]
    pub(super) fn spec_free_read(&self, run: &SpecRun<'_>, i: u16) -> Option<Value> {
        let free = run.spec.frees.get(usize::from(i))?;
        let held = run.upvalues.get(usize::from(i))?.as_ref()?;
        if !self.lex_free_guards_hold_at(run.body, free.name_idx, free.kind) {
            return None;
        }
        let v = held.deref_clone();
        (lex_free_servable(&v, free.kind) && !v.is_proxy_value()).then_some(v)
    }
}
