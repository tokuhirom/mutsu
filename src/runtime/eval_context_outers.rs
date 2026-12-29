//! The variables of the scopes around an `EVAL` context (#25443).
//!
//! `EVAL $code, context => CALLER::` compiles the snippet as if it stood in the
//! frame the context names. A frame's env holds what its code declares and
//! what it captured, and a closure captures only the names it mentions; the
//! snippet may name any variable of a scope around that code. Those scopes'
//! frames are found on the caller-frame stack through the static outer chain
//! (ADR-21159), and their slots hold the variables.

use super::accessors_stash::eval_context_unit;
use super::*;
use crate::opcode::CompiledCode;

/// A variable of a scope around an `EVAL` context.
pub(crate) struct ContextOuterLexical {
    pub(crate) name: Symbol,
    /// What the slot held when the `EVAL` began.
    pub(crate) value: Value,
    /// The variable's slot, as an index into every frame's slots.
    slot: usize,
    /// The slot base of the frame that declares it.
    frame_base: usize,
    /// Whether the declaration is one of a unit's mainline, which records the
    /// type by name where a routine's does not.
    mainline: bool,
    /// The declared type of a scalar.
    pub(crate) scalar_type: Option<String>,
}

/// Whether a snippet names the variable of a slot called `name`.
// Cost: O(1).
fn is_context_name(name: &str) -> bool {
    crate::env::is_eval_context_lexical(name) || crate::env::is_user_lexical_or_term_key(name)
}

/// The code at `addr`, the address a call recorded of its caller's frame.
// Cost: O(1).
fn recorded_code<'a>(addr: usize) -> Option<&'a CompiledCode> {
    // SAFETY: a caller-frame entry, a light stub and a `VmCallFrame` record the
    // `CompiledCode` of a frame that waits for the call to return, which keeps
    // it alive until then (see `flush_calling_frame_slots` and
    // `VmCallFrame::caller_code`). The reference is used while the record is
    // on its stack.
    (addr != 0).then(|| unsafe { &*(addr as *const CompiledCode) })
}

impl Interpreter {
    /// The variables an `EVAL` with context `ctx` can name that are not of
    /// the context frame itself (`own` names those): each scope around the
    /// frame's code whose own frame still runs gives the ones it declares
    /// that the code inside it sees, innermost scope first.
    // Cost: O(d * (c + s) + n * c * s), d = the static scopes around the
    // context's code, c = the caller-frame depth, s = the slots of one of their
    // frames, n = the variables found.
    pub(crate) fn context_outer_lexicals(
        &self,
        ctx: &Value,
        own: &HashSet<Symbol>,
    ) -> Vec<ContextOuterLexical> {
        let mut found: Vec<ContextOuterLexical> = Vec::new();
        let Some((code, mut base)) = self
            .eval_context_frame(ctx)
            .and_then(|entry| entry.flushed_frame)
        else {
            return found;
        };
        let mut inner = recorded_code(code).and_then(|code| code.static_info.as_ref());
        while let Some(info) = inner
            && let Some(outer) = &info.outer
        {
            let frame = self.running_frame_of(base, |code| {
                code.static_info
                    .as_ref()
                    .is_some_and(|info| info.id == outer.id)
            });
            // A body compiled again at run time or for a BEGIN-time
            // declaration has a unit descriptor of its own: of the program's
            // code, that stands for the program's mainline.
            let frame = frame.or_else(|| {
                (outer.outer.is_none()
                    && eval_context_unit(ctx) == Some(crate::runtime::main_unit()))
                .then(|| self.running_frame_of(base, |code| code.unit_mainline))
                .flatten()
            });
            if let Some((code, outer_base)) = frame {
                base = outer_base;
                for (slot, name) in code.locals_sym.iter().enumerate().rev() {
                    let Some(desc) = code.binding_descs.get(slot) else {
                        continue;
                    };
                    if !desc.declared_here
                        || desc.flags.block_scoped() && !info.outer_block_names.contains(name)
                        || !is_context_name(name.as_str())
                        || own.contains(name)
                        || found.iter().any(|known| known.name == *name)
                    {
                        continue;
                    }
                    // A slot nothing has written is a declaration still to
                    // come.
                    let Some(value) = self
                        .locals
                        .absolute_slot(base + slot)
                        .filter(|value| !value.is_nil())
                    else {
                        continue;
                    };
                    let scalar_type = self
                        .slot_type_record_retired(code, slot)
                        .then(|| self.baked_slot_constraint(code, slot))
                        .flatten()
                        .and_then(|tc| tc.as_str().map(str::to_owned));
                    found.push(ContextOuterLexical {
                        name: *name,
                        value: value.clone(),
                        slot: base + slot,
                        frame_base: base,
                        mainline: code.unit_mainline,
                        scalar_type,
                    });
                }
            }
            inner = Some(outer);
        }
        // A mainline's declaration records its type in the env of its frame, a
        // caller of the running one.
        for outer in &mut found {
            if outer.mainline && outer.scalar_type.is_none() && !self.hidden_by_a_callee(outer) {
                let key = super::runtime_var_meta::type_meta_key_for_sym(outer.name);
                outer.scalar_type = self
                    .env
                    .get_through_callers(key.as_str())
                    .and_then(|record| record.as_str().map(str::to_owned));
            }
        }
        found
    }

    /// The frames that wait for a call to return: the code of each and its slot
    /// base. A call records its caller's frame in a caller-frame entry, in a
    /// light stub or in its `VmCallFrame`, by its kind, so they come in no
    /// order and one may come twice.
    // Cost: O(1) to make, O(c) to run through, c = the call depth.
    fn waiting_frames(&self) -> impl Iterator<Item = (&CompiledCode, usize)> {
        let entries = self
            .callframe_stack
            .iter()
            .filter_map(|entry| entry.flushed_frame);
        let stubs = self.callframe_stack.light.iter().map(|stub| stub.frame);
        let calls = self.call_frames.iter().filter_map(|frame| {
            Some((frame.caller_code, frame.saved_locals_base.as_ref()?.base()))
        });
        entries
            .chain(stubs)
            .chain(calls)
            .filter_map(|(code, base)| Some((recorded_code(code)?, base)))
    }

    /// The innermost waiting frame whose slots start at `below` or lower and
    /// whose code `wanted` takes: its code and slot base.
    // Cost: O(c), c = the call depth.
    fn running_frame_of(
        &self,
        below: usize,
        wanted: impl Fn(&CompiledCode) -> bool,
    ) -> Option<(&CompiledCode, usize)> {
        self.waiting_frames()
            .filter(|(code, base)| *base <= below && wanted(code))
            .max_by_key(|(_, base)| *base)
    }

    /// Whether a frame called later than `outer`'s declares a variable of its
    /// name: what the env then holds under the name is that one's.
    // Cost: O(c * s), c = the call depth, s = the slots of a frame.
    fn hidden_by_a_callee(&self, outer: &ContextOuterLexical) -> bool {
        self.waiting_frames()
            .filter(|(_, base)| *base > outer.frame_base)
            .any(|(code, _)| {
                code.locals_sym.iter().enumerate().any(|(slot, name)| {
                    *name == outer.name
                        && code
                            .binding_descs
                            .get(slot)
                            .is_some_and(|desc| desc.declared_here)
                })
            })
    }

    /// Store what the snippet left in `outers`' names back into their slots.
    /// A variable in a shared cell needs nothing: the snippet wrote the cell.
    /// Answers the changes the calling env has to see as well.
    // Cost: O(n) env lookups, n = `outers`; O(c * s) for each changed one,
    // see `hidden_by_a_callee`.
    pub(crate) fn write_back_context_outers(
        &mut self,
        outers: &[ContextOuterLexical],
    ) -> Vec<(Symbol, Value)> {
        let mut changed = Vec::new();
        for outer in outers {
            let Some(current) = self.env.get_sym(outer.name).cloned() else {
                continue;
            };
            // One the snippet's run boxed (`box_carrier_free_var_writes`) gives
            // its slot the cell.
            if outer.value.is_container_ref()
                || current == outer.value
                || outer.slot >= self.locals.all_slots().len()
            {
                continue;
            }
            *self.locals.absolute_slot_mut(outer.slot) = current.clone();
            if !self.hidden_by_a_callee(outer) {
                changed.push((outer.name, current));
            }
        }
        changed
    }
}
