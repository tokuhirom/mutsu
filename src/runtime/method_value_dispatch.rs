//! The dispatch of a method called as a function: `$m($obj)`, where `$m` is a
//! `method` term. `callsame` and its kin find the next candidate through the
//! class the method's invocant is typed by, when that class declares a method
//! of the name.

use super::*;

/// What [`Interpreter::push_method_value_dispatch`] pushed.
#[derive(Clone, Copy, Default, PartialEq, Eq)]
pub(crate) enum MethodValueDispatch {
    #[default]
    None,
    /// The context `samewith` reads, without a frame.
    Context,
    /// That context and a frame of the deferral candidates.
    Frame,
}

impl Interpreter {
    /// Push the dispatch frame of the method value `data`, called with `args`,
    /// its invocant first. A method without a typed invocant, or whose class
    /// declares no method of its name, gets none.
    // Cost: O(1) in a program that names no deferral builtin and for any code
    // but a method with a typed invocant, else O(m) plus the cost of
    // `push_method_dispatch_frame`, m = the MRO length of the invocant.
    pub(crate) fn push_method_value_dispatch(
        &mut self,
        data: &crate::value::SubData,
        cc: &crate::opcode::CompiledCode,
        args: &[Value],
    ) -> Result<MethodValueDispatch, RuntimeError> {
        if !cc.is_routine || !crate::opcode::dispatcher_possible() {
            return Ok(MethodValueDispatch::None);
        }
        let Some(class) = data
            .param_defs
            .first()
            .filter(|param| param.is_invocant)
            .and_then(|param| param.type_constraint.as_deref())
        else {
            return Ok(MethodValueDispatch::None);
        };
        let Some((invocant, rest)) = args.split_first() else {
            return Ok(MethodValueDispatch::None);
        };
        let class = crate::type_smiley::strip_type_smiley(class);
        let invocant = invocant.unwrap_varref().deref_container().clone();
        // A lexical class is known under its storage name.
        let receiver = match invocant.view() {
            ValueView::Package(name) => name,
            ValueView::Instance { class_name, .. } => class_name,
            _ => return Ok(MethodValueDispatch::None),
        };
        let mro = self.types.class_mro(receiver.as_str());
        let Some(&class) = mro
            .iter()
            .find(|c| crate::value::user_facing_type_name(c.as_str()) == class)
        else {
            return Ok(MethodValueDispatch::None);
        };
        let name = data.routine_cell.renamed().unwrap_or(data.name);
        if name.is_empty() || self.types.registry().user_methods(class, name).is_none() {
            return Ok(MethodValueDispatch::None);
        }
        let pushed = self.push_method_dispatch_frame(
            class.as_str(),
            name.as_str(),
            rest,
            invocant,
            None,
        )?;
        Ok(if pushed { MethodValueDispatch::Frame } else { MethodValueDispatch::Context })
    }

    /// Take back what [`Self::push_method_value_dispatch`] pushed.
    // Cost: O(1).
    pub(crate) fn pop_method_value_dispatch(&mut self, pushed: MethodValueDispatch) {
        if pushed == MethodValueDispatch::Frame {
            self.dispatch.pop_method_dispatch();
        }
        if pushed != MethodValueDispatch::None {
            self.dispatch.pop_method_samewith_context();
        }
    }

    /// Whether a call `$x.$code` is running, or the innermost routine is a
    /// method called by its code object, one with a name: a dispatcher with
    /// nothing to defer to.
    // Cost: O(b), b = blocks running inside the routine.
    pub(crate) fn in_empty_dispatcher(&self) -> bool {
        use mutsu_core::routine_frame::FrameDisplay;
        self.dispatch.method_dispatch_floor.is_some()
            || self
                .routine_stack
                .iter()
                .rev()
                .find(|frame| !frame.is_block && !frame.is_inlined_block)
                .is_some_and(|frame| {
                    matches!(frame.display, FrameDisplay::Method | FrameDisplay::Submethod)
                        && frame.name != crate::symbol::wk::anon_routine()
                        && !frame.name.is_empty()
                })
    }
}
