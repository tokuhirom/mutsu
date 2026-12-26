//! A trailing `|c` parameter on the positional-light call path (ADR-23784
//! step 5).
//!
//! `|c` takes the arguments left over as one Capture whose elements are the
//! arguments' own containers, as a `\x` parameter would bind each of them. So
//! each surplus argument is classified and bound by the `\x` rules
//! (`vm_call_light_sigilless.rs`), and the Capture they are packed into is
//! then one ordinary read-only argument. A named argument, and an argument
//! those rules decline, keeps the general binder.

use super::vm_call_light_sigilless::LightSigillessBind;
use super::*;

impl Interpreter {
    /// How `arg` becomes an element of a `|c` Capture, or `None` when it needs
    /// the general binder (`capture_container_impl`).
    // Cost: O(1) env probes; O(n) for an Array argument, n = its elements.
    pub(super) fn light_capture_element_bind(
        &self,
        arg: &Value,
        caller_code: Option<&CompiledCode>,
        callee: &CompiledCode,
    ) -> Option<LightSigillessBind> {
        // An aggregate variable, or an element read, contributes its value:
        // no cell of the caller's stands for it.
        if let Some((name, _, index)) = arg.as_varref()
            && (index.is_some() || name.as_str().starts_with(['@', '%']))
        {
            return Some(LightSigillessBind::Readonly);
        }
        self.light_sigilless_bind(arg, caller_code, callee)
            // The topic's write-back at exit reads a parameter's slot, which
            // an element does not have.
            .filter(|bind| *bind != LightSigillessBind::TopicValue)
    }

    /// Whether [`Self::pack_light_capture`] may pack `surplus`, the arguments
    /// from the `|c` parameter on.
    // Cost: O(s), s = surplus arguments, plus `light_capture_element_bind` for
    // each.
    pub(super) fn light_capture_args_admitted(
        &self,
        surplus: &[Value],
        caller_code: Option<&CompiledCode>,
        callee: &CompiledCode,
    ) -> bool {
        surplus.iter().all(|arg| {
            Self::is_callsite_line_marker(arg)
                || (!matches!(arg.unwrap_varref().view(), ValueView::Pair(..))
                    && self
                        .light_capture_element_bind(arg, caller_code, callee)
                        .is_some())
        })
    }

    /// Replace `stack[start..]`, the arguments a `|c` parameter takes, by the
    /// Capture of them, while the CALLER's frame is still current (a variable
    /// is promoted to a shared cell in the caller's slot).
    /// [`Self::light_capture_args_admitted`] admitted the arguments.
    // Cost: O(s), s = surplus arguments, plus one cell promotion per variable.
    #[inline(never)]
    pub(super) fn pack_light_capture(
        &mut self,
        start: usize,
        caller_code: Option<&CompiledCode>,
        callee: &CompiledCode,
    ) {
        for pos in start..self.stack.len() {
            let bind = self.light_capture_element_bind(&self.stack[pos], caller_code, callee);
            debug_assert!(
                bind.is_some(),
                "a light bind was handed a capture argument its dispatch site did not check"
            );
            self.bind_light_sigilless_arg(
                pos,
                bind.unwrap_or(LightSigillessBind::Readonly),
                caller_code,
            );
        }
        let elements = self.stack.split_off(start);
        self.stack
            .push(Value::capture(elements, crate::value::ValueMap::default()));
    }
}
