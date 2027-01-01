//! The `|c` parameter of a light closure call (#17497, ADR-23784 step 5).
//!
//! `|c` takes the arguments the other parameters leave as one Capture whose
//! elements are the arguments' own containers, so `c[0] = 5` and `f(|c)` reach
//! the caller's variables. A light routine call gets each argument with the
//! variable it is (`vm_light_capture_param.rs`); a call of a code value has the
//! values on the stack and the variables in the call site's descriptor. Here
//! the two are put together, and the rules of the routine's `|c` decide.

use super::vm_closure_light_spread::SpreadArgs;
use super::vm_misc_assign::readonly_for_param_slot_value;
use super::*;
use crate::param_slurpy_shape::LightSlurpyParams;

impl SpreadArgs {
    /// Lay `args` out for `params`, a signature ending in a `|c`, whose body
    /// only computes with the elements: the Capture holds plain values. `None`
    /// when the general binder has to answer: a missing argument, a named one,
    /// or an undefined variable.
    // Cost: O(a), a = arguments.
    pub(super) fn capture_values(params: &LightSlurpyParams, args: &[Value]) -> Option<Self> {
        let (fixed, surplus) = args.split_at_checked(params.fixed)?;
        let elements = surplus
            .iter()
            .map(|arg| {
                let value = arg.unwrap_varref();
                (!is_pair(value) && !value.is_proxy_value()).then(|| value.deref_container())
            })
            .collect::<Option<Vec<_>>>()?;
        Some(Self::with_capture(fixed, elements))
    }

    /// The slots of the `fixed` arguments and of the Capture of `elements`.
    // Cost: O(f), f = fixed arguments.
    fn with_capture(fixed: &[Value], elements: Vec<Value>) -> Self {
        let mut slots = Vec::with_capacity(fixed.len() + 1);
        slots.extend_from_slice(fixed);
        slots.push(Value::capture(elements, crate::value::ValueMap::default()));
        Self::Items(slots)
    }
}

impl Interpreter {
    /// Lay the arguments `stack[start..end]` of the call `arg_sources_idx`
    /// describes out for `params`, a signature ending in a `|c`: the Capture
    /// holds the container of each argument that is a variable. A variable
    /// held as a plain value is given its shared cell first, as the general
    /// binder gives it one, while the caller's frame is current. `None` when
    /// that binder has to answer: a missing or a named argument, or one the
    /// rules of [`Self::light_capture_element_bind`] decline.
    // Cost: O(a), a = arguments and the items slips spread into, plus one
    // cell promotion per variable.
    #[inline(never)]
    pub(super) fn capture_light_args(
        &mut self,
        params: &LightSlurpyParams,
        code: &CompiledCode,
        (start, end): (usize, usize),
        (slip, arg_sources_idx): (bool, Option<u32>),
    ) -> Option<SpreadArgs> {
        let args = &self.stack[start..end];
        if slip {
            // `f(|c)` hands on the containers the other Capture holds. Of a
            // call that has other arguments, which of them is a variable is
            // lost.
            if args.len() != 1 {
                return None;
            }
            let items = crate::vm::vm_call_helpers::spread_slip_args(code, arg_sources_idx, args);
            let (fixed, surplus) = items.split_at_checked(params.fixed)?;
            if items.iter().any(is_pair)
                || !surplus.iter().all(|arg| self.element_is_bound(code, arg))
            {
                return None;
            }
            let fixed: Vec<Value> = fixed.iter().map(Value::deref_container).collect();
            return Some(SpreadArgs::with_capture(&fixed, surplus.to_vec()));
        }
        if args.len() < params.fixed || args.iter().any(is_pair) {
            return None;
        }
        let args = args.to_vec();
        let mut elements = Vec::with_capacity(args.len() - params.fixed);
        for (i, arg) in args.iter().enumerate().skip(params.fixed) {
            elements.push(self.capture_light_element(code, arg_sources_idx, i, arg)?);
        }
        Some(SpreadArgs::with_capture(&args[..params.fixed], elements))
    }

    /// The cell in which the running closure holds the variable `name`, whose
    /// value is `value`.
    // Cost: O(u), u = upvalues of `code`.
    fn upvalue_cell_of(&self, code: &CompiledCode, name: Symbol, value: &Value) -> Option<Value> {
        let index = code.upvalue_syms.iter().position(|sym| *sym == name)?;
        let cell = self.upvalues.get(index)?.as_ref()?;
        (cell.is_container_ref() && cell.deref_container().same_binding(value))
            .then(|| cell.clone())
    }

    /// Whether `arg`, no variable of the caller's as far as the call site
    /// knows, is what a `|c` holds for it: a value, or a cell on the stack.
    // Cost: O(1); O(n) for an Array, n = its elements.
    fn element_is_bound(&self, code: &CompiledCode, arg: &Value) -> bool {
        !arg.is_varref() && self.light_sigilless_bind(arg, None, code).is_some()
    }

    /// The element of a `|c` for the argument `arg` at `position` of the call.
    // Cost: O(|name|), plus one cell promotion for a variable that has none.
    pub(super) fn capture_light_element(
        &mut self,
        code: &CompiledCode,
        arg_sources_idx: Option<u32>,
        position: usize,
        arg: &Value,
    ) -> Option<Value> {
        let source = arg_sources_idx
            .and_then(|idx| code.constants[idx as usize].as_array_data())
            .and_then(|sources| sources.get(position))
            .filter(|source| !source.is_nil());
        let Some(source) = source else {
            return self.element_is_bound(code, arg).then(|| arg.clone());
        };
        // A native variable's entry names its type as well.
        if source.as_array_data().is_some() || arg.is_varref() {
            return None;
        }
        let (name, slot) = crate::vm::vm_call_helpers::decode_arg_source_entry(source)?;
        // An aggregate is its own container.
        if name.starts_with(['@', '%']) {
            return self.element_is_bound(code, arg).then(|| arg.clone());
        }
        let name = Symbol::intern(&name);
        // The variables whose value a `WrapVarRef` passes in their place.
        if let Some(slot) = slot
            && (self.readonly_term_holds_value(code, slot)
                || self.for_topic_slot_is_readonly_value(code, slot)
                || readonly_for_param_slot_value(code, slot, &self.locals)
                || self.marked_readonly_term(code, slot, name)
                || self.wrap_source_readonly_binding(code, name, slot))
        {
            return Some(arg.deref_container());
        }
        // A closed-over variable's container is the one the running closure
        // holds, as in the tag `WrapVarRef` makes.
        let held = (slot.is_none() && !arg.is_container_ref())
            .then(|| self.upvalue_cell_of(code, name, arg))
            .flatten()
            .unwrap_or_else(|| arg.clone());
        let varref = Value::varref_slotted(name, held, None, Some(slot.unwrap_or(u32::MAX)));
        let bind = self.light_capture_element_bind(&varref, Some(code), code)?;
        self.stack.push(varref);
        self.bind_light_sigilless_arg(self.stack.len() - 1, bind, Some(code));
        self.stack.pop()
    }
}

/// Whether `arg` is a Pair, which may be a named argument.
// Cost: O(1).
fn is_pair(arg: &Value) -> bool {
    matches!(arg.view(), ValueView::Pair(..) | ValueView::ValuePair(..))
}
