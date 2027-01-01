//! List methods that call a block on each element of an Array: `@a.sort({
//! $_++ })`, `@a.unique(as => { inc($_) })`. The block's `$_` is the element's
//! own container, so what it stores changes the Array.
//!
//! Handing a container out turns the element into a cell for good, so only a
//! callback that may store gets them. `.map`, `.grep` and `.first` have their
//! own way (`vm_topic_element.rs`).

use super::*;
use crate::opcode::{RWARG_POSITIONAL_UNKNOWN, RwArgCallee, RwArgCalleeMark};

/// The list methods that take a callback to call on each element.
// Cost: O(1).
fn calls_back_on_elements(method: Symbol) -> bool {
    crate::sym_in!(
        method,
        "sort"
            | "classify"
            | "categorize"
            | "min"
            | "max"
            | "minmax"
            | "unique"
            | "squish"
            | "repeated"
            | "toggle"
    )
}

/// Whether an argument of `param` is bound with its container.
// Cost: O(t), t = traits of the parameter.
fn takes_container(param: &crate::ast::ParamDef) -> bool {
    param.sigilless || param.traits.iter().any(|t| t == "rw" || t == "raw")
}

/// A container of its own for what `cell` holds, of the same type.
// Cost: O(1).
fn copied_container(cell: &Value) -> Value {
    let copy = cell.deref_container().into_container_ref();
    if let (ValueView::ContainerRef(from), ValueView::ContainerRef(to)) = (cell.view(), copy.view())
        && let Some(of) = crate::value::lookup_container_constraint(&from)
    {
        crate::value::register_container_constraint(&to, &of);
    }
    copy
}

impl Interpreter {
    /// `target.method(args)` run over the element containers of the Array
    /// `target`, when a callback among `args` may store into them. `None` for
    /// any other call.
    // Cost: O(1) for another method or without a callback; else O(a * n), a =
    // arguments, n = instructions of the callback, and the call itself when one
    // may store.
    pub(crate) fn try_storing_callback_over_elements(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        let Some(cells) = self.elements_for_storing_callback(target, method, args) else {
            return Ok(None);
        };
        self.call_method_with_values(cells, method.as_str(), args.to_vec())
            .map(Some)
    }

    /// The Array `target` as a list of its element containers, when
    /// `target.method(args)` calls back on them and the callback may store.
    // Cost: as `try_storing_callback_over_elements`, without the call; O(k)
    // more when one may store, k = elements.
    pub(crate) fn elements_for_storing_callback(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
    ) -> Option<Value> {
        if args.is_empty()
            || !target.is_array_view_value()
            || !calls_back_on_elements(method)
            || !args.iter().any(|arg| self.may_store_into_element(arg))
        {
            return None;
        }
        let name = method.as_str();
        if !self.is_plain_array_for(target, name) {
            return None;
        }
        let mut cells = Self::array_element_cells(target)?;
        // As in rakudo, `.sort` sorts a copy of the Array, and the first
        // element is only the start value of an extremum.
        let copied = match name {
            "sort" => cells.len(),
            "min" | "max" | "minmax" => 1.min(cells.len()),
            _ => 0,
        };
        for cell in &mut cells[..copied] {
            *cell = copied_container(cell);
        }
        Some(Value::array(cells))
    }

    /// Whether `arg`, an argument or the value of a named one, is a block or a
    /// routine that stores into what it is called on, or hands it to a routine
    /// that takes containers.
    // Cost: O(p + n + c * r), p = parameters, n = instructions, c = calls in
    // the code that name the topic, r = candidates of a called routine.
    fn may_store_into_element(&mut self, arg: &Value) -> bool {
        let arg = arg.deref_container();
        let callback = match arg.view() {
            ValueView::Pair(_, value) | ValueView::ValuePair(_, value) => value.deref_container(),
            _ => arg,
        };
        let ValueView::Sub(data) = callback.view() else {
            return false;
        };
        if let Some(first) = data.param_defs.iter().find(|pd| !pd.named)
            && first.name != "_"
        {
            return takes_container(first);
        }
        let Some(code) = data.compiled_code.as_ref() else {
            return false;
        };
        code.writes_topic || self.hands_topic_to_container_parameter(&data, code)
    }

    /// Whether `code` calls a named routine with `$_` and one of the routine's
    /// parameters takes the container of its argument.
    // Cost: O(n + c * r), as [`Self::may_store_into_element`].
    fn hands_topic_to_container_parameter(
        &mut self,
        data: &crate::value::SubData,
        code: &CompiledCode,
    ) -> bool {
        let topic = crate::symbol::wk::topic();
        let names_topic = |op: &OpCode| matches!(op, OpCode::WrapVarRef { name_idx, .. } if code.const_sym(*name_idx) == topic);
        let Some(first) = code.ops.iter().position(names_topic) else {
            return false;
        };
        code.ops[first..].iter().any(|op| match op {
            OpCode::CallFunc { name_idx, .. } | OpCode::CallFuncNamed { name_idx, .. } => self
                .rw_arg_callee_takes_container(
                    code,
                    &RwArgCalleeMark {
                        positional: RWARG_POSITIONAL_UNKNOWN,
                        stack_offset: 0,
                        callee: RwArgCallee::Named {
                            name_idx: *name_idx,
                        },
                    },
                ),
            // A routine of the block the callback is written in.
            OpCode::CallOnCodeVar {
                upvalue: Some(index),
                ..
            } => data
                .upvalues
                .get(*index as usize)
                .and_then(Option::as_ref)
                .is_some_and(|called| {
                    matches!(called.deref_container().view(), ValueView::Sub(called)
                        if called.param_defs.iter().any(takes_container))
                }),
            _ => false,
        })
    }
}
