//! `$obj.m(k => $v)` on a planned method whose parameters all bind values.
//!
//! A named argument naming a variable hands its callee the variable's
//! container, for an `is rw` or raw parameter, a `|c` or a `*%h` to write
//! through (`vm_lazy_named_args`): the site boxes the variable's slot in a
//! shared cell and registers its type constraint, about 4k instructions an
//! argument, on every call. A site whose last call a plan answered knows its
//! callee. When that method runs on the lean frame and has no parameter that
//! could keep a container, nothing sees whether the argument's Scalar is the
//! variable's or another one with its value: a readonly parameter binds the
//! value it holds at the call.
//!
//! So such a site gives each variable a Scalar of its own, which keys the call
//! as the variable's cell does (`plain_lane_arg_keys_into`), and replays the
//! plan. When the replay declines, the operands go back on the stack as they
//! were and the site goes on as before.

use super::vm_method_site_ic::MethodSiteIcAction;
use super::*;

/// The most named arguments handled: their operands wait in a fixed array.
const MAX_NAMED: usize = 8;

impl Interpreter {
    /// The `CallMethodMut` site at `ip`, when its named arguments include
    /// variables and the plan it recorded for the receiver's class binds only
    /// values: the replayed call. `None`, with the stack as it was, when the
    /// shape does not fit or the replay declines.
    // Cost: O(a), a = arguments, beyond the call; O(1) for a site without
    // out-of-band named arguments.
    pub(super) fn try_method_site_named_values(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Option<Result<(), RuntimeError>> {
        let OpCode::CallMethodMut {
            name_idx,
            arity,
            named_spec_idx: Some(spec_idx),
            ..
        } = code.ops[ip]
        else {
            return None;
        };
        let spec = code.named_arg_specs.get(spec_idx as usize)?;
        if spec.entries.len() > MAX_NAMED || spec.entries.iter().all(|e| e.wrap.is_none()) {
            return None;
        }
        let base = self.stack.len().checked_sub(arity as usize)?;
        let class = self.stack[base.checked_sub(1)?]
            .as_instance()
            .map(|instance| instance.class_name)?;
        let key = super::vm_method_site_ic::site_key(code, ip);
        let (MethodSiteIcAction::Plan { plan, .. }, _) =
            self.method_site_ic_entry(key, class, code.const_sym(name_idx))?
        else {
            return None;
        };
        if !plan.binds_only_values() {
            return None;
        }
        let mut operands: [Value; MAX_NAMED] = std::array::from_fn(|_| Value::NIL);
        for (operand, e) in operands.iter_mut().zip(&spec.entries) {
            let read = self.stack.get(base + e.pos as usize)?;
            *operand = match e.wrap {
                Some((name_idx, slot, _)) => {
                    let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
                    // The topic's container is found through what it aliases.
                    if name == "_" {
                        return None;
                    }
                    let value =
                        self.lazy_named_current_value_of(code, name, Some(slot), Some(read))?;
                    if value.is_container_ref() {
                        value
                    } else if value.is_proxy_value()
                        || matches!(value.view(), ValueView::HashEntryRef { .. })
                    {
                        return None;
                    } else {
                        value.into_container_ref()
                    }
                }
                None if e.readonly => Self::readonly_named_value(read.clone()),
                None => read.clone(),
            };
        }
        // The operands change places with the Pairs, so a declined replay can
        // put them back.
        for (operand, e) in operands.iter_mut().zip(&spec.entries) {
            let value = std::mem::replace(operand, Value::NIL);
            let pair = Value::pair_str_key(&code.constants[e.key_idx as usize], value);
            *operand = std::mem::replace(&mut self.stack[base + e.pos as usize], pair);
        }
        let result = self.try_method_site_ic(code, ip);
        if result.is_none() {
            for (operand, e) in operands.into_iter().zip(&spec.entries) {
                self.stack[base + e.pos as usize] = operand;
            }
        }
        result
    }

    /// A readonly parameter's value in the readonly binding container a named
    /// argument of it holds (`MakeNamedArg { readonly: true }`).
    // Cost: O(1).
    pub(super) fn readonly_named_value(value: Value) -> Value {
        Value::container_ref(crate::gc::Gc::new(
            crate::value::ContainerCell::new_readonly_binding(
                value.deref_container(),
                crate::ast::ReadonlyKind::Alias,
            ),
        ))
    }
}
