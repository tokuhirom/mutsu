//! What a light call of a block (`{ $s += $_ }`, `{ g($_) }`) has to know of
//! the block's topic, which it holds in a slot (`opcode::topic_param_code`,
//! ADR-23784 step 5, #17497).
//!
//! The block's `$_` is the argument's variable. The slot holds its value, which
//! the body can tell apart in two ways: a callee binds the variable, or the
//! body reads the topic again after something wrote the variable.

use crate::light_closure_methods::frame_free_builtin;
use crate::opcode::arg_descriptor::arg_source_variable;
use crate::opcode::{CompiledCode, OpCode, RWARG_ACCESSOR, RWARG_ACCESSOR_UNKNOWN};
use crate::symbol::wk;

/// A call the topic is an argument of.
#[derive(Debug, Clone, Copy)]
pub struct TopicArg {
    /// The callee's name constant.
    pub name_idx: u32,
    /// The signature index of the argument, as `RwArgCalleeMark::positional`
    /// has it for one a `*@x` may show the container of.
    pub positional: u32,
    pub callee: TopicCallee,
}

/// Who takes the topic.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TopicCallee {
    /// A routine called by name. `builtin`: a built-in of that name takes its
    /// arguments' values.
    Routine { builtin: bool },
    /// A method. `builtin`: a built-in one of that name copies its arguments.
    Method { builtin: bool },
}

/// The calls the body of `cc`, a topic-in-a-slot twin, hands its topic to, or
/// `None` when one of them, or anything else, takes the topic's container.
// Cost: O(n + a), n = ops, a = the call sites' argument descriptors.
pub(crate) fn topic_call_args(cc: &CompiledCode) -> Option<Box<[TopicArg]>> {
    let topic = wk::topic();
    let mut args = Vec::new();
    let mut routine_args = 0usize;
    let mut wrapped = 0usize;
    for (ip, op) in cc.ops.iter().enumerate() {
        let (name_idx, sources) = match op {
            OpCode::WrapVarRef { name_idx, .. } if cc.const_sym(*name_idx) == topic => {
                wrapped += usize::from(
                    !(crate::light_list_items::feeds_list(cc, ip)
                        || crate::light_list_items::ends_body(cc, ip)),
                );
                continue;
            }
            OpCode::CallFunc {
                name_idx,
                arg_sources_idx,
                ..
            }
            | OpCode::CallFuncNamed {
                name_idx,
                arg_sources_idx,
                ..
            }
            | OpCode::CallMethod {
                name_idx,
                arg_sources_idx,
                ..
            }
            | OpCode::CallMethodMut {
                name_idx,
                arg_sources_idx,
                ..
            }
            | OpCode::CallOnCodeVar {
                name_idx,
                arg_sources_idx,
                ..
            } => (*name_idx, *arg_sources_idx),
            OpCode::CallOnValue {
                arg_sources_idx, ..
            } => (u32::MAX, *arg_sources_idx),
            _ => continue,
        };
        let Some(items) = sources.and_then(|idx| cc.constants[idx as usize].as_array_data()) else {
            continue;
        };
        let mut unknown = false;
        let mut positional = 0u32;
        for item in items.iter() {
            // A named argument's descriptor is a list, or names its key.
            let named = item.as_array_data().is_some()
                || item.as_str().is_some_and(|name| name.contains('='));
            if arg_source_variable(item).is_some_and(|name| name == "_") {
                let builtin = |takes: fn(&str) -> bool| cc.const_sym(name_idx).with_str(takes);
                let callee = match op {
                    _ if named => return None,
                    OpCode::CallFunc { .. } | OpCode::CallFuncNamed { .. } => {
                        routine_args += 1;
                        TopicCallee::Routine {
                            builtin: builtin(frame_free_builtin),
                        }
                    }
                    OpCode::CallMethod { .. } | OpCode::CallMethodMut { .. } => {
                        TopicCallee::Method {
                            builtin: builtin(copies_arguments),
                        }
                    }
                    _ => return None,
                };
                args.push(TopicArg {
                    name_idx,
                    positional: if unknown {
                        RWARG_ACCESSOR_UNKNOWN
                    } else {
                        positional + RWARG_ACCESSOR
                    },
                    callee,
                });
            }
            unknown |= crate::opcode::arg_descriptor::arg_source_entry_is_slip(item);
            positional += u32::from(!named);
        }
    }
    (wrapped == routine_args).then(|| args.into_boxed_slice())
}

/// The built-in methods that store copies of their arguments.
// Cost: O(|name|).
fn copies_arguments(name: &str) -> bool {
    matches!(name, "push" | "append" | "unshift" | "prepend")
}

/// Whether `cc`, a topic-in-a-slot twin, reads its topic after a routine call
/// or a store to a variable around the block, either of which may have written
/// the variable the topic is.
// Cost: O(n), n = ops.
pub(crate) fn topic_read_after_effect(cc: &CompiledCode) -> bool {
    let topic = cc.locals.len() as u32 - 1;
    let effect = cc.ops.iter().position(|op| {
        matches!(
            op,
            OpCode::CallFunc { .. }
                | OpCode::CallFuncNamed { .. }
                | OpCode::CallOnValue { .. }
                | OpCode::CallOnCodeVar { .. }
                | OpCode::SetGlobal(..)
                | OpCode::SetUpvalue { .. }
                | OpCode::AtomicCompoundVar { .. }
                | OpCode::IndexAssignExprNamed { .. }
                | OpCode::PostIncrement(_, None)
                | OpCode::PostDecrement(_, None)
                | OpCode::PreIncrement(_, None)
                | OpCode::PreDecrement(_, None)
        )
    });
    effect.is_some_and(|at| {
        // A loop comes back to what is before the effect.
        let from = if cc.ops[..at]
            .iter()
            .any(|op| matches!(op, OpCode::ForLoop(_) | OpCode::WhileLoop { .. }))
        {
            0
        } else {
            at
        };
        cc.ops[from..].iter().any(
            |op| matches!(op, OpCode::GetLocal(s) | OpCode::GetLocalDeferred(s) if *s == topic),
        )
    })
}
