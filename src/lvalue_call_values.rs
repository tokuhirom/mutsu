//! The run-time side of [`crate::lvalue_call`]: an internal lvalue call's
//! arguments as values.

use crate::lvalue_call::{
    ASSIGN_CALLABLE, ASSIGN_METHOD, ASSIGN_NAMED_SUB, INCDEC_NAMED_SUB, INDEX_ASSIGN_METHOD,
    INDEX_ASSIGN_METHOD_POS, INDEX_DELETE_METHOD,
};
use crate::value::Value;

/// The run-time arguments of an [`ASSIGN_METHOD`] call.
#[derive(Clone, Copy, Debug)]
pub(crate) struct ValueAssignMethodArgs<'a> {
    pub(crate) invocant: &'a Value,
    pub(crate) method: &'a Value,
    pub(crate) method_args: &'a Value,
    pub(crate) value: &'a Value,
    pub(crate) target_var: Option<&'a Value>,
    pub(crate) preserve_hash_entries: Option<&'a Value>,
    pub(crate) dot_twigil: Option<&'a Value>,
}

/// The run-time arguments of an [`ASSIGN_NAMED_SUB`] or
/// [`INCDEC_NAMED_SUB`] call.
#[derive(Clone, Copy, Debug)]
pub(crate) struct ValueNamedSubArgs<'a> {
    pub(crate) routine: &'a Value,
    pub(crate) call_args: &'a Value,
    pub(crate) last: &'a Value,
    pub(crate) target_var: Option<&'a Value>,
    /// The calling frame's slot of `target_var` (`u32::MAX` when it is no
    /// local there), which the compiler appends with the name.
    pub(crate) target_slot: Option<&'a Value>,
}

/// The run-time arguments of an [`ASSIGN_CALLABLE`] call.
#[derive(Clone, Copy, Debug)]
pub(crate) struct ValueCallableArgs<'a> {
    pub(crate) callable: &'a Value,
    pub(crate) call_args: &'a Value,
    pub(crate) value: &'a Value,
}

/// The run-time arguments of an [`INDEX_ASSIGN_METHOD`] call.
#[derive(Clone, Copy, Debug)]
pub(crate) struct ValueIndexAssignMethodArgs<'a> {
    pub(crate) invocant: &'a Value,
    pub(crate) method: &'a Value,
    pub(crate) method_args: Option<&'a Value>,
    pub(crate) index: &'a Value,
    pub(crate) value: &'a Value,
    pub(crate) target_var: &'a Value,
    /// The position of `index` in the original slice, for the slice helper.
    pub(crate) index_pos: usize,
}

/// The run-time arguments of an [`INDEX_DELETE_METHOD`] call.
#[derive(Clone, Copy, Debug)]
pub(crate) struct ValueIndexDeleteMethodArgs<'a> {
    pub(crate) invocant: &'a Value,
    pub(crate) method: &'a Value,
    pub(crate) index: &'a Value,
    pub(crate) target_var: &'a Value,
}

/// A write-through call after its arguments have been evaluated by the VM.
#[derive(Clone, Copy, Debug)]
pub(crate) enum ValueLvalueCall<'a> {
    AssignMethod(ValueAssignMethodArgs<'a>),
    AssignNamedSub(ValueNamedSubArgs<'a>),
    AssignCallable(ValueCallableArgs<'a>),
    IncDecNamedSub(ValueNamedSubArgs<'a>),
    IndexAssignMethod(ValueIndexAssignMethodArgs<'a>),
    IndexDeleteMethod(ValueIndexDeleteMethodArgs<'a>),
}

/// Name the evaluated arguments of one write-through call. A malformed
/// argument count returns `None`; the runtime caller reports its own error.
// Cost: O(1).
pub(crate) fn classify_values<'a>(callee: &str, args: &'a [Value]) -> Option<ValueLvalueCall<'a>> {
    match callee {
        ASSIGN_METHOD if args.len() >= 4 => {
            Some(ValueLvalueCall::AssignMethod(ValueAssignMethodArgs {
                invocant: &args[0],
                method: &args[1],
                method_args: &args[2],
                value: &args[3],
                target_var: args.get(4),
                preserve_hash_entries: args.get(5),
                dot_twigil: args.get(6),
            }))
        }
        ASSIGN_NAMED_SUB | INCDEC_NAMED_SUB if args.len() >= 3 => {
            let named = ValueNamedSubArgs {
                routine: &args[0],
                call_args: &args[1],
                last: &args[2],
                target_var: args.get(3),
                target_slot: args.get(4),
            };
            Some(if callee == ASSIGN_NAMED_SUB {
                ValueLvalueCall::AssignNamedSub(named)
            } else {
                ValueLvalueCall::IncDecNamedSub(named)
            })
        }
        ASSIGN_CALLABLE if args.len() >= 3 => {
            Some(ValueLvalueCall::AssignCallable(ValueCallableArgs {
                callable: &args[0],
                call_args: &args[1],
                value: &args[2],
            }))
        }
        INDEX_ASSIGN_METHOD | INDEX_ASSIGN_METHOD_POS if args.len() >= 5 => {
            let index_pos = if args.len() >= 6 { 3 } else { 2 };
            Some(ValueLvalueCall::IndexAssignMethod(
                ValueIndexAssignMethodArgs {
                    invocant: &args[0],
                    method: &args[1],
                    method_args: (index_pos == 3).then_some(&args[2]),
                    index: &args[index_pos],
                    value: &args[index_pos + 1],
                    target_var: &args[index_pos + 2],
                    index_pos,
                },
            ))
        }
        INDEX_DELETE_METHOD if args.len() >= 4 => Some(ValueLvalueCall::IndexDeleteMethod(
            ValueIndexDeleteMethodArgs {
                invocant: &args[0],
                method: &args[1],
                index: &args[2],
                target_var: &args[3],
            },
        )),
        _ => None,
    }
}

#[cfg(test)]
#[path = "lvalue_call_values/value_tests.rs"]
mod value_tests;
