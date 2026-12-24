//! The write-through calls the front ends lower an assignment to (ADR-17198).
//!
//! A write through a method call, a named routine or a callable is carried as
//! [`Expr::LvalueCall`]. The compiler maps its typed form to the existing
//! bytecode call; the VM and runtime builtins use these names as entry points.
//! The names are defined once here (`make check-frontend-debt` counts a quoted
//! spelling outside this file).
//!
//! The argument layouts, which the consumers rely on:
//!
//! | callee | arguments |
//! | --- | --- |
//! | [`ASSIGN_METHOD`] | invocant, method name, method arguments, value, target variable or Nil, preserve-hash-entries flag, dot-twigil flag (the last three optional) |
//! | [`ASSIGN_NAMED_SUB`] | routine name, call arguments, value, first argument's variable name, its slot in the calling frame (the last two optional) |
//! | [`ASSIGN_CALLABLE`] | callable, call arguments, value, is-a-call flag (optional, see [`assign_call_on`]) |
//! | [`INCDEC_NAMED_SUB`] | routine name, call arguments, increment kind |
//! | [`INDEX_ASSIGN_METHOD`] | invocant, method name, method arguments, index, value |
//! | [`INDEX_ASSIGN_METHOD_POS`] | the same |
//! | [`INDEX_DELETE_METHOD`] | invocant, method name, method arguments, index |

/// `$obj.attr = $v`, `$obj.method(...) = $v`: the invocant's rw method is
/// called and its container written.
pub const ASSIGN_METHOD: &str = "__mutsu_assign_method_lvalue";
/// `f(...) = $v`: the rw routine `f` returns the container written.
pub const ASSIGN_NAMED_SUB: &str = "__mutsu_assign_named_sub_lvalue";
/// `$code(...) = $v`, `(...) = ...` over a literal list of lvalues, a `my`
/// declaration assigned to.
pub const ASSIGN_CALLABLE: &str = "__mutsu_assign_callable_lvalue";
/// `f(...)++` and `--f(...)`.
pub const INCDEC_NAMED_SUB: &str = "__mutsu_incdec_named_sub_lvalue";
/// `$obj.method(...)[$i] = $v`.
pub const INDEX_ASSIGN_METHOD: &str = "__mutsu_index_assign_method_lvalue";
/// [`INDEX_ASSIGN_METHOD`] written with `[ ]` and an index that is no integer
/// literal: the index is converted to the `Int` it names first.
pub const INDEX_ASSIGN_METHOD_POS: &str = "__mutsu_index_assign_method_pos_lvalue";
/// `$obj.method(...)[$i]:delete`.
pub const INDEX_DELETE_METHOD: &str = "__mutsu_index_delete_method_lvalue";
/// The assigned value's position in an [`ASSIGN_METHOD`] call. The VM uses
/// this to align its parallel compile-time source-name vector with the value.
pub const ASSIGN_METHOD_VALUE_ARG_INDEX: usize = 3;

use crate::ast::Expr;

/// The write-through operation carried by an internal expression.
#[derive(Clone, Copy, Debug, Hash, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub enum LvalueCallForm {
    AssignMethod,
    AssignNamedSub,
    AssignCallable,
    IncDecNamedSub,
    IndexAssignMethod,
    IndexDeleteMethod,
    IndexAssignMethodPos,
}

impl LvalueCallForm {
    pub fn name(self) -> &'static str {
        match self {
            Self::AssignMethod => ASSIGN_METHOD,
            Self::AssignNamedSub => ASSIGN_NAMED_SUB,
            Self::AssignCallable => ASSIGN_CALLABLE,
            Self::IncDecNamedSub => INCDEC_NAMED_SUB,
            Self::IndexAssignMethod => INDEX_ASSIGN_METHOD,
            Self::IndexDeleteMethod => INDEX_DELETE_METHOD,
            Self::IndexAssignMethodPos => INDEX_ASSIGN_METHOD_POS,
        }
    }
}

/// The optional trailing arguments of an [`ASSIGN_METHOD`] call (ADR-17198).
#[derive(Clone, Debug, Default)]
pub struct AssignMethodHints {
    /// The caller variable the result is written back to (`$x.attr = 1` over
    /// `my $x`), or `None` when the invocant is no variable (an element, a
    /// call result).
    pub target_var: Option<String>,
    /// `%h{...}.method = ...`: keep the hash entries the call returns.
    pub preserve_hash_entries: bool,
    /// The `$.attr = value` spelling: the accessor is checked for being
    /// writable before it is assigned through.
    pub dot_twigil: bool,
}

fn call(form: LvalueCallForm, args: Vec<Expr>) -> Expr {
    Expr::LvalueCall { form, args }
}

/// An [`ASSIGN_METHOD`] call. The layout is `invocant, method, [method
/// arguments], value, target variable (or Nil)`, then the preserve-hash-entries
/// flag (`True`, or `Nil` when only the twigil flag follows), then the
/// dot-twigil flag; a trailing argument that is not set is not emitted.
// Cost: O(n), n = size of the arguments.
pub fn assign_method(
    invocant: Expr,
    method: Expr,
    method_args: Vec<Expr>,
    value: Expr,
    hints: AssignMethodHints,
) -> Expr {
    let mut args = vec![invocant, method, Expr::ArrayLiteral(method_args), value];
    args.push(match hints.target_var {
        Some(name) => Expr::Literal(crate::ast::Literal::str(name)),
        None => Expr::Literal(crate::ast::Literal::NIL),
    });
    if hints.preserve_hash_entries || hints.dot_twigil {
        args.push(Expr::Literal(if hints.preserve_hash_entries {
            crate::ast::Literal::TRUE
        } else {
            crate::ast::Literal::NIL
        }));
    }
    if hints.dot_twigil {
        args.push(Expr::Literal(crate::ast::Literal::TRUE));
    }
    call(LvalueCallForm::AssignMethod, args)
}

/// An [`ASSIGN_NAMED_SUB`] call: `routine(call arguments) = value`.
// Cost: O(n), n = size of the arguments.
pub fn assign_named_sub(routine: String, call_args: Vec<Expr>, value: Expr) -> Expr {
    call(
        LvalueCallForm::AssignNamedSub,
        vec![
            Expr::Literal(crate::ast::Literal::str(routine)),
            Expr::ArrayLiteral(call_args),
            value,
        ],
    )
}

/// An [`ASSIGN_CALLABLE`] call: `callable(call arguments) = value`.
// Cost: O(n), n = size of the arguments.
pub fn assign_callable(callable: Expr, call_args: Vec<Expr>, value: Expr) -> Expr {
    call(
        LvalueCallForm::AssignCallable,
        vec![callable, Expr::ArrayLiteral(call_args), value],
    )
}

/// An [`ASSIGN_CALLABLE`] call written as a call, `callable(call arguments) =
/// value`, marked with a fourth `True` argument. With no call arguments its
/// layout would otherwise be the one an expression assignment
/// (`(1 + $x) = 3`, a parenthesized lvalue list) lowers to, so the compiler
/// could not tell `$obj() = v` (call `CALL-ME`, write what it returns) from a
/// write to the value itself (#21349).
// Cost: O(n), n = size of the arguments.
pub fn assign_call_on(callable: Expr, call_args: Vec<Expr>, value: Expr) -> Expr {
    call(
        LvalueCallForm::AssignCallable,
        vec![
            callable,
            Expr::ArrayLiteral(call_args),
            value,
            Expr::Literal(crate::ast::Literal::TRUE),
        ],
    )
}

/// An [`INCDEC_NAMED_SUB`] call: `routine(call arguments)` incremented or
/// decremented in place; `op_label` is the operator (`postfix:<++>`, ...).
// Cost: O(n), n = size of the arguments.
pub fn incdec_named_sub(routine: String, call_args: Vec<Expr>, op_label: &str) -> Expr {
    call(
        LvalueCallForm::IncDecNamedSub,
        vec![
            Expr::Literal(crate::ast::Literal::str(routine)),
            Expr::ArrayLiteral(call_args),
            Expr::Literal(crate::ast::Literal::str_from(op_label)),
        ],
    )
}

/// An [`INDEX_ASSIGN_METHOD`] call: `invocant.method(args)[index] = value`,
/// written back to the caller variable `writeback`. The method arguments are
/// one bracket-array argument, left out when there are none.
/// `is_positional` tells whether the subscript was written with `[ ]`.
// Cost: O(n), n = size of the arguments.
pub fn index_assign_method(
    invocant: Expr,
    method: &str,
    method_args: &[Expr],
    index: Expr,
    is_positional: bool,
    value: Expr,
    writeback: String,
) -> Expr {
    let names_int = matches!(&index, Expr::Literal(lit) if lit.as_int().is_some());
    let form = if is_positional && !names_int {
        LvalueCallForm::IndexAssignMethodPos
    } else {
        LvalueCallForm::IndexAssignMethod
    };
    let mut args = vec![
        invocant,
        Expr::Literal(crate::ast::Literal::str(method.to_string())),
    ];
    if !method_args.is_empty() {
        args.push(Expr::BracketArray(method_args.to_vec(), false));
    }
    args.extend([
        index,
        value,
        Expr::Literal(crate::ast::Literal::str(writeback)),
    ]);
    call(form, args)
}

/// An [`INDEX_DELETE_METHOD`] call: `invocant.method[index]:delete`, written
/// back to the caller variable `writeback`.
// Cost: O(n), n = size of the arguments.
pub fn index_delete_method(invocant: Expr, method: &str, index: Expr, writeback: String) -> Expr {
    call(
        LvalueCallForm::IndexDeleteMethod,
        vec![
            invocant,
            Expr::Literal(crate::ast::Literal::str(method.to_string())),
            index,
            Expr::Literal(crate::ast::Literal::str(writeback)),
        ],
    )
}

/// The arguments of an [`ASSIGN_METHOD`] call, named (ADR-17198 step 2b).
#[derive(Clone, Copy, Debug)]
pub struct AssignMethodArgs<'a> {
    pub invocant: &'a Expr,
    pub method: &'a Expr,
    /// The bracketed array of method arguments.
    pub method_args: &'a Expr,
    pub value: &'a Expr,
}

/// The arguments of an [`ASSIGN_NAMED_SUB`] or [`INCDEC_NAMED_SUB`] call.
#[derive(Clone, Copy, Debug)]
pub struct NamedSubArgs<'a> {
    pub routine: &'a Expr,
    /// The bracketed array of call arguments.
    pub call_args: &'a Expr,
    /// The assigned value, or the operator label of an increment/decrement.
    pub last: &'a Expr,
    /// A fourth argument a later compile step appended (the caller variable of
    /// a `substr-rw`-style first argument).
    pub target_var: Option<&'a Expr>,
}

/// The arguments of an [`ASSIGN_CALLABLE`] call.
#[derive(Clone, Copy, Debug)]
pub struct CallableArgs<'a> {
    pub callable: &'a Expr,
    pub value: &'a Expr,
    /// Written as a call ([`assign_call_on`]), even with no call arguments.
    pub is_call: bool,
}

/// A write-through call, classified by its callee with its arguments named.
#[derive(Clone, Copy, Debug)]
pub enum LvalueCall<'a> {
    AssignMethod(AssignMethodArgs<'a>),
    AssignNamedSub(NamedSubArgs<'a>),
    AssignCallable(CallableArgs<'a>),
    IncDecNamedSub(NamedSubArgs<'a>),
}

/// Read the call `callee(args)` as a write-through call, `None` when the callee
/// is no such name or the argument count does not match the layout in the module
/// docs (the index forms use `classify_values` after evaluation).
// Cost: O(1).
pub fn classify<'a>(callee: &str, args: &'a [Expr]) -> Option<LvalueCall<'a>> {
    match callee {
        ASSIGN_METHOD if args.len() >= 4 => Some(LvalueCall::AssignMethod(AssignMethodArgs {
            invocant: &args[0],
            method: &args[1],
            method_args: &args[2],
            value: &args[3],
        })),
        ASSIGN_NAMED_SUB | INCDEC_NAMED_SUB if args.len() >= 3 => {
            let named = NamedSubArgs {
                routine: &args[0],
                call_args: &args[1],
                last: &args[2],
                target_var: args.get(3),
            };
            Some(if callee == ASSIGN_NAMED_SUB {
                LvalueCall::AssignNamedSub(named)
            } else {
                LvalueCall::IncDecNamedSub(named)
            })
        }
        ASSIGN_CALLABLE if args.len() == 3 || args.len() == 4 => {
            Some(LvalueCall::AssignCallable(CallableArgs {
                callable: &args[0],
                value: &args[2],
                is_call: args.len() == 4,
            }))
        }
        _ => None,
    }
}

/// Position of the caller variable used by a method writeback, if any.
// Cost: O(1).
pub fn writeback_arg_index(callee: &str, argc: usize) -> Option<usize> {
    match callee {
        ASSIGN_METHOD => Some(4),
        INDEX_ASSIGN_METHOD | INDEX_ASSIGN_METHOD_POS => Some(if argc >= 6 { 5 } else { 4 }),
        INDEX_DELETE_METHOD => Some(3),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const ALL: [&str; 7] = [
        ASSIGN_METHOD,
        ASSIGN_NAMED_SUB,
        ASSIGN_CALLABLE,
        INCDEC_NAMED_SUB,
        INDEX_ASSIGN_METHOD,
        INDEX_DELETE_METHOD,
        INDEX_ASSIGN_METHOD_POS,
    ];

    #[test]
    fn the_spellings_are_distinct_reserved_names() {
        for (i, a) in ALL.iter().enumerate() {
            assert!(a.starts_with("__mutsu_") && a.ends_with("_lvalue"), "{a}");
            for b in &ALL[i + 1..] {
                assert_ne!(a, b);
            }
        }
    }

    #[test]
    fn the_reader_names_the_arguments_each_constructor_wrote() {
        let lit = |text: &str| Expr::Literal(crate::ast::Literal::str(text.to_string()));
        let Expr::LvalueCall { form, args } = assign_method(
            lit("inv"),
            lit("meth"),
            vec![lit("a")],
            lit("val"),
            AssignMethodHints {
                target_var: Some("x".to_string()),
                ..Default::default()
            },
        ) else {
            panic!("a call");
        };
        let Some(LvalueCall::AssignMethod(view)) = classify(form.name(), &args) else {
            panic!("an assign-method call");
        };
        assert!(matches!(view.invocant, Expr::Literal(v) if v.as_str() == Some("inv")));
        assert!(matches!(view.method, Expr::Literal(v) if v.as_str() == Some("meth")));
        assert!(matches!(view.method_args, Expr::ArrayLiteral(items) if items.len() == 1));
        assert!(matches!(view.value, Expr::Literal(v) if v.as_str() == Some("val")));

        let Expr::LvalueCall { form, args } =
            assign_named_sub("f".to_string(), vec![lit("a")], lit("v"))
        else {
            panic!("a call");
        };
        let Some(LvalueCall::AssignNamedSub(view)) = classify(form.name(), &args) else {
            panic!("an assign-named-sub call");
        };
        assert!(matches!(view.routine, Expr::Literal(v) if v.as_str() == Some("f")));
        assert!(view.target_var.is_none());

        assert!(
            classify(ASSIGN_CALLABLE, &args[..2]).is_none(),
            "arity is checked"
        );
        assert!(classify("unrelated", &args).is_none());
    }

    #[test]
    fn the_runtime_dispatches_the_three_assign_forms() {
        // The builtin table and the producers meet on these exact strings.
        assert_eq!(ASSIGN_METHOD, "__mutsu_assign_method_lvalue");
        assert_eq!(ASSIGN_NAMED_SUB, "__mutsu_assign_named_sub_lvalue");
        assert_eq!(ASSIGN_CALLABLE, "__mutsu_assign_callable_lvalue");
    }

    #[test]
    fn constructors_preserve_typed_form_in_serialized_expr() {
        let lit = || Expr::Literal(crate::ast::Literal::NIL);
        let forms = [
            assign_method(lit(), lit(), vec![], lit(), AssignMethodHints::default()),
            assign_named_sub("f".into(), vec![], lit()),
            assign_callable(lit(), vec![], lit()),
            incdec_named_sub("f".into(), vec![], "postfix:<++>"),
            index_assign_method(lit(), "m", &[], lit(), false, lit(), "x".into()),
            index_delete_method(lit(), "m", lit(), "x".into()),
        ];
        let expected = [
            LvalueCallForm::AssignMethod,
            LvalueCallForm::AssignNamedSub,
            LvalueCallForm::AssignCallable,
            LvalueCallForm::IncDecNamedSub,
            LvalueCallForm::IndexAssignMethod,
            LvalueCallForm::IndexDeleteMethod,
        ];
        for (expr, expected_form) in forms.iter().zip(expected) {
            assert!(matches!(expr, Expr::LvalueCall { form, .. } if *form == expected_form));
            let encoded = serde_json::to_value(expr).expect("serialize expression");
            assert!(encoded.get("LvalueCall").is_some());
        }
    }
}
