//! The arguments the CHECK-time refutation pass can judge: literals, core
//! type objects and variables declared once with a core type.

use std::collections::HashMap;

use crate::ast::{CallArg, Expr, ParamDef, Stmt};
use crate::value::Value;

use super::Survey;

/// The static value of a call argument, when it is one a refutation can be
/// judged on: a literal (`Int`, `Num`, `Rat`, `Str`, `Bool`, `Nil`), a core
/// type object, a plain class of the unit, or a variable `typed_vars` gives one
/// of these types, which stands for its type object (every value it can hold is
/// of that type).
/// `None` for anything else.
// Cost: O(1).
pub(super) fn static_arg(
    arg: &Expr,
    typed_vars: &HashMap<&str, &str>,
    survey: &Survey<'_>,
) -> Option<Value> {
    let type_object = |name: &str| {
        core_type_object(name).or_else(|| {
            survey
                .is_plain_class(name)
                .then(|| Value::package(crate::symbol::Symbol::intern(name)))
        })
    };
    match arg {
        Expr::Literal(value)
            if matches!(
                value.view(),
                crate::ast::LitView::Int(_)
                    | crate::ast::LitView::BigInt(_)
                    | crate::ast::LitView::Num(_)
                    | crate::ast::LitView::Rat(..)
                    | crate::ast::LitView::Str(_)
                    | crate::ast::LitView::Bool(_)
                    | crate::ast::LitView::Nil
            ) =>
        {
            Some(crate::value::Value::from(value.clone()))
        }
        // What it interpolates is not known, but it makes a `Str`.
        Expr::StringInterpolation(_) => core_type_object("Str"),
        // A core type object (`f(Str)`); a smiley (`Int:D`) is a run-time check.
        Expr::BareWord(name) => type_object(name),
        Expr::Var(name) => typed_vars.get(name.as_str()).and_then(|ty| type_object(ty)),
        _ => None,
    }
}

/// Whether `decl` declares a class that is a kind of `Any` and nothing else.
// Cost: O(1).
pub(super) fn is_plain_class(decl: &Stmt) -> bool {
    matches!(
        decl,
        Stmt::ClassDecl {
            name,
            name_expr: None,
            parents,
            hidden_parents,
            does_parents,
            body_parents,
            repr: None,
            custom_traits,
            is_native: false,
            is_grammar: false,
            ..
        } if parents.is_empty()
            && hidden_parents.is_empty()
            && does_parents.is_empty()
            && body_parents.is_empty()
            && custom_traits.is_empty()
            && !crate::known_types::is_known_type_constraint(name.as_str())
    )
}

impl Survey<'_> {
    /// Whether `name` is a class [`is_plain_class`] holds for, declared once.
    // Cost: O(1).
    pub(super) fn is_plain_class(&self, name: &str) -> bool {
        self.plain_classes.get(name) == Some(&true) && self.decls.get(name) == Some(&1)
    }
}

/// The type object of the core type `name`, unless it is a smiley or native.
// Cost: O(1).
fn core_type_object(name: &str) -> Option<Value> {
    (!name.contains(':')
        && crate::known_types::is_known_type_constraint(name)
        && !crate::native_types::is_native_type_name(name))
    .then(|| Value::package(crate::symbol::Symbol::intern(name)))
}

/// Whether `arg` can be a static argument at all (its value or type is
/// decided once the unit's declarations are known).
// Cost: O(1).
fn static_shaped(arg: &Expr) -> bool {
    matches!(
        arg,
        Expr::Literal(_) | Expr::BareWord(_) | Expr::Var(_) | Expr::StringInterpolation(_)
    )
}

/// Whether `arg` is the line marker the parser adds to a call (not an argument).
// Cost: O(1).
fn is_callsite_marker(arg: &Expr) -> bool {
    matches!(arg, Expr::Binary { left, op: crate::token_kind::TokenKind::FatArrow, .. }
        if matches!(left.as_ref(), Expr::Literal(key)
            if matches!(key.view(), crate::ast::LitView::Str(key)
                if key == crate::parser::TEST_CALLSITE_LINE_KEY)))
}

// Cost: O(a), a = arguments.
pub(super) fn static_expr_args(args: &[Expr]) -> Option<Vec<&Expr>> {
    args.iter()
        .filter(|arg| !is_callsite_marker(arg))
        .map(|arg| static_shaped(arg).then_some(arg))
        .collect()
}

// Cost: O(a), a = arguments.
pub(super) fn static_call_args(args: &[CallArg]) -> Option<Vec<&Expr>> {
    args.iter()
        .filter_map(|arg| match arg {
            CallArg::Named { name, .. } if name == crate::parser::TEST_CALLSITE_LINE_KEY => None,
            CallArg::Positional(expr) if is_callsite_marker(expr) => None,
            CallArg::Positional(expr) => Some(static_shaped(expr).then_some(expr)),
            _ => Some(None),
        })
        .collect()
}

/// The type a scalar declaration gives its variable, when the variable is
/// one an argument can be judged by: a named `my`/`our`/`state` scalar
/// (`my Str $s`) at any depth. Its name and type; `Str:D` holds only `Str`s
/// too. A dynamic or twigilled variable, the topic and an anonymous one are
/// not.
// Cost: O(t), t = length of the name and type.
pub(super) fn typed_var_decl(stmt: &Stmt) -> Option<(&str, &str)> {
    match stmt {
        Stmt::VarDecl {
            name,
            type_constraint: Some(ty),
            anonymous: false,
            is_dynamic: false,
            ..
        } => typed_scalar(name, ty),
        _ => None,
    }
}

/// The type a scalar parameter gives its variable inside the routine or
/// block body (`sub g(Str $s)`), as [`typed_var_decl`] does for a variable:
/// a value bound to it, or assigned to it later, is of that type. A
/// sigilless parameter is a term, not a variable.
// Cost: O(t), t = length of the name and type.
pub(super) fn typed_param(param: &ParamDef) -> Option<(&str, &str)> {
    if param.sigilless || param.slurpy || param.double_slurpy {
        return None;
    }
    typed_scalar(&param.name, param.type_constraint.as_deref()?)
}

// Cost: O(t), t = length of the name and type.
fn typed_scalar<'a>(name: &'a str, ty: &'a str) -> Option<(&'a str, &'a str)> {
    let plain = name != "_"
        && name
            .chars()
            .next()
            .is_some_and(|c| c.is_alphabetic() || c == '_');
    plain.then(|| (name, ty.strip_suffix(":D").unwrap_or(ty)))
}

/// The typed scalars the survey found ([`typed_var_decl`], [`typed_param`]),
/// by name, when the name is declared nowhere else in the unit: every use of
/// it then reads that variable, whose values are all of its type. A parameter
/// typed by a `subset` of the unit is of the type the subset is made of; a
/// variable typed by one is left to the run-time check, as in rakudo.
// Cost: O(v * d), v = typed declarations, d = subsets under one type.
pub(super) fn typed_vars<'ast>(survey: &Survey<'ast>) -> HashMap<&'ast str, &'ast str> {
    survey
        .typed
        .iter()
        .filter(|(name, _)| survey.var_decls.get(*name) == Some(&1))
        .map(|&(name, ty)| match survey.typed_params.contains(name) {
            true => (name, survey.nominal_type(ty)),
            false => (name, ty),
        })
        .collect()
}
