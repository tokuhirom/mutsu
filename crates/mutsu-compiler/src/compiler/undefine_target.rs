//! `undefine EXPR` where `EXPR` is no variable (`undefine lent()`, `undefine
//! $o.x`, #24002): the operand is bound raw, as the parameter of rakudo's
//! `undefine` is, and assigned to.

use crate::ast::{BinaryForm, Expr, Literal, ParamDef, Stmt};
use crate::token_kind::TokenKind;

/// The parameter of the generated block; no source can spell it.
const TARGET: &str = "__mutsu_undefined";

/// Empties the Array or Hash that `target`, a read of the variable `name`,
/// holds, and gives any other container its default back.
// Cost: O(s), s = size of `target` (cloned).
pub(super) fn undefine_variable(target: &Expr, name: &str) -> Expr {
    let is_a = |ty: &str| {
        Box::new(Expr::Binary {
            left: Box::new(target.clone()),
            op: TokenKind::SmartMatch,
            right: Box::new(Expr::BareWord(ty.to_string())),
            form: BinaryForm::Infix,
        })
    };
    let assign = |value: Literal| {
        Box::new(Expr::AssignExpr {
            name: name.to_string(),
            expr: Box::new(Expr::Literal(value)),
            is_bind: false,
        })
    };
    Expr::Ternary {
        cond: Box::new(Expr::Binary {
            left: is_a("Array"),
            op: TokenKind::OrOr,
            right: is_a("Hash"),
            form: BinaryForm::Infix,
        }),
        then_expr: assign(Literal::empty_slip()),
        else_expr: assign(Literal::NIL),
    }
}

/// The call of a block that undefines what `operand` answers.
// Cost: O(s), s = size of `operand` (cloned).
pub(super) fn undefine_call(operand: &Expr) -> Expr {
    let body = undefine_variable(
        &Expr::BareWord(TARGET.to_string()),
        &crate::term_names::term_key(TARGET),
    );
    let mut operand = operand.clone();
    if let Expr::Index {
        target,
        index,
        is_positional,
        ..
    } = &mut operand
    {
        // `undefine %h{*}`: the keys the hash has now.
        **index =
            crate::rakuast::compound::settled_subscript(target, (**index).clone(), *is_positional);
    }
    let mut param = ParamDef::blank(TARGET.to_string());
    param.sigilless = true;
    param.block_param = true;
    Expr::CallOn {
        target: Box::new(Expr::AnonSubParams {
            params: vec![TARGET.to_string()],
            param_defs: vec![param],
            return_type: None,
            body: vec![Stmt::Expr(body)],
            is_rw: false,
            is_raw: false,
            custom_traits: Default::default(),
            is_whatever_code: false,
            declarator: crate::ast::RoutineDeclarator::PointyBlock,
        }),
        args: vec![operand],
    }
}
