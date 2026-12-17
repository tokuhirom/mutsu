//! The compiler's constant folds, which reach the runtime's operators
//! through `compile_hooks` (ADR-22524), so they are tested with the runtime.

use crate::ast::Expr;
use crate::compiler::Compiler;
use crate::compiler::const_fold::fold_values;
use crate::token_kind::TokenKind;
use crate::value::{Value, ValueView};

fn int(n: i64) -> Expr {
    Expr::Literal(crate::ast::Literal::int(n))
}

fn bin(l: Expr, op: TokenKind, r: Expr) -> Expr {
    Expr::Binary {
        left: Box::new(l),
        op,
        right: Box::new(r),
        form: Default::default(),
    }
}

#[test]
fn folds_nested_int_arithmetic() {
    crate::runtime::install_value_layer_compiler();
    // 60 * 60 * 24
    let expr = bin(
        bin(int(60), TokenKind::Star, int(60)),
        TokenKind::Star,
        int(24),
    );
    let folded = Compiler::new().const_operand(&expr).expect("folds");
    assert_eq!(folded.as_int(), Some(86400));
}

#[test]
fn folds_unary_minus() {
    crate::runtime::install_value_layer_compiler();
    let expr = Expr::Unary {
        op: TokenKind::Minus,
        expr: Box::new(int(7)),
        word: false,
    };
    assert_eq!(
        Compiler::new().const_operand(&expr).unwrap().as_int(),
        Some(-7)
    );
}

#[test]
fn int_division_folds_to_rat() {
    crate::runtime::install_value_layer_compiler();
    let folded = fold_values(&TokenKind::Slash, Value::int(1), Value::int(3)).expect("folds");
    // 1/3 is a Rat in raku, not a Num.
    assert!(matches!(folded.view(), ValueView::Rat(1, 3)));
}

#[test]
fn division_by_zero_folds_to_the_rat_the_vm_would_build() {
    crate::runtime::install_value_layer_compiler();
    // `1/0` is a Rat in raku — it only fails when the value is *used*. The
    // fold calls the same `arith_div` the VM calls, so it produces that same
    // Rat rather than raising at compile time. An operator that does return
    // an error (`Err`) is left unfolded, and the VM raises it at runtime.
    let folded = fold_values(&TokenKind::Slash, Value::int(1), Value::int(0)).expect("folds");
    assert!(matches!(folded.view(), ValueView::Rat(1, 0)));
}

#[test]
fn string_operands_do_not_fold_arithmetic() {
    crate::runtime::install_value_layer_compiler();
    // `"3" + 4` must keep the VM's string→numeric coercion path.
    assert!(fold_values(&TokenKind::Plus, Value::str("3".to_string()), Value::int(4)).is_none());
}

#[test]
fn concat_folds() {
    crate::runtime::install_value_layer_compiler();
    let folded = fold_values(
        &TokenKind::Tilde,
        Value::str("a".to_string()),
        Value::int(1),
    )
    .expect("folds");
    assert_eq!(folded.as_str(), Some("a1"));
}

#[test]
fn concat_with_zero_denominator_rat_does_not_fold() {
    crate::runtime::install_value_layer_compiler();
    let rat = crate::builtins::arith_div(Value::int(1), Value::int(0)).expect("1/0 is a Rat");
    assert!(
        fold_values(&TokenKind::Tilde, Value::str("a".to_string()), rat).is_none(),
        "`\"a\" ~ 1/0` must die at run time, not fold to `aInf`"
    );
}

#[test]
fn nan_comparisons_fold_as_unordered() {
    crate::runtime::install_value_layer_compiler();
    let nan = Value::num(f64::NAN);
    // Every comparison against NaN is False — except `!=`, which is True.
    for (op, expected) in [
        (TokenKind::EqEq, false),
        (TokenKind::Lt, false),
        (TokenKind::Gte, false),
        (TokenKind::BangEq, true),
    ] {
        let folded = fold_values(&op, nan.clone(), nan.clone()).expect("folds");
        assert_eq!(folded.truthy(), expected, "NaN {op:?} NaN");
    }
}

#[test]
fn variables_do_not_fold() {
    crate::runtime::install_value_layer_compiler();
    let expr = bin(Expr::Var("x".to_string()), TokenKind::Plus, int(1));
    assert!(Compiler::new().const_operand(&expr).is_none());
}
