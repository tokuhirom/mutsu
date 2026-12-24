use super::*;

#[test]
fn parse_hash_literal_with_hash_spread_expr() {
    let (rest, expr) = expression("{year => 1984, %args}").unwrap();
    assert_eq!(rest, "");
    match expr {
        Expr::Contextualizer {
            kind: crate::ast::ContextKind::HashComposer,
            inner,
        } => assert!(matches!(*inner, Expr::ArrayLiteral(ref items) if items.len() == 2)),
        _ => panic!("expected a HashComposer contextualizer"),
    }
}

#[test]
fn parse_slip_prefix_with_parenthesized_expr() {
    let (rest, expr) = expression("|(f)").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(
        expr,
        Expr::Unary {
            op: TokenKind::Pipe,
            ..
        }
    ));
}

#[test]
fn parse_slip_prefix_with_reduction_expr() {
    let (rest, expr) = expression("|[\\+] 1..*").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(
        expr,
        Expr::Unary {
            op: TokenKind::Pipe,
            ..
        }
    ));
}

#[test]
fn parse_slip_prefix_with_topic_method_call() {
    let (rest, expr) = expression("|.value").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(
        expr,
        Expr::Unary {
            op: TokenKind::Pipe,
            expr, ..
        } if matches!(*expr, Expr::MethodCall { .. })
    ));
}

#[test]
fn parse_slip_prefix_with_upto_operator() {
    let (rest, expr) = expression("|^2").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(
        expr,
        Expr::Unary {
            op: TokenKind::Pipe,
            ..
        }
    ));
}

#[test]
fn parse_parenthesized_slip_prefix_with_method_chain() {
    let (rest, expr) = expression("(|^2).Seq").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(
        expr,
        Expr::MethodCall { name, .. } if name == crate::sym!("Seq")
    ));
}

#[test]
fn parse_take_listop_with_xx_expression_argument() {
    let (rest, expr) = expression("take (@b.shift xx 2) xx 2").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(expr, Expr::Call { name, .. } if name == crate::sym!("take")));
}

#[test]
fn parse_slip_prefix_with_quote_word_list() {
    let (rest, expr) = expression("|<a b>").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(
        expr,
        Expr::Unary {
            op: TokenKind::Pipe,
            ..
        }
    ));
}

#[test]
fn parse_hyper_prefix_slip_left_on_angle_list() {
    let (rest, expr) = expression("|<< <a x y z>").unwrap();
    assert_eq!(rest, "");
    let Expr::Ast(node) = &expr else {
        panic!("a hyper prefix node, got {expr:?}");
    };
    assert!(matches!(
        &**node,
        crate::ast::parsed::ParsedExpr::HyperPrefix(prefix) if prefix.symbol == "|"
    ));
}

#[test]
fn parse_hyper_prefix_slip_right_on_angle_list() {
    let (rest, expr) = expression("|>> <a x y z>").unwrap();
    assert_eq!(rest, "");
    // The hyper slip is the plain slip, marked for RakuAST.
    assert!(matches!(
        expr.peel_spelled(),
        Expr::Unary {
            op: TokenKind::Pipe,
            ..
        }
    ));
}

#[test]
fn parse_slip_prefix_with_space_before_french_quote_list() {
    let (rest, expr) = expression("| «echo test»").unwrap();
    assert_eq!(rest, "");
    // The quote is the word-list node: two words, not a call a user's own
    // `sub list` could capture.
    assert!(matches!(
        expr,
        Expr::Unary {
            op: TokenKind::Pipe,
            expr, ..
        } if matches!(
            *expr,
            Expr::Ast(ref node)
                if matches!(node.as_ref(), crate::ast::parsed::ParsedExpr::WordList(list) if list.items.len() == 2)
        )
    ));
}

#[test]
fn parse_slip_prefix_with_space_before_var() {
    let (rest, expr) = expression("|   @cmd").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(
        expr,
        Expr::Unary {
            op: TokenKind::Pipe,
            expr, ..
        } if matches!(*expr, Expr::ArrayVar(ref name) if name == "cmd")
    ));
}

#[test]
fn parse_prefix_boolify_codevar_method_call() {
    let (rest, expr) = expression("?&foo.cando($c)").unwrap();
    assert_eq!(rest, "");
    match expr {
        Expr::Unary {
            op: TokenKind::Question,
            expr,
            ..
        } => match *expr {
            Expr::MethodCall { target, .. } => {
                assert!(matches!(*target, Expr::CodeVar(ref name) if name == "foo"));
            }
            _ => panic!("expected method call operand"),
        },
        _ => panic!("expected prefix boolify expression"),
    }
}

#[test]
fn parse_hyper_prefix_metaop_negate() {
    let (rest, expr) = expression("-« ([1, 2], 3)").unwrap();
    assert_eq!(rest, "");
    assert!(
        matches!(
            &expr,
            Expr::Ast(node) if matches!(
                node.as_ref(),
                crate::ast::parsed::ParsedExpr::HyperPrefix(prefix) if prefix.symbol == "-"
            )
        ),
        "expected a hyper prefix node, got {expr:?}"
    );
}

#[test]
fn parse_parenthesized_sequence_with_following_smartmatch() {
    let (rest, expr) = expression("(\"a\"...* ~~ / z /)").unwrap();
    assert_eq!(rest, "");
    // The parser records the parentheses the source wrote; the smartmatch is
    // what they hold.
    assert!(matches!(expr.peel_parens(), Expr::Binary { .. }));
}

#[test]
fn parse_parenthesized_sequence_with_empty_paren_seed_and_postfix_index() {
    let (rest, expr) = expression("(() ... *)[0]").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(expr, Expr::Index { .. }));
}

#[test]
fn parse_s_metaop_infix_and() {
    let (rest, expr) = expression("1 S& 2").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(expr, Expr::Binary { .. }));
}

#[test]
fn parse_zip_meta_with_parenthesized_set_intersection() {
    let (rest, expr) = expression("1..3 Z(&) 2..4").unwrap();
    assert_eq!(rest, "");
    match expr {
        Expr::MetaOp { meta, op, .. } => {
            assert_eq!(meta, "Z");
            assert_eq!(op, "(&)");
        }
        _ => panic!("expected zip meta op"),
    }
}

#[test]
fn parse_zip_meta_with_unicode_set_intersection() {
    let (rest, expr) = expression("1..3 Z∩ 2..4").unwrap();
    assert_eq!(rest, "");
    match expr {
        Expr::MetaOp { meta, op, .. } => {
            assert_eq!(meta, "Z");
            assert_eq!(op, "∩");
        }
        _ => panic!("expected zip meta op"),
    }
}

#[test]
fn parse_unicode_set_union_infix() {
    let (rest, expr) = expression("1 ∪ 2").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(
        expr,
        Expr::Binary {
            op: TokenKind::Ident(ref op),
            ..
        } if op == "∪"
    ));
}

#[test]
fn parse_whatever_with_unicode_set_union_infix() {
    // ADR-0033 Phase 1: the parser defers WhateverCode closure construction to
    // the compiler, so a currying expression now parses to a `WhateverCurry`
    // marker wrapping the un-curried body (still literal `*` operands), not
    // the built `AnonSubParams` closure directly.
    let (rest, expr) = expression("* ∪ *").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(
        expr,
        Expr::WhateverCurry(body, ..)
            if matches!(
                body.as_ref(),
                Expr::Binary { op: TokenKind::Ident(op), left, right, .. }
                    if op == "∪" && matches!(left.as_ref(), Expr::Whatever)
                        && matches!(right.as_ref(), Expr::Whatever)
            )
    ));
}

#[test]
fn parse_zip_metaop_with_set_union_ascii() {
    let (rest, expr) = expression("1..3 Z(|) 2..4").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(
        expr,
        Expr::MetaOp { ref meta, ref op, .. } if meta == "Z" && op == "(|)"
    ));
}

#[test]
fn parse_zip_metaop_with_set_union_unicode() {
    let (rest, expr) = expression("1..3 Z∪ 2..4").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(
        expr,
        Expr::MetaOp { ref meta, ref op, .. } if meta == "Z" && op == "∪"
    ));
}

#[test]
fn parse_cross_metaop_with_bitshift_right() {
    let (rest, expr) = expression("1 X+> 2").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(
        expr,
        Expr::MetaOp { ref meta, ref op, .. } if meta == "X" && op == "+>"
    ));
}

#[test]
fn parse_grouped_sequences_as_metaop_operands() {
    let (rest, expr) = expression("(1 ... *) Z~ ('a' ... 'z')").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(
        expr,
        Expr::MetaOp { ref meta, ref op, .. } if meta == "Z" && op == "~"
    ));
}

#[test]
fn parse_bracket_infix_func_chain_with_same_operator() {
    let (rest, expr) = expression("2 [&foo] 3 [&foo] 4").unwrap();
    assert_eq!(rest, "");
    // `[&foo]` calls the `&foo` term; the chain folds left.
    let Expr::CallOn { target, args } = expr else {
        panic!("expected a call on &foo");
    };
    assert!(matches!(*target, Expr::CodeVar(ref name) if name == "foo"));
    assert!(matches!(args[0], Expr::CallOn { .. }));
}

#[test]
fn parse_reverse_metaop_on_comma_list_operator() {
    let (rest, expr) = expression("1 R, 2 R, 3 R, 4").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(expr, Expr::MetaOp { .. }));
}

#[test]
fn parse_reverse_metaop_andand() {
    let (rest, expr) = expression("$x R&& 0").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(expr, Expr::MetaOp { .. }));
}

#[test]
fn parse_reverse_metaop_oror() {
    let (rest, expr) = expression("$x R|| 1").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(expr, Expr::MetaOp { .. }));
}

#[test]
fn parse_reverse_meta_compound_assign_rhs_target() {
    let (rest, expr) = expression("10 R+= ($a ||= 42)").unwrap();
    let expr = crate::parser::test_lower::expr(expr);
    assert_eq!(rest, "");
    // `$a ||= 42` desugars to a short-circuit ternary (see
    // `short_circuit_compound_assign_expr`), so the reverse metaop distributes
    // itself into that ternary's branches rather than producing one assignment.
    // The written `10 R+= (...)` is kept as a marker over that expansion.
    assert!(matches!(
        &expr,
        Expr::CompoundAssign { op, expanded, .. }
            if op == "R+="
                && matches!(
                    expanded.as_ref(),
                    Expr::DoBlock { .. } | Expr::AssignExpr { .. } | Expr::Ternary { .. }
                )
    ));
}

#[test]
fn parse_reverse_meta_compound_assign_non_lvalue_target() {
    let (rest, expr) = expression("($a ||= 42) R+= 10").unwrap();
    let expr = crate::parser::test_lower::expr(expr);
    assert_eq!(rest, "");
    assert!(matches!(
        &expr,
        Expr::CompoundAssign { op, expanded, .. }
            if op == "R+=" && matches!(expanded.as_ref(), Expr::DoBlock { .. })
    ));
}

#[test]
fn parse_reverse_dot_concat_reports_obsolete() {
    let err = expression("3 R. \"foo\"").unwrap_err();
    assert!(err.message().contains("X::Obsolete"));
}
