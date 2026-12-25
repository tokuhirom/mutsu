use super::*;

#[test]
fn parse_custom_postfix_operator_call() {
    // Spellings are built only where a parse is read as RakuAST.
    let _keep = crate::ast::spelled::KeepSpellings::enter(true);
    crate::parser::stmt::simple::register_user_sub("postfix:<!>");
    let (rest, expr) = expression("$base!").unwrap();
    assert_eq!(rest, "");
    // The operator form is spelled so RakuAST keeps the `ApplyPostfix`.
    let Expr::Spelled(spelled) = expr else {
        panic!("expected a spelled postfix operator call");
    };
    assert!(matches!(
        spelled.spelling,
        crate::ast::spelled::Spelling::UserPostfixOperator
    ));
    match spelled.expr {
        Expr::Call { name, args, .. } => {
            assert_eq!(name, crate::sym!("postfix:<!>"));
            assert_eq!(args.len(), 1);
            assert!(matches!(args[0], Expr::Var(ref n) if n.as_str() == "base"));
        }
        _ => panic!("expected postfix operator call"),
    }
}

#[test]
fn parse_unicode_custom_postfix_operator_call() {
    // Spellings are built only where a parse is read as RakuAST.
    let _keep = crate::ast::spelled::KeepSpellings::enter(true);
    crate::parser::stmt::simple::register_user_sub("postfix:<§>");
    let (rest, expr) = expression("3§").unwrap();
    assert_eq!(rest, "");
    // The operator form is spelled so RakuAST keeps the `ApplyPostfix`.
    let Expr::Spelled(spelled) = expr else {
        panic!("expected a spelled postfix operator call");
    };
    assert!(matches!(
        spelled.spelling,
        crate::ast::spelled::Spelling::UserPostfixOperator
    ));
    match spelled.expr {
        Expr::Call { name, args, .. } => {
            assert_eq!(name, crate::sym!("postfix:<§>"));
            assert_eq!(args.len(), 1);
            assert!(
                matches!(&args[0], Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Int(3)))
            );
        }
        _ => panic!("expected unicode postfix operator call"),
    }
}

#[test]
fn parse_dot_custom_postfix_operator_call() {
    crate::parser::stmt::simple::register_user_sub("postfix:<!>");
    let (rest, expr) = expression("5.!").unwrap();
    assert_eq!(rest, "");
    match expr {
        Expr::Call { name, args, .. } => {
            assert_eq!(name, crate::sym!("postfix:<!>"));
            assert_eq!(args.len(), 1);
            assert!(
                matches!(&args[0], Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Int(5)))
            );
        }
        _ => panic!("expected dot-postfix operator call"),
    }
}

#[test]
fn parse_dot_postfix_increment() {
    let (rest, expr) = expression("$x.++").unwrap();
    assert_eq!(rest, "");
    match expr {
        Expr::PostfixOp {
            op: TokenKind::PlusPlus,
            expr,
        } => {
            assert!(matches!(*expr, Expr::Var(ref n) if n.as_str() == "x"));
        }
        _ => panic!("expected dot-postfix increment"),
    }
}

#[test]
fn parse_dot_hyper_postfix_increment() {
    let (rest, expr) = expression("$x.>>++").unwrap();
    assert_eq!(rest, "");
    match expr {
        Expr::HyperMethodCall {
            target, name, args, ..
        } => {
            assert!(matches!(*target, Expr::Var(ref n) if n.as_str() == "x"));
            assert_eq!(name, crate::sym!("postfix:<++>"));
            assert!(args.is_empty());
        }
        _ => panic!("expected hyper postfix increment"),
    }
}

#[test]
fn parse_hyper_index_without_dot() {
    let (rest, expr) = expression("%h{*}»[1]").unwrap();
    assert_eq!(rest, "");
    match expr {
        Expr::HyperMethodCall {
            target, name, args, ..
        } => {
            assert_eq!(name, crate::sym!("postcircumfix:<[ ]>"));
            assert_eq!(args.len(), 1);
            assert!(matches!(*target, Expr::Index { .. }));
        }
        _ => panic!("expected hyper index call"),
    }
}

#[test]
fn parse_hyper_index_with_dot() {
    let (rest, expr) = expression("%h{*}».[1]").unwrap();
    assert_eq!(rest, "");
    match expr {
        Expr::HyperMethodCall {
            target, name, args, ..
        } => {
            assert_eq!(name, crate::sym!("postcircumfix:<[ ]>"));
            assert_eq!(args.len(), 1);
            assert!(matches!(*target, Expr::Index { .. }));
        }
        _ => panic!("expected hyper dot-index call"),
    }
}

#[test]
fn parse_topic_multidimensional_index() {
    let parsed = crate::parser::parse_program("given $set { .[2; .[0; 7]] = 'replacement' }");
    assert!(parsed.is_ok(), "expected program to parse");
    let (program, error) = match parsed {
        Ok(parsed) => parsed,
        Err(_) => return,
    };
    assert_eq!(error, None);
    let given_body = program
        .iter()
        .find(|stmt| matches!(stmt, crate::ast::Stmt::Given { .. }))
        .and_then(|stmt| match stmt {
            crate::ast::Stmt::Given { body, .. } => Some(body),
            _ => None,
        });
    assert!(given_body.is_some(), "expected given statement");
    let dimensions = given_body.and_then(|body| {
        body.iter().find_map(|stmt| {
            if let crate::ast::Stmt::Expr(Expr::MultiDimIndexAssign { dimensions, .. }) = stmt {
                Some(dimensions)
            } else {
                None
            }
        })
    });
    assert!(
        dimensions.is_some(),
        "expected multidimensional topic index assignment"
    );
    if let Some(dimensions) = dimensions {
        assert_eq!(dimensions.len(), 2);
        assert!(matches!(dimensions[1], Expr::MultiDimIndex { .. }));
    }
}

#[test]
fn parse_dot_ampersand_block_call() {
    let (rest, expr) = expression("$m.&{ 3 }").unwrap();
    assert_eq!(rest, "");
    match expr {
        Expr::DynamicMethodCall {
            target,
            name_expr,
            args,
            ..
        } => {
            assert!(matches!(*target, Expr::Var(ref n) if n.as_str() == "m"));
            assert!(matches!(*name_expr, Expr::AnonSub { .. }));
            assert!(args.is_empty());
        }
        _ => panic!("expected dynamic method call"),
    }
}

#[test]
fn parse_hyper_dot_ampersand_block_call() {
    let (rest, expr) = expression("$m>>.&{ 3 }").unwrap();
    assert_eq!(rest, "");
    match expr {
        Expr::HyperMethodCallDynamic {
            target,
            name_expr,
            args,
            ..
        } => {
            assert!(matches!(*target, Expr::Var(ref n) if n.as_str() == "m"));
            assert!(matches!(*name_expr, Expr::AnonSub { .. }));
            assert!(args.is_empty());
        }
        _ => panic!("expected hyper dynamic method call"),
    }
}

#[test]
fn parse_hyper_dot_block_self_reference() {
    let (rest, expr) = expression("$m».&?BLOCK").unwrap();
    assert_eq!(rest, "");
    match expr {
        Expr::HyperMethodCallDynamic {
            target,
            name_expr,
            args,
            ..
        } => {
            assert!(matches!(*target, Expr::Var(ref n) if n.as_str() == "m"));
            assert!(matches!(*name_expr, Expr::CodeVar(ref n) if n == "?BLOCK"));
            assert!(args.is_empty());
        }
        _ => panic!("expected hyper dynamic block call"),
    }
}

#[test]
fn parse_hyper_method_with_unspace_after_operator() {
    let (rest, expr) = expression("$m»\\\n.foo").unwrap();
    assert_eq!(rest, "");
    match expr {
        Expr::HyperMethodCall { target, name, .. } => {
            assert!(matches!(*target, Expr::Var(ref n) if n.as_str() == "m"));
            assert_eq!(name, crate::sym!("foo"));
        }
        _ => panic!("expected hyper method call"),
    }
}

#[test]
fn parse_array_slice_assignment_with_comma_rhs() {
    let (rest, expr) = expression("@a[0,1] = 10,20").unwrap();
    let expr = crate::parser::test_lower::expr(expr);
    assert_eq!(rest, "");
    match expr {
        Expr::IndexAssign { value, .. } => match *value {
            Expr::ArrayLiteral(items) => {
                assert_eq!(items.len(), 2);
                assert!(
                    matches!(&items[0], Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Int(10)))
                );
                assert!(
                    matches!(&items[1], Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Int(20)))
                );
            }
            other => panic!("expected ArrayLiteral RHS, got {other:?}"),
        },
        _ => panic!("expected IndexAssign expression"),
    }
}

#[test]
fn parse_hash_slice_assignment_with_comma_rhs() {
    let (rest, expr) = expression("%h{1,2} = \"one\", \"two\"").unwrap();
    let expr = crate::parser::test_lower::expr(expr);
    assert_eq!(rest, "");
    match expr {
        Expr::IndexAssign { value, .. } => match *value {
            Expr::ArrayLiteral(items) => {
                assert_eq!(items.len(), 2);
                assert!(
                    matches!(&items[0], Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Str(s) if s == "one"))
                );
                assert!(
                    matches!(&items[1], Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Str(s) if s == "two"))
                );
            }
            other => panic!("expected ArrayLiteral RHS, got {other:?}"),
        },
        _ => panic!("expected IndexAssign expression"),
    }
}

#[test]
fn parse_dot_postfix_decrement() {
    let (rest, expr) = expression("$x.--").unwrap();
    assert_eq!(rest, "");
    match expr {
        Expr::PostfixOp {
            op: TokenKind::MinusMinus,
            expr,
        } => {
            assert!(matches!(*expr, Expr::Var(ref n) if n.as_str() == "x"));
        }
        _ => panic!("expected dot-postfix decrement"),
    }
}

#[test]
fn parse_dot_method_name_then_postfix_decrement() {
    let (rest, expr) = expression("$obj.b--").unwrap();
    assert_eq!(rest, "");
    match expr {
        Expr::PostfixOp {
            op: TokenKind::MinusMinus,
            expr,
        } => match *expr {
            Expr::MethodCall { name, .. } => assert_eq!(name.resolve(), "b"),
            _ => panic!("expected MethodCall inside postfix decrement"),
        },
        _ => panic!("expected postfix decrement on method call"),
    }
}

#[test]
fn parse_ascii_minus_on_angle_complex_literal() {
    let (rest, expr) = expression("-<42+2i>").unwrap();
    assert_eq!(rest, "");
    match expr {
        Expr::Unary {
            op: TokenKind::Minus,
            expr,
            ..
        } => {
            // Single-element <42+2i> produces plain Complex (not ComplexStr allomorph)
            assert!(
                matches!(&*expr, Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Complex(42.0, 2.0)))
            );
        }
        _ => panic!("expected unary minus expression"),
    }
}

#[test]
fn parse_is_deeply_with_unicode_and_ascii_minus_complex_literals() {
    let (rest, expr) = expression("is-deeply −<42+2i>, -<42+2i>").unwrap();
    assert_eq!(rest, "");
    match expr {
        Expr::Call { name, args, .. } => {
            assert_eq!(name, crate::sym!("is-deeply"));
            assert!(args.len() >= 2);
            assert!(matches!(
                args[0],
                Expr::Unary {
                    op: TokenKind::Minus,
                    ..
                }
            ));
            assert!(matches!(
                args[1],
                Expr::Unary {
                    op: TokenKind::Minus,
                    ..
                }
            ));
        }
        _ => panic!("expected is-deeply call"),
    }
}

#[test]
fn parse_expr_listop_with_topic_method_first_arg() {
    let (rest, expr) = expression("is-deeply .bool-only, True, 'ok'").unwrap();
    assert_eq!(rest, "");
    match expr {
        Expr::Call { name, args, .. } => {
            assert_eq!(name, crate::sym!("is-deeply"));
            assert!(args.len() >= 3);
            assert!(matches!(args[0], Expr::MethodCall { .. }));
        }
        _ => panic!("expected is-deeply call"),
    }
}

#[test]
fn parse_unary_plus_on_topic_method_call() {
    let (rest, expr) = expression("+.lines").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(
        expr,
        Expr::Unary {
            op: TokenKind::Plus,
            ..
        }
    ));
}

#[test]
fn parse_x_with_bare_whatever_rhs_as_whatevercode() {
    let (rest, expr) = expression("'a' x *").unwrap();
    assert_eq!(rest, "");
    assert!(
        matches!(
            &expr,
            Expr::WhateverCurry(inner, _) if matches!(
                inner.as_ref(),
                Expr::Binary { op: TokenKind::Ident(name), .. } if name == "x"
            )
        ),
        "{expr:?}"
    );
}

#[test]
fn parse_xx_with_bare_whatever_rhs_without_whatevercode_wrap() {
    let (rest, expr) = expression("42 xx *").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(
        expr,
        Expr::Binary {
            op: TokenKind::Ident(ref name),
            ..
        } if name == "xx"
    ));
}

#[test]
fn parse_xx_with_bare_whatever_and_postfix_index_without_wrap() {
    let (rest, expr) = expression("((2,4,6) xx *)[^2]").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(expr, Expr::Index { .. }));
}

#[test]
fn parse_ternary_with_expr_listop_branches() {
    let (rest, expr) =
        expression(".can('bool-only') ?? is-deeply .bool-only, True, 'ok' !! skip 'x'").unwrap();
    assert_eq!(rest, "");
    match expr {
        Expr::Ternary {
            then_expr,
            else_expr,
            ..
        } => {
            assert!(matches!(*then_expr, Expr::Call { .. }));
            assert!(matches!(*else_expr, Expr::Call { .. }));
        }
        _ => panic!("expected ternary expression"),
    }
}

#[test]
fn parse_ampersand_sigiled_callable_invocation() {
    let (rest, expr) = expression("&$x()").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(
        expr,
        Expr::CallOn { target, args } if args.is_empty() && matches!(*target, Expr::Var(ref n) if n.as_str() == "x")
    ));
}

#[test]
fn parse_ampersand_infix_operator_reference_double_angles() {
    let (rest, expr) = expression("&infix:<<(<=)>>").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(expr, Expr::CodeVar(ref name) if name == "infix:<(<=)>"));
}

#[test]
fn parse_ampersand_infix_operator_reference_unicode_symbol() {
    let (rest, expr) = expression("&infix:<⊆>").unwrap();
    assert_eq!(rest, "");
    assert!(matches!(expr, Expr::CodeVar(ref name) if name == "infix:<⊆>"));
}

#[test]
fn an_undeclared_postfix_is_not_one() {
    crate::parser::stmt::simple::reset_user_subs();
    for source in ["3§", "3!", "3! + 1", "3!;", "3!, 4", "3.!", "3.§"] {
        assert!(expression(source).is_err(), "{source}");
    }
    crate::parser::stmt::simple::register_user_sub("infix:<§>");
    assert_eq!(expression("3§ 4").unwrap().0, "");
}
