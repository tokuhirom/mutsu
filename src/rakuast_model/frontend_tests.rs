//! The RakuAST frontend with the object model installed.

use crate::ast::Stmt;
use crate::rakuast::frontend::finish_unit_in;

#[test]
fn unmodelled_literal_refuses_instead_of_falling_back() {
    // Viewing a literal is the object model's hook.
    crate::value::install_host_value_codec();
    let names = &crate::scope::NameScope::default();
    let stmts = vec![Stmt::Expr(crate::ast::Expr::Literal(
        crate::ast::Literal::regex("a".to_owned()),
    ))];
    let error =
        finish_unit_in(names, stmts).expect_err("a regex value without source tree must refuse");
    assert!(
        error
            .message
            .contains("literal Regex without a declarator tree")
    );
}
