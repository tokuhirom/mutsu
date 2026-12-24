//! `(state @t)[0] //= 1`, `(my %h){$k}++`: a modifying store whose container
//! is declared in place. The store reads the element and writes it back, so
//! the declaration has to run ahead of both, once.

use super::signature_decl::declared_var_read;
use super::var_marks::TermMark;
use super::{Expr, Stmt};

/// Take the declaration out of the root of the subscript chain `lvalue`: the
/// variable it declares takes its place, and the declaration is the answer.
/// `None`, changing nothing, for any other target.
// Cost: O(d), d = subscript and paren depth.
pub fn take_declared_root(lvalue: &mut Expr) -> Option<Expr> {
    let mut subscripted = false;
    let mut at = lvalue;
    loop {
        match at {
            Expr::Index { target, .. } | Expr::MultiDimIndex { target, .. } => {
                subscripted = true;
                at = target;
            }
            Expr::Grouped(inner) => {
                if let Some(read) = subscripted.then(|| declared_variable(inner)).flatten() {
                    return Some(std::mem::replace(at, read));
                }
                at = inner;
            }
            _ => return None,
        }
    }
}

/// The read of the variable `expr` declares, when it is one declaration of a
/// variable with a sigil.
// Cost: O(n), n = the length of the name.
fn declared_variable(expr: &Expr) -> Option<Expr> {
    let Expr::DoStmt(stmt) = expr else {
        return None;
    };
    match stmt.as_ref() {
        Stmt::VarDecl {
            name,
            marks,
            is_dynamic: false,
            constant: None,
            ..
        } if marks.term == TermMark::No => Some(declared_var_read(name)),
        _ => None,
    }
}
