//! The sub form of a type body's `my method` and `our method`.
//!
//! `my method hidden { ... }` in a class is a routine lexical to the class
//! body: a sibling calls it as `hidden(self)`. It is compiled as the routine
//! it is, so that it is found by scope and not by who calls whom. An `our
//! method` is one of the package too (`C::shared`).

use super::*;

pub use crate::ast::method_sub_form::is_method_sub_form_mark;
use crate::ast::method_sub_form::{declarator_of_mark, sub_form};

/// Declare the `my`/`our` methods of a class or role body as routines. A `my
/// method` is no method of the type, so its routine takes its place; an `our
/// method` keeps its declaration. In a role body (`in_role`) an `our method`
/// is an error that names the method, so it gets no routine. `class` is the
/// class's name, if it has one. Whether there was a method to declare.
// Cost: O(n), n = the body's top-level statements and the methods copied.
pub(super) fn add_method_sub_forms(
    body: &mut Vec<Stmt>,
    in_role: bool,
    class: Option<Symbol>,
) -> bool {
    let mut added = false;
    let mut at = 0;
    while at < body.len() {
        let refused = in_role && matches!(&body[at], Stmt::MethodDecl { is_our: true, .. });
        if !refused
            && !matches!(
                &body[at],
                Stmt::MethodDecl {
                    is_submethod: true,
                    ..
                }
            )
            && let Some(routine) = sub_form(&body[at], class)
        {
            added = true;
            if matches!(&body[at], Stmt::MethodDecl { is_my: true, .. }) {
                body[at] = routine;
            } else {
                body.insert(at, routine);
                at += 1;
            }
        }
        at += 1;
    }
    added
}

/// `stmt` without the mark of a method's sub form, when it carries it, and the
/// declarator the method was written with.
// Cost: O(t), t = traits of the declaration; the copy is O(its size).
pub(super) fn unmarked_sub_form(stmt: &Stmt) -> Option<(Stmt, crate::ast::RoutineDeclarator)> {
    let Stmt::SubDecl { custom_traits, .. } = stmt else {
        return None;
    };
    let declarator = custom_traits
        .iter()
        .find_map(|(name, _)| declarator_of_mark(name))?;
    let mut plain = stmt.clone();
    if let Stmt::SubDecl { custom_traits, .. } = &mut plain {
        custom_traits.retain(|(name, _)| !is_method_sub_form_mark(name));
    }
    Some((plain, declarator))
}
