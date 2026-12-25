//! The sub form of a type body's `my method` and `our method`.
//!
//! `my method hidden { ... }` in a class is a routine lexical to the class
//! body: a sibling calls it as `hidden(self)`. It is compiled as the routine
//! it is, so that it is found by scope and not by who calls whom. An `our
//! method` is one of the package too (`C::shared`).

use super::*;

/// Marks the routine declaration that stands for a `my`/`our` method: its
/// plan registers a `Method`, not a `Sub`.
const METHOD_SUB_FORM: &str = "__method_sub_form";

/// Whether the trait `name` of a routine declaration is that mark, and no
/// trait of the program's.
// Cost: O(1).
pub fn is_method_sub_form_mark(name: &str) -> bool {
    name == METHOD_SUB_FORM
}

/// The routine declaration of a type body's `my`/`our` method. `None` for
/// every other statement, and for a declaration Raku installs no short name
/// for: a multi candidate, a computed name, a private method. The implicit
/// invocant takes an object of `class`.
// Cost: O(n), n = size of the declaration.
fn sub_form(stmt: &Stmt, class: Option<Symbol>) -> Option<Stmt> {
    let Stmt::MethodDecl {
        name,
        name_expr: None,
        param_defs,
        body,
        multi: false,
        is_rw,
        is_raw,
        is_private: false,
        is_our,
        is_my,
        is_submethod: false,
        return_type,
        custom_traits,
        is_hidden_from_backtrace,
        is_export,
        export_tags,
        handles,
        ..
    } = stmt
    else {
        return None;
    };
    if !(*is_our || *is_my && handles.is_empty()) {
        return None;
    }
    // A method takes any other named argument (`*%_`).
    let effective = crate::method_signature_shared::effective_method_param_defs(param_defs, false);
    let (mut defs, aliases) = crate::parser::method_literal_params(effective);
    let declared_receiver = param_defs.first().is_some_and(|p| p.is_invocant);
    if let Some(receiver) = defs.first_mut() {
        receiver.is_invocant = true;
        if !declared_receiver && receiver.type_constraint.is_none() {
            receiver.type_constraint = class.map(|class| class.as_str().to_string());
        }
    }
    let literal = crate::parser::anon_method_expr(
        Vec::new(),
        None,
        body.clone(),
        crate::ast::RoutineDeclarator::Method,
    );
    let Expr::AnonSubParams { body, .. } = crate::parser::bind_invocant_aliases(literal, &aliases)
    else {
        return None;
    };
    // An `our method` stays a method declaration as well, which applies its
    // traits and exports it.
    let mut traits = if *is_my {
        custom_traits.clone()
    } else {
        Vec::new()
    };
    traits.push((METHOD_SUB_FORM.to_string(), None));
    Some(Stmt::SubDecl {
        is_hidden_from_backtrace: *is_hidden_from_backtrace,
        spans: Default::default(),
        name: *name,
        name_expr: None,
        params: defs.iter().map(|p| p.name.clone()).collect(),
        param_defs: defs,
        return_type: return_type.clone(),
        associativity: None,
        precedence_trait: None,
        signature_alternates: Vec::new(),
        body,
        multi: false,
        is_rw: *is_rw,
        is_raw: *is_raw,
        is_export: *is_my && *is_export,
        export_tags: if *is_my {
            export_tags.clone()
        } else {
            Vec::new()
        },
        is_test_assertion: false,
        supersede: false,
        scope: if *is_our {
            crate::ast::SubScope::Our
        } else {
            crate::ast::SubScope::My
        },
        custom_traits: traits,
    })
}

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
        if !refused && let Some(routine) = sub_form(&body[at], class) {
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

/// `stmt` without the mark of [`add_method_sub_forms`], when it carries it.
// Cost: O(t), t = traits of the declaration; the copy is O(its size).
pub(super) fn unmarked_sub_form(stmt: &Stmt) -> Option<Stmt> {
    let Stmt::SubDecl { custom_traits, .. } = stmt else {
        return None;
    };
    if !custom_traits.iter().any(|(t, _)| t == METHOD_SUB_FORM) {
        return None;
    }
    let mut plain = stmt.clone();
    if let Stmt::SubDecl { custom_traits, .. } = &mut plain {
        custom_traits.retain(|(t, _)| t != METHOD_SUB_FORM);
    }
    Some(plain)
}
