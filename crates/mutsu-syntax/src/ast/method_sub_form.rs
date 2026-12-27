//! The sub form of a `my method` or `our method`: the routine such a
//! declaration is, found by its scope like a `my sub` and by no method call.

use super::{Expr, ParamDef, RoutineDeclarator, Stmt};
use crate::ast_visit::{VisitMut, walk_stmt_mut, walk_stmts_mut};
use crate::symbol::Symbol;

/// Marks the routine declaration that stands for a `my`/`our` method: its
/// plan registers a `Method`, not a `Sub`.
const METHOD_SUB_FORM: &str = "__method_sub_form";

/// The same for a `submethod`.
const SUBMETHOD_SUB_FORM: &str = "__submethod_sub_form";

/// Whether the trait `name` of a routine declaration is that mark, and no
/// trait of the program's.
// Cost: O(1).
pub fn is_method_sub_form_mark(name: &str) -> bool {
    declarator_of_mark(name).is_some()
}

/// Whether `stmt` is the sub form of a method.
// Cost: O(t), t = traits of the declaration.
pub fn is_sub_form(stmt: &Stmt) -> bool {
    matches!(stmt, Stmt::SubDecl { custom_traits, .. }
        if custom_traits.iter().any(|(name, _)| is_method_sub_form_mark(name)))
}

/// The declarator the mark `name` stands for; `None` for any other trait.
// Cost: O(1).
pub fn declarator_of_mark(name: &str) -> Option<RoutineDeclarator> {
    match name {
        METHOD_SUB_FORM => Some(RoutineDeclarator::Method),
        SUBMETHOD_SUB_FORM => Some(RoutineDeclarator::Submethod),
        _ => None,
    }
}

/// `body` with `self` bound to the invocant the declaration names
/// (`my method m($s: $x)`), for a method whose value is called as a function:
/// its first argument binds `$s` only. `None` when no invocant is named.
// Cost: O(b) to copy the body, b = its statements; O(1) without a name.
pub fn body_with_self(param_defs: &[ParamDef], body: &[Stmt]) -> Option<Vec<Stmt>> {
    let invocant = param_defs.first().filter(|pd| pd.is_invocant)?;
    if invocant.name.is_empty() || invocant.name == "self" {
        return None;
    }
    let source = if invocant.sigilless {
        Expr::BareWord(invocant.name.clone())
    } else {
        Expr::Var(invocant.name.clone())
    };
    let mut with_self = vec![crate::rakuast::pointy_bind::simple_pointy_bind(
        "self", &source, true,
    )];
    with_self.extend_from_slice(body);
    Some(with_self)
}

/// The routine declaration of a `my`/`our` method. `None` for
/// every other statement, and for a declaration Raku installs no short name
/// for: a multi candidate, a computed name, a private method. The implicit
/// invocant takes an object of `class`, the type whose body declares it.
// Cost: O(n), n = size of the declaration.
pub fn sub_form(stmt: &Stmt, class: Option<Symbol>) -> Option<Stmt> {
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
        is_submethod,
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
    let effective = super::method_params::effective_method_param_defs(param_defs, false);
    let mut defs = crate::parser::method_literal_params(effective);
    let declared_receiver = param_defs.first().is_some_and(|p| p.is_invocant);
    if let Some(receiver) = defs.first_mut() {
        receiver.is_invocant = true;
        if !declared_receiver && receiver.type_constraint.is_none() {
            receiver.type_constraint = class.map(|class| class.as_str().to_string());
        }
    }
    // An `our method` stays a method declaration as well, which applies its
    // traits and exports it.
    let mut traits = if *is_my {
        custom_traits.clone()
    } else {
        Vec::new()
    };
    let mark = if *is_submethod {
        SUBMETHOD_SUB_FORM
    } else {
        METHOD_SUB_FORM
    };
    traits.push((mark.to_string(), None));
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
        body: body_with_self(param_defs, body).unwrap_or_else(|| body.clone()),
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

/// Turn every `my`/`our` method outside a type's body into its sub form, so
/// that it is declared, hidden and captured as a `my sub` is. The body of a
/// class or role keeps its own: the compiler of the type reads them.
// Cost: O(n), n = size of the unit, plus the methods copied.
pub(crate) fn lower_program(stmts: &mut Vec<Stmt>) {
    walk_stmts_mut(&mut Lower { class: None }, stmts);
}

/// The name of the class `stmt` declares, whose objects its methods take.
/// `None` for every other statement, and for a name no signature can write: an
/// anonymous or computed one.
// Cost: O(1).
pub fn receiver_class(stmt: &Stmt) -> Option<Symbol> {
    match stmt {
        Stmt::ClassDecl {
            name,
            name_expr: None,
            ..
        } if name.as_str().starts_with(|c: char| c.is_alphabetic()) => Some(*name),
        _ => None,
    }
}

struct Lower {
    /// The class around the statement being walked ([`receiver_class`]).
    class: Option<Symbol>,
}

impl VisitMut for Lower {
    // The shared walk does the recursion. The members of a type body go through
    // here one by one only because a method among them stays a method.
    // ast-walkers: allow -- a visitor hook that hands itself a type's members
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        let own_body = match stmt {
            Stmt::ClassDecl { body, .. }
            | Stmt::RoleDecl { body, .. }
            | Stmt::AugmentClass { body, .. } => Some(std::mem::take(body)),
            _ => None,
        };
        let opens_package = own_body.is_some() || matches!(stmt, Stmt::Package { .. });
        let around = self.class;
        if opens_package {
            self.class = receiver_class(stmt);
        }
        walk_stmt_mut(self, stmt);
        if let Some(mut members) = own_body {
            for member in super::scope_members_mut(&mut members) {
                if matches!(member, Stmt::MethodDecl { .. }) {
                    walk_stmt_mut(self, member);
                } else {
                    self.visit_stmt_mut(member);
                }
            }
            if let Stmt::ClassDecl { body, .. }
            | Stmt::RoleDecl { body, .. }
            | Stmt::AugmentClass { body, .. } = stmt
            {
                *body = members;
            }
        } else if let Some(routine) = sub_form(stmt, self.class) {
            *stmt = routine;
        }
        if opens_package {
            self.class = around;
        }
    }
}
