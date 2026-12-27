//! A `my @a` / `my %h` whose initializer reads the container it declares
//! (#18248 shape B, ADR-12529 phase 3).
//!
//! In Raku `my @s = INIT` stores INIT into the Array the declaration put in
//! the pad on scope entry, so a closure INIT creates sees the very container
//! the store fills:
//!
//! ```raku
//! sub f { my @s = 1, { @s[$++] * 2 } ... *; @s[^5] }   # (1 2 4 8 16)
//! ```
//!
//! mutsu seeds a fresh empty container before such an initializer
//! (`DeclReset::Shadow`) but the declaration's store then replaces it with a
//! new one, so the closure held the empty seed. The read only worked because
//! a closure frame that missed a name walked on into its callers and found the
//! declaring frame's slot there, which is the dynamic-scope leak ADR-12529
//! retires.
//!
//! A reassignment `@s = INIT` already stores into the existing container. So
//! such a declaration compiles as the declaration alone followed by that
//! assignment: the closure reads the declared container as an upvalue and the
//! store fills it in place. Only a plain declaration qualifies (no type,
//! trait, `where`, `state`/`our`/dynamic, export or other mark), whose value
//! is the same either way.
//!
//! A binding declaration splits the same way: `my @a := (1, 2).map({ @a })`
//! rebinds the declared name, and the closure reads the name (#23615).

//!
//! `state $f = sub { $f(…) }` splits into `state $f` and `once { $f = … }`:
//! the store that ends a guarded `state` initializer gives the variable a new
//! container, which a closure made by the initializer does not hold.
//!
//! The default of a parameter (`sub f($g = sub { $g(…) })`) is evaluated ahead
//! of the parameter's binding, so it is stored in a variable by that name
//! first, which its closures hold.

use super::Compiler;
use crate::ast::{AssignOp, Expr, HashSpelling, Stmt};
use crate::ast_visit::{Visit, walk_expr};

/// Whether an expression names a routine, by `&name` or a call.
struct NamesRoutine<'a> {
    name: &'a str,
    found: bool,
}

impl<'ast> Visit<'ast> for NamesRoutine<'_> {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        self.found |= match expr {
            Expr::CodeVar(name) => name == self.name,
            Expr::Call { name, .. } | Expr::UserRoutineCall { name, .. } => {
                name.with_str(|name| name == self.name)
            }
            _ => false,
        };
        if !self.found {
            walk_expr(self, expr);
        }
    }
}

impl Compiler {
    /// Whether `expr` names the routine `name`, by `&name` or a call.
    // Cost: O(n), n = AST nodes of `expr`.
    pub(super) fn names_routine(expr: &Expr, name: &str) -> bool {
        let mut names = NamesRoutine { name, found: false };
        names.visit_expr(expr);
        names.found
    }

    /// `my @a = INIT` / `my %h = INIT` split into `my @a` and `@a = INIT`, and
    /// `:=` alike, when INIT reads the declared container (see the module docs).
    // Cost: O(1) to decide; the clone of INIT is O(n), n = its AST nodes.
    pub(super) fn split_self_reading_container_decl(stmt: &Stmt) -> Option<(Stmt, Stmt)> {
        let Stmt::VarDecl {
            marks,
            name,
            expr,
            type_constraint,
            is_state: false,
            is_our,
            is_dynamic: false,
            is_export: false,
            custom_traits,
            has_initializer,
            constant: None,
            bind: None,
            where_constraint: None,
            anonymous: false,
            ..
        } = stmt
        else {
            return None;
        };
        // The lowered binding form does not record its source as an initializer.
        let initialized = *has_initializer || marks.bound;
        if !initialized || !marks.init_sees_self || !custom_traits.is_empty() {
            return None;
        }
        // A type and `our` do not matter to a bind, which checks the one and
        // keeps the other.
        if !marks.bound && (type_constraint.is_some() || *is_our) {
            return None;
        }
        let mut plain = marks.clone();
        plain.init_sees_self = false;
        plain.bound = false;
        if !plain.is_plain() {
            return None;
        }
        let empty = match name.chars().next() {
            Some('@') if !name.starts_with("@*") => {
                Expr::Literal(crate::ast::Literal::empty_array())
            }
            Some('%') if !name.starts_with("%*") => Expr::Hash(Vec::new(), HashSpelling::Composer),
            _ => return None,
        };
        let mut decl = stmt.clone();
        if let Stmt::VarDecl {
            marks,
            expr,
            has_initializer,
            ..
        } = &mut decl
        {
            marks.init_sees_self = false;
            marks.bound = false;
            *has_initializer = false;
            *expr = empty;
        }
        let assign = Stmt::Assign {
            name: name.clone(),
            expr: expr.clone(),
            op: if marks.bound {
                AssignOp::Bind
            } else {
                AssignOp::Assign
            },
            target_is_sigilless: false,
        };
        Some((decl, assign))
    }

    /// `state $f = INIT` split into `state $f` and `once { $f = INIT }` when a
    /// closure of INIT reads the variable (see the module docs).
    // Cost: O(1) to decide; the clone of INIT is O(n), n = its AST nodes.
    pub(super) fn split_self_reading_state_decl(stmt: &Stmt) -> Option<(Stmt, Stmt)> {
        let Stmt::VarDecl {
            marks,
            name,
            expr,
            is_state: true,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            custom_traits,
            constant: None,
            bind: None,
            where_constraint: None,
            anonymous: false,
            type_constraint: None,
            ..
        } = stmt
        else {
            return None;
        };
        let mut plain = marks.clone();
        plain.init_sees_self = false;
        plain.bound = false;
        if !marks.init_sees_self
            || !custom_traits.is_empty()
            || !plain.is_plain()
            || name.starts_with(['@', '%', '*'])
        {
            return None;
        }
        let bound = marks.bound;
        let mut decl = stmt.clone();
        if let Stmt::VarDecl {
            marks,
            expr,
            has_initializer,
            ..
        } = &mut decl
        {
            *marks = plain;
            *has_initializer = false;
            let default = if name.starts_with('&') {
                "Callable"
            } else {
                "Any"
            };
            *expr = Expr::BareWord(default.to_string());
        }
        let assign = Stmt::Assign {
            name: name.clone(),
            expr: expr.clone(),
            op: if bound {
                AssignOp::Bind
            } else {
                AssignOp::Assign
            },
            target_is_sigilless: false,
        };
        Some((decl, Stmt::Expr(Expr::Once { body: vec![assign] })))
    }

    /// The statements that evaluate `default`, the default of the parameter
    /// `name`, with a variable by that name around it, which holds the
    /// parameter's type object until then (see the module docs).
    // Cost: O(n), n = AST nodes of `default`.
    pub(super) fn self_reading_default(
        name: &str,
        type_name: Option<&str>,
        default: &Expr,
    ) -> Vec<Stmt> {
        let unset = match name.starts_with('&') {
            true => "Callable",
            false => type_name
                .map(|ty| crate::value::missing_param::strip_type_smiley(ty).0)
                .filter(|ty| !ty.contains(['(', '[', '\u{0}']) && !ty.starts_with("::"))
                .unwrap_or("Any"),
        };
        let decl = Self::plain_var_decl(name.to_string(), Expr::BareWord(unset.to_string()));
        let store = Stmt::Assign {
            name: name.to_string(),
            expr: default.clone(),
            op: AssignOp::Assign,
            target_is_sigilless: false,
        };
        let read = crate::ast::signature_decl::declared_var_read(name);
        vec![decl, store, Stmt::Expr(read)]
    }
}
