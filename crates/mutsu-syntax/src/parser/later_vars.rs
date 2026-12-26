//! A variable used in a nested block ahead of its declaration.
//!
//! A `my` lexical lives in its scope's pad from the scope's entry, so a block
//! of that scope names it wherever the declaration stands:
//!
//! ```raku
//! my $x = 1;
//! { my &f = { $x }; my $x = 6; say f() }   # 6, not 1
//! ```
//!
//! The compiler gives a variable its slot at the declaration, and code ahead
//! of that found the outer variable. This pass declares such a variable at the
//! start of its statement list and turns the declaration into the assignment
//! (or binding) of its initializer, the shape
//! [`super::forward_code_vars`] gives a `my &f`. A use in the list itself,
//! outside a nested block, is an error that is reported before
//! ([`super::outer_redecl`]), and so is a name that nothing declares yet.
//!
//! Only a declaration that evaluates nothing itself moves: a core type or
//! none, no traits but a literal `is default`, no `where`. `state` and `our`
//! variables stay, and so do those of a package body, whose statements run
//! apart from its routines, and the unit's own top-level list.

use crate::ast::bind_decl::BindKind;
use crate::ast::var_marks::TermMark;
use crate::ast::{AssignOp, Expr, Literal, ParamDef, Stmt};
use crate::ast_visit::{NameKind, Visit, VisitMut, walk_expr, walk_stmt, walk_stmts};
use crate::ast_visit::{walk_expr_mut, walk_param_mut, walk_stmt_mut};

/// Rewrite every statement list nested in `stmts` (not `stmts` itself, the
/// unit's top level).
// Cost: O(n * d), n = AST nodes, d = variables that a list declares after a
// nested block.
pub fn declare_early(stmts: &mut [Stmt]) {
    let mut early = Early::default();
    for stmt in stmts {
        early.visit_stmt_mut(stmt);
        add_declared(stmt, &mut early.visible);
    }
}

#[derive(Default)]
struct Early {
    /// What the construct being walked binds for its body, which is the next
    /// statement list that is visited.
    owner: Owner,
    /// The variables that the scopes around the current statement have
    /// declared so far. A name that is not here has no outer variable: its
    /// use ahead of the declaration is an error that is reported later.
    visible: Vec<String>,
}

#[derive(Default)]
enum Owner {
    #[default]
    Block,
    /// The parameters: the body's own scope declares them.
    Routine(Vec<String>),
    Package,
}

impl VisitMut for Early {
    fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
        let owner = std::mem::take(&mut self.owner);
        let outside = self.visible.len();
        if let Owner::Routine(params) = &owner {
            self.visible.extend(params.iter().cloned());
        }
        for stmt in body.iter_mut() {
            self.visit_stmt_mut(stmt);
            add_declared(stmt, &mut self.visible);
        }
        self.visible.truncate(outside);
        match owner {
            Owner::Block => declare_list(body, &[], &self.visible),
            Owner::Routine(params) => declare_list(body, &params, &self.visible),
            Owner::Package => {}
        }
    }

    fn visit_param_mut(&mut self, param: &mut ParamDef) {
        // A block in a default value is not the routine's body.
        let owner = std::mem::take(&mut self.owner);
        walk_param_mut(self, param);
        self.owner = owner;
    }

    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        match stmt {
            Stmt::ClassDecl { .. }
            | Stmt::RoleDecl { .. }
            | Stmt::Package { .. }
            | Stmt::PackageRuntimeBody { .. }
            | Stmt::AugmentClass { .. } => self.owner = Owner::Package,
            Stmt::SubDecl { params, .. } | Stmt::MethodDecl { params, .. } => {
                self.owner = Owner::Routine(params.clone());
            }
            Stmt::For {
                iterable,
                param,
                params,
                body,
                ..
            } => {
                self.visit_expr_mut(iterable);
                self.owner = Owner::Routine(param.iter().chain(params.iter()).cloned().collect());
                self.visit_stmts_mut(body);
                return;
            }
            Stmt::Whenever {
                supply,
                params,
                body,
                ..
            } => {
                self.visit_expr_mut(supply);
                self.owner = Owner::Routine(params.clone());
                self.visit_stmts_mut(body);
                return;
            }
            Stmt::If {
                cond,
                then_branch,
                else_branch,
                binding_var: Some(param),
                ..
            } => {
                self.visit_expr_mut(cond);
                self.owner = Owner::Routine(vec![param.clone()]);
                self.visit_stmts_mut(then_branch);
                self.owner = Owner::Routine(vec![param.clone()]);
                self.visit_stmts_mut(else_branch);
                return;
            }
            _ => {}
        }
        walk_stmt_mut(self, stmt);
        self.owner = Owner::Block;
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        let owner = match expr {
            Expr::AnonSubParams { params, .. } => Owner::Routine(params.clone()),
            Expr::Lambda { param, .. } => Owner::Routine(vec![param.clone()]),
            _ => return walk_expr_mut(self, expr),
        };
        let outer = std::mem::replace(&mut self.owner, owner);
        walk_expr_mut(self, expr);
        self.owner = outer;
    }
}

// Cost: O(s * c), s = size of the statements, c = candidates among them.
fn declare_list(body: &mut Vec<Stmt>, params: &[String], outer: &[String]) {
    let mut early: Vec<(usize, String)> = Vec::new();
    for (i, stmt) in body.iter().enumerate().skip(1) {
        for name in declared_names(stmt) {
            if !outer.contains(name)
                || params.contains(name)
                || early.iter().any(|(_, known)| known == name)
                || body[..i].iter().any(|s| declares(s, name))
            {
                continue;
            }
            let mut scan = Uses { name, found: false };
            for earlier in &body[..i] {
                scan.visit_stmt(earlier);
            }
            if scan.found {
                early.push((i, name.clone()));
            }
        }
    }
    let mut decls = Vec::with_capacity(early.len());
    for (i, name) in &early {
        decls.extend(split_declaration(&mut body[*i], name));
    }
    if !decls.is_empty() {
        body.splice(0..0, decls);
    }
}

/// Add the variables that `stmt`, a statement of a list, declares there.
// Cost: O(s), s = declarations `stmt` was lowered to.
fn add_declared(stmt: &Stmt, names: &mut Vec<String>) {
    match stmt {
        Stmt::VarDecl { name, .. } => names.push(name.clone()),
        crate::ast::sequence!(inner) => inner.iter().for_each(|stmt| add_declared(stmt, names)),
        _ => {}
    }
}

/// Whether `stmt`, a statement of a list, declares `name` in the list's scope.
// Cost: O(s), s = declarations `stmt` was lowered to.
fn declares(stmt: &Stmt, name: &str) -> bool {
    match stmt {
        Stmt::VarDecl { name: known, .. } => known == name,
        crate::ast::sequence!(inner) => inner.iter().any(|stmt| declares(stmt, name)),
        _ => false,
    }
}

/// The variables that `stmt` declares and that can be declared earlier.
// Cost: O(s), s = declarations `stmt` was lowered to.
fn declared_names(stmt: &Stmt) -> Vec<&String> {
    match stmt {
        Stmt::VarDecl { name, .. } if can_move(stmt) => vec![name],
        crate::ast::sequence!(inner) => inner.iter().flat_map(declared_names).collect(),
        _ => Vec::new(),
    }
}

/// Whether the declaration can stand ahead of what is written before it.
// Cost: O(1), O(n) for a type, n = length of its name.
fn can_move(decl: &Stmt) -> bool {
    let Stmt::VarDecl {
        name,
        anonymous: false,
        type_constraint,
        is_state: false,
        is_our: false,
        is_dynamic: false,
        is_export: false,
        custom_traits,
        constant: None,
        bind: None | Some(BindKind::Scalar),
        marks,
        where_constraint: None,
        ..
    } = decl
    else {
        return false;
    };
    !name.starts_with(['&', '*', '!', '/', '.', '?', '^', '\\'])
        && name != "_"
        && !crate::ast::signature_decl::is_staging_name(name)
        && marks.term == TermMark::No
        && !(marks.sigilless_decl
            || marks.shaped
            || marks.loop_param
            || marks.pointy_param
            || marks.begin_static
            || marks.static_half
            || marks.static_bind_half)
        && type_constraint
            .as_deref()
            .is_none_or(crate::ast::core_named_type::is_core_type_name)
        && custom_traits
            .iter()
            .all(|(name, arg)| name == "default" && matches!(arg, Some(Expr::Literal(_))))
}

/// Take the declaration of `name` out of `stmt`, leaving what it stores.
// Cost: O(s), s = declarations `stmt` was lowered to.
fn split_declaration(stmt: &mut Stmt, name: &str) -> Option<Stmt> {
    // The value of a group is the list of its variables.
    let is_group = matches!(stmt, Stmt::GroupDecl(_));
    match stmt {
        Stmt::VarDecl { name: known, .. } if known == name => {}
        crate::ast::sequence!(inner) => {
            let at = inner.iter().position(|decl| declares(decl, name))?;
            let declaration = split_declaration(&mut inner[at], name);
            // A declaration without a value leads what stores into it.
            if !is_group && inner.len() > 1 && matches!(&inner[at], Stmt::Expr(_)) {
                inner.remove(at);
            }
            return declaration;
        }
        _ => return None,
    }
    let mut decl = stmt.clone();
    let Stmt::VarDecl {
        expr,
        has_initializer,
        bind,
        marks,
        ..
    } = &mut decl
    else {
        return None;
    };
    let binds = bind.take().is_some() || std::mem::take(&mut marks.bound);
    let stores = std::mem::take(has_initializer) || binds;
    let empty = match name.as_bytes().first() {
        Some(b'@') => Expr::Literal(Literal::empty_array()),
        Some(b'%') => Expr::Hash(Vec::new(), crate::ast::HashSpelling::Composer),
        _ => Expr::Literal(Literal::NIL),
    };
    let init = std::mem::replace(expr, empty);
    *stmt = if stores {
        Stmt::Assign {
            name: name.to_string(),
            expr: init,
            op: if binds {
                AssignOp::Bind
            } else {
                AssignOp::Assign
            },
            target_is_sigilless: false,
        }
    } else {
        Stmt::Expr(crate::ast::signature_decl::declared_var_read(name))
    };
    Some(decl)
}

/// Whether the visited statements use the variable `name` of the scope they
/// are in: a block that declares its own does not.
struct Uses<'a> {
    name: &'a str,
    found: bool,
}

impl Uses<'_> {
    // Cost: O(p), p = parameters.
    fn binds(&self, params: &[String]) -> bool {
        params.iter().any(|param| param == self.name)
    }
}

impl<'ast> Visit<'ast> for Uses<'_> {
    fn visit_stmts(&mut self, body: &'ast [Stmt]) {
        if self.found || body.iter().any(|stmt| declares(stmt, self.name)) {
            return;
        }
        walk_stmts(self, body);
    }

    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        let hidden = match stmt {
            Stmt::SubDecl { params, .. }
            | Stmt::MethodDecl { params, .. }
            | Stmt::Whenever { params, .. } => self.binds(params),
            Stmt::For { param, params, .. } => {
                param.as_deref() == Some(self.name) || self.binds(params)
            }
            Stmt::If { binding_var, .. } => binding_var.as_deref() == Some(self.name),
            _ => false,
        };
        if !self.found && !hidden {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        let hidden = match expr {
            Expr::AnonSubParams { params, .. } => self.binds(params),
            Expr::Lambda { param, .. } => param == self.name,
            _ => false,
        };
        if !self.found && !hidden {
            walk_expr(self, expr);
        }
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        self.found |= match kind {
            NameKind::Var | NameKind::AssignTarget | NameKind::TempTarget => name == self.name,
            NameKind::ArrayVar => self.name.strip_prefix('@') == Some(name),
            NameKind::HashVar => self.name.strip_prefix('%') == Some(name),
            _ => false,
        };
    }
}
