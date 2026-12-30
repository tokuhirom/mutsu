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
//! ([`super::outer_redecl`]), and so is a name that nothing declares yet. The
//! same goes for a variable of a sub that is called ahead of the declaration.
//!
//! Only a declaration that evaluates nothing itself moves: a core type or
//! none, no traits but a literal `is default`, no `where`. A constant made of
//! literals moves whole. `state` and `our` variables stay, and so do those of a package body, whose statements run
//! apart from its routines, and the unit's own top-level list.

use std::slice;

use crate::ast::bind_decl::BindKind;
use crate::ast::scope_members;
use crate::ast::var_marks::TermMark;
use crate::ast::{AssignOp, ConstantSigil, Expr, ParamDef, Stmt};
use crate::ast_visit::{NameKind, Visit, VisitMut, walk_expr, walk_stmt, walk_stmts};
use crate::ast_visit::{walk_expr_mut, walk_param_mut, walk_stmt_mut};
use crate::symbol::Symbol;

/// Rewrite every statement list nested in `stmts` (not `stmts` itself, the
/// unit's top level).
// Cost: O(n * d), n = AST nodes, d = variables that a list declares after a
// nested block.
pub fn declare_early(stmts: &mut Vec<Stmt>) {
    let mut early = Early::default();
    super::enum_variables::declare(stmts);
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
    /// The body of a class or role.
    Type,
}

impl VisitMut for Early {
    fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
        let owner = std::mem::take(&mut self.owner);
        let outside = self.visible.len();
        if let Owner::Routine(params) = &owner {
            self.visible.extend(params.iter().cloned());
        }
        super::enum_variables::declare(body);
        for stmt in body.iter_mut() {
            self.visit_stmt_mut(stmt);
            add_declared(stmt, &mut self.visible);
        }
        self.visible.truncate(outside);
        match owner {
            Owner::Block => declare_list(body, &[], &self.visible),
            Owner::Routine(params) => declare_list(body, &params, &self.visible),
            Owner::Package => {}
            Owner::Type => super::class_body_vars::declare_ahead(body),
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
            Stmt::ClassDecl { .. } | Stmt::RoleDecl { .. } | Stmt::AugmentClass { .. } => {
                self.owner = Owner::Type;
            }
            Stmt::Package { .. } | Stmt::PackageRuntimeBody { .. } => self.owner = Owner::Package,
            Stmt::SubDecl {
                params, param_defs, ..
            }
            | Stmt::MethodDecl {
                params, param_defs, ..
            } => self.owner = Owner::Routine(param_keys(params, param_defs)),
            Stmt::For {
                iterable,
                param,
                param_def,
                params,
                params_def,
                body,
                ..
            } => {
                self.visit_expr_mut(iterable);
                let mut keys = param_keys(params, params_def);
                keys.extend(param_keys(param.as_slice(), param_def.as_slice()));
                self.owner = Owner::Routine(keys);
                self.visit_stmts_mut(body);
                return;
            }
            Stmt::Whenever {
                supply,
                params,
                param_defs,
                body,
            } => {
                self.visit_expr_mut(supply);
                self.owner = Owner::Routine(param_keys(params, param_defs));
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
            Expr::AnonSubParams {
                params, param_defs, ..
            } => Owner::Routine(param_keys(params, param_defs)),
            Expr::Lambda {
                param,
                param_sigilless,
                ..
            } => Owner::Routine(vec![key(param, *param_sigilless)]),
            _ => return walk_expr_mut(self, expr),
        };
        let outer = std::mem::replace(&mut self.owner, owner);
        walk_expr_mut(self, expr);
        self.owner = outer;
    }
}

/// The name of a variable as this pass compares it: a sigilless `x` is not
/// the `$x` that is spelled alike in the tree.
// Cost: O(n), n = length of the name.
fn key(name: &str, sigilless: bool) -> String {
    if sigilless {
        crate::term_names::term_key(name)
    } else {
        name.to_string()
    }
}

// Cost: O(p²), p = parameters.
fn param_keys(params: &[String], defs: &[ParamDef]) -> Vec<String> {
    let sigilless = |name: &str| defs.iter().any(|def| def.sigilless && def.name == name);
    params
        .iter()
        .map(|name| key(name, sigilless(name)))
        .collect()
}

/// The [`key`] of the variable or constant that `stmt` itself declares.
// Cost: O(n), n = length of the name.
pub(super) fn declared_key(stmt: &Stmt) -> Option<String> {
    match stmt {
        Stmt::VarDecl {
            name,
            marks,
            constant,
            ..
        } => Some(key(
            name,
            marks.term != TermMark::No || *constant == Some(ConstantSigil::Term),
        )),
        _ => None,
    }
}

/// Declare at the start of `body`, one statement list, what a sub of the list
/// uses that is named ahead of the declaration (`$c = &f; my $e = 0; sub f {
/// $e }`): for a list that a store of the sub was put at the head of.
// Cost: O(s * c), s = size of the statements, c = variables declared.
pub fn declare_ahead_of_routine_uses(body: &mut Vec<Stmt>) {
    declare_list(body, &[], &[]);
}

// Cost: O(s * c), s = size of the statements, c = candidates among them.
fn declare_list(body: &mut Vec<Stmt>, params: &[String], outer: &[String]) {
    let mut early: Vec<(usize, String)> = Vec::new();
    for (i, stmt) in body.iter().enumerate().skip(1) {
        for name in declared_names(stmt) {
            if params.contains(&name)
                || early.iter().any(|(_, known)| *known == name)
                || body[..i]
                    .iter()
                    .any(|s| declares(s, &name) || declares_other(s, &name))
            {
                continue;
            }
            let used = declared_outside(outer, &name) && {
                let mut scan = Uses::new(&name);
                for earlier in &body[..i] {
                    scan.visit_stmt(earlier);
                }
                scan.found
            };
            if used || routine_runs_ahead(body, i, &name) {
                early.push((i, name));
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

/// Whether a statement ahead of `body[at]`, which declares `name`, calls a sub
/// of the list that uses the variable: the sub is known from the scope's entry
/// (`{ f(); my $v; sub f { $v++ } }`).
// Cost: O(r * s), r = the subs of the list, s = size of the statements.
fn routine_runs_ahead(body: &[Stmt], at: usize, name: &str) -> bool {
    body.iter()
        .flat_map(|stmt| scope_members(slice::from_ref(stmt)))
        .any(|stmt| {
            let Stmt::SubDecl { name: routine, .. } = stmt else {
                return false;
            };
            let mut calls = Calls {
                routine: *routine,
                found: false,
            };
            for earlier in &body[..at] {
                calls.visit_stmt(earlier);
            }
            let mut uses = Uses::new(name);
            if calls.found {
                uses.visit_stmt(stmt);
            }
            uses.found
        })
}

/// Whether the visited statements name the sub `routine`.
struct Calls {
    routine: Symbol,
    found: bool,
}

impl Visit<'_> for Calls {
    fn visit_name(&mut self, name: &str, kind: NameKind) {
        self.found |= matches!(
            kind,
            NameKind::Call | NameKind::UserRoutineCall | NameKind::CodeVar
        ) && self.routine.as_str() == name;
    }

    fn visit_expr(&mut self, expr: &Expr) {
        // `f` without arguments ahead of the declaration is a word.
        if let Expr::BareWord(name) = expr {
            self.found |= self.routine.as_str() == name.as_str();
        }
        if !self.found {
            walk_expr(self, expr);
        }
    }
}

/// Add the variables that `stmt`, a statement of a list, declares there.
// Cost: O(s), s = declarations `stmt` was lowered to.
fn add_declared(stmt: &Stmt, names: &mut Vec<String>) {
    for stmt in scope_members(slice::from_ref(stmt)) {
        names.extend(declared_key(stmt).or_else(|| Some(type_mark(&declared_type(stmt)?))));
    }
}

/// How the visible names note that a type hides the term of its name.
// Cost: O(n), n = length of the name.
fn type_mark(name: &str) -> String {
    format!("type {name}")
}

/// The name of the type that `stmt` declares.
// Cost: O(n), n = length of the name.
fn declared_type(stmt: &Stmt) -> Option<String> {
    match stmt {
        Stmt::ClassDecl { name, .. }
        | Stmt::RoleDecl { name, .. }
        | Stmt::SubsetDecl { name, .. }
        | Stmt::EnumDecl { name, .. } => Some(name.resolve()),
        _ => None,
    }
}

/// Whether `name` is a variable that the scopes around declare, not a term
/// that a type of a nearer scope hides.
// Cost: O(v), v = names of the scopes around.
fn declared_outside(outer: &[String], name: &str) -> bool {
    let hidden = crate::term_names::term_spelling(name).map(type_mark);
    outer
        .iter()
        .rev()
        .find(|known| *known == name || Some(*known) == hidden.as_ref())
        .is_some_and(|known| known == name)
}

/// Whether `stmt`, a statement of a list, declares `name` in the list's scope.
// Cost: O(s), s = declarations `stmt` was lowered to.
fn declares(stmt: &Stmt, name: &str) -> bool {
    scope_members(slice::from_ref(stmt))
        .any(|stmt| declared_key(stmt).is_some_and(|key| key == name))
}

/// The variables that `stmt` declares and that can be declared earlier.
// Cost: O(s), s = declarations `stmt` was lowered to.
fn declared_names(stmt: &Stmt) -> Vec<String> {
    scope_members(slice::from_ref(stmt))
        .filter(|stmt| can_move(stmt) || moves_as_term(stmt))
        .filter_map(declared_key)
        .collect()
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

/// Whether the declaration can stand in a statement of its own right ahead of
/// the one it is written in. Unlike [`can_move`], nothing comes between the two.
// Cost: O(1).
pub(super) fn stands_ahead(decl: &Stmt) -> bool {
    let Stmt::VarDecl {
        name,
        anonymous: false,
        constant: None,
        bind: None | Some(BindKind::Scalar),
        marks,
        ..
    } = decl
    else {
        return false;
    };
    if marks.term != TermMark::No {
        return moves_as_term(decl);
    }
    !name.starts_with(['&', '*', '!', '/', '.', '?', '^', '\\'])
        && !name.starts_with("__")
        && name != "_"
        && !crate::ast::signature_decl::is_staging_name(name)
        && !(marks.sigilless_decl
            || marks.shaped
            || marks.loop_param
            || marks.pointy_param
            || marks.begin_static
            || marks.static_half
            || marks.static_bind_half)
}

/// Take the declarations of `stmt`, the variables of one written declaration
/// lowered to a group of statements, out of it.
// Cost: O(d * s), d = declarations, s = statements of the group.
pub fn split_group(stmt: &mut Stmt) -> Vec<Stmt> {
    if !matches!(
        stmt,
        Stmt::DestructureGroup(_) | Stmt::MethodAssignGroup(_) | Stmt::DeclCompoundGroup(_)
    ) {
        return Vec::new();
    }
    let names: Vec<String> = scope_members(slice::from_ref(stmt))
        .filter(|decl| stands_ahead(decl))
        .filter_map(declared_key)
        .collect();
    names
        .iter()
        .filter_map(|name| split_declaration(stmt, name))
        .collect()
}

/// Whether `decl` declares a sigilless variable, or a constant whose value
/// needs nothing that stands ahead of it.
// Cost: O(1), O(e) for a constant, e = size of its initializer.
fn moves_as_term(decl: &Stmt) -> bool {
    match decl {
        Stmt::VarDecl {
            type_constraint: None,
            is_state: false,
            is_our: false,
            is_export: false,
            constant: None,
            marks,
            ..
        } => matches!(marks.term, TermMark::Readonly | TermMark::Bound),
        Stmt::VarDecl {
            constant: Some(sigil),
            type_constraint: None,
            is_export: false,
            custom_traits,
            expr,
            ..
        } => {
            custom_traits.is_empty()
                && !matches!(sigil, ConstantSigil::Code)
                && names_nothing(expr)
        }
        _ => false,
    }
}

/// Whether `expr` is made of literals and operators only.
// Cost: O(n), n = size of `expr`.
fn names_nothing(expr: &Expr) -> bool {
    struct Names(bool);
    impl<'ast> Visit<'ast> for Names {
        fn visit_stmts(&mut self, _body: &'ast [Stmt]) {
            self.0 = true;
        }

        fn visit_expr(&mut self, expr: &'ast Expr) {
            self.0 |= matches!(expr, Expr::BareWord(_));
            if !self.0 {
                walk_expr(self, expr);
            }
        }

        fn visit_name(&mut self, _name: &str, _kind: NameKind) {
            self.0 = true;
        }
    }
    let mut names = Names(false);
    names.visit_expr(expr);
    !names.0
}

/// The two halves of `stmt`, a declaration `my \s = ...` of one sigilless
/// variable whose initializer `fits`: the declaration of its slot, for code
/// compiled ahead of the statement, and what the statement leaves to do, the
/// bind. `None` for any other statement.
// Cost: O(n), n = size of the declaration (cloned).
pub fn split_sigilless(stmt: &Stmt, fits: impl Fn(&Expr) -> bool) -> Option<(Stmt, Stmt)> {
    let mut rest = stmt.clone();
    let crate::ast::sequence!(inner) = &mut rest else {
        return None;
    };
    let mut terms = inner.iter_mut().filter(|decl| {
        matches!(decl, Stmt::VarDecl { constant: None, expr, .. } if fits(expr))
            && moves_as_term(decl)
    });
    let decl = terms.next()?;
    if terms.next().is_some() {
        return None;
    }
    let early = split_term(decl)?;
    Some((early, rest))
}

/// [`split_declaration`] for one that [`moves_as_term`].
// Cost: O(n), n = size of the initializer.
fn split_term(decl: &mut Stmt) -> Option<Stmt> {
    let Stmt::VarDecl {
        name,
        expr,
        constant,
        ..
    } = &mut *decl
    else {
        return None;
    };
    let name = name.clone();
    if let Some(sigil) = constant {
        let read = if *sigil == ConstantSigil::Term {
            Expr::BareWord(name)
        } else {
            crate::ast::signature_decl::declared_var_read(&name)
        };
        return Some(std::mem::replace(decl, Stmt::Expr(read)));
    }
    let init = std::mem::replace(expr, Expr::BareWord("Mu".to_string()));
    let store = Stmt::Assign {
        name,
        expr: init,
        op: AssignOp::Bind,
        target_is_sigilless: true,
    };
    let mut early = std::mem::replace(decl, store);
    if let Stmt::VarDecl { marks, .. } = &mut early {
        marks.term = TermMark::Slot;
        marks.bound = false;
    }
    Some(Stmt::TermDeclGroup(vec![early]))
}

/// Take the declaration of `name` out of `stmt`, leaving what it stores.
// Cost: O(s), s = declarations `stmt` was lowered to.
// ast-walkers: allow -- enters only the groups one declaration was lowered to
pub(super) fn split_declaration(stmt: &mut Stmt, name: &str) -> Option<Stmt> {
    // The value of a group is the list of its variables.
    let is_group = matches!(stmt, Stmt::GroupDecl(_));
    match stmt {
        decl if moves_as_term(decl) => return split_term(decl),
        Stmt::VarDecl { .. } => {}
        // `my $x := 5`: a binding of the declared variable marks it itself.
        Stmt::ReadonlyBindGroup(inner)
            if matches!(
                inner.as_slice(),
                [Stmt::MarkReadonly(..), Stmt::VarDecl { .. }]
            ) =>
        {
            let mut bind = inner.pop()?;
            let declaration = split_declaration(&mut bind, name);
            *stmt = bind;
            return declaration;
        }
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
    let init = std::mem::replace(expr, Expr::uninitialized(name));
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

/// Whether `stmt` declares a routine or a type by the name of the term `key`.
// Cost: O(n), n = length of the name.
fn declares_other(stmt: &Stmt, key: &str) -> bool {
    let (Some(term), Stmt::SubDecl { name, .. } | Stmt::ClassDecl { name, .. }) =
        (crate::term_names::term_spelling(key), stmt)
    else {
        return false;
    };
    name.with_str(|name| name == term)
}

/// Whether the visited statements use the variable `name` of the scope they
/// are in: a block that declares its own does not.
struct Uses<'a> {
    name: &'a str,
    /// The spelling of a sigilless variable.
    term: Option<&'a str>,
    found: bool,
}

impl<'a> Uses<'a> {
    // Cost: O(1).
    fn new(name: &'a str) -> Self {
        Uses {
            name,
            term: crate::term_names::term_spelling(name),
            found: false,
        }
    }

    // Cost: O(p), p = parameters.
    fn binds(&self, params: &[String]) -> bool {
        let spelling = self.term.unwrap_or(self.name);
        params.iter().any(|param| param == spelling)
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
                param.as_deref() == Some(self.term.unwrap_or(self.name)) || self.binds(params)
            }
            Stmt::If { binding_var, .. } => {
                binding_var.as_deref() == Some(self.term.unwrap_or(self.name))
            }
            _ => false,
        };
        if !self.found && !hidden {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        let hidden = match expr {
            Expr::AnonSubParams { params, .. } => self.binds(params),
            Expr::Lambda { param, .. } => param == self.term.unwrap_or(self.name),
            _ => false,
        };
        if let (Some(term), Expr::BareWord(name)) = (self.term, expr) {
            self.found |= name == term;
        }
        if !self.found && !hidden {
            walk_expr(self, expr);
        }
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        self.found |= match kind {
            NameKind::Var | NameKind::AssignTarget | NameKind::TempTarget => name == self.name,
            NameKind::ArrayVar => self.name.strip_prefix('@') == Some(name),
            NameKind::HashVar => self.name.strip_prefix('%') == Some(name),
            // Its unit can use any of them.
            NameKind::Call => name == "EVAL",
            _ => false,
        };
    }
}
