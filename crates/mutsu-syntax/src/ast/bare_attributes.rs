//! `has $a`: an attribute declared without a twigil.
//!
//! `$a` is then a lexical name of the class body for the attribute `$!a`.
//! [`resolve`] rewrites every such `$a` to `$!a`, so each operation on it
//! (`$a++`, `$a .= succ`, an `is rw` argument, a closure's capture) is the one
//! on the attribute (#23900).
//!
//! A regex and the replacement of an `s///` are kept as source text too, and
//! read their variables by name when they run. A method that holds one begins
//! with `my $a := $!a`, which that code finds.

use super::bind_decl::{self, BindKind};
use super::{Expr, Stmt};
use crate::ast_visit::{
    NameKind, Visit, VisitMut, walk_expr, walk_expr_mut, walk_stmt, walk_stmt_mut,
};
use crate::regex_tree::RegexNode;
use std::collections::HashSet;

/// [`resolve_body`] of the class or role declaration `package`; any other
/// statement is left as it is.
// Cost: that of [`resolve_body`].
pub(crate) fn resolve(package: &mut Stmt) {
    if let Stmt::ClassDecl { body, .. }
    | Stmt::RoleDecl { body, .. }
    | Stmt::AugmentClass { body, .. } = package
    {
        resolve_body(body);
    }
}

/// Rewrite the names of the twigil-less attributes `body`, a class or role
/// body, declares. A name is in scope from its declaration on. A nested package
/// is left alone: it resolves its own.
// Cost: O(s) without such an attribute, s = statements of `body`; else
// O(n * d), n = size of `body`, d = its nesting depth.
pub(crate) fn resolve_body(body: &mut [Stmt]) {
    if !body.iter().any(declares_bare_attribute) {
        return;
    }
    let mut names = BareAttributes::default();
    for stmt in body {
        note_declaration(stmt, &mut names.visible);
        if !names.visible.is_empty() {
            names.visit_stmt_mut(stmt);
            names.bind_for_regexes(stmt);
        }
    }
}

/// Whether `stmt` declares an attribute without a twigil.
// Cost: O(p), p = statements of a sequence.
fn declares_bare_attribute(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::HasDecl { is_alias, .. } => *is_alias,
        crate::ast::sequence!(parts) => parts
            .iter()
            .any(|part| matches!(part, Stmt::HasDecl { is_alias: true, .. })),
        _ => false,
    }
}

/// Add the twigil-less attributes `stmt` declares to `visible`.
// Cost: O(p), p = statements of a sequence.
fn note_declaration(stmt: &Stmt, visible: &mut HashSet<String>) {
    let parts = match stmt {
        crate::ast::sequence!(parts) => parts.as_slice(),
        stmt => std::slice::from_ref(stmt),
    };
    for part in parts {
        if let Stmt::HasDecl {
            name,
            sigil,
            is_alias: true,
            ..
        } = part
        {
            visible.insert(sigiled(*sigil, &name.resolve()));
        }
    }
}

/// `name` as [`BareAttributes`] keys it: bare for a `$` variable, else with its
/// sigil, as a declaration spells it.
// Cost: O(|name|).
fn sigiled(sigil: char, name: &str) -> String {
    match sigil {
        '$' => name.to_string(),
        sigil => format!("{sigil}{name}"),
    }
}

/// The rewrite: `visible` holds the attributes no inner declaration hides.
#[derive(Default)]
struct BareAttributes {
    visible: HashSet<String>,
}

impl BareAttributes {
    /// Rewrite `name`, spelled as a declaration spells it (`a`, `@a`).
    // Cost: O(|name|).
    fn declared_name(&self, name: &mut String) {
        if self.visible.contains(name.as_str()) {
            let at = usize::from(name.starts_with(['@', '%', '&']));
            name.insert(at, '!');
        }
    }

    /// Rewrite `name`, the bare name of a variable with `sigil`.
    // Cost: O(|name|).
    fn bare_name(&self, sigil: char, name: &mut String) {
        if self.visible.contains(&sigiled(sigil, name)) {
            name.insert(0, '!');
        }
    }

    /// Begin the method `stmt` with a binding of each visible attribute's name,
    /// when it holds a regex.
    // Cost: O(n), n = size of the method.
    fn bind_for_regexes(&mut self, stmt: &mut Stmt) {
        if !matches!(stmt, Stmt::MethodDecl { .. }) || !HoldsRegex::anywhere_in(stmt) {
            return;
        }
        let params = Declared::by_params_of_stmt(stmt);
        let Stmt::MethodDecl { body, .. } = stmt else {
            return;
        };
        let locals = Declared::by_list(body);
        let mut names: Vec<&String> = self
            .visible
            .iter()
            .filter(|name| !params.names.contains(*name) && !locals.names.contains(*name))
            .collect();
        names.sort();
        let bindings: Vec<Stmt> = names.into_iter().map(|name| binding(name)).collect();
        body.splice(0..0, bindings);
    }

    /// Run `f` with the names of `declared` hidden.
    // Cost: O(v) plus `f`, v = visible attributes.
    fn hiding(&mut self, declared: &Declared, f: impl FnOnce(&mut Self)) {
        let hidden: Vec<String> = declared
            .names
            .iter()
            .filter_map(|name| self.visible.take(name.as_str()))
            .collect();
        f(self);
        self.visible.extend(hidden);
    }
}

impl VisitMut for BareAttributes {
    fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
        // A list that declares the name itself declares it before any use: a
        // use before the declaration is an error (`X::Redeclaration::Outer`).
        let declared = Declared::by_list(body);
        self.hiding(&declared, |this| {
            for stmt in body {
                this.visit_stmt_mut(stmt);
            }
        });
    }

    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        match stmt {
            Stmt::ClassDecl { .. }
            | Stmt::RoleDecl { .. }
            | Stmt::Package { .. }
            | Stmt::AugmentClass { .. } => return,
            // What a block runs over is read outside the block.
            Stmt::For { iterable, .. } => self.visit_expr_mut(iterable),
            Stmt::Whenever { supply, .. } => self.visit_expr_mut(supply),
            Stmt::If { cond, .. } => self.visit_expr_mut(cond),
            Stmt::Assign { name, .. } | Stmt::Let { name, .. } => self.declared_name(name),
            Stmt::TempMethodAssign {
                var_name,
                invocant_expr: None,
                ..
            } => self.declared_name(var_name),
            _ => {}
        }
        let declared = Declared::by_params_of_stmt(stmt);
        self.hiding(&declared, |this| walk_stmt_mut(this, stmt));
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        match expr {
            Expr::Var(name) => self.bare_name('$', name),
            Expr::ArrayVar(name) => self.bare_name('@', name),
            Expr::HashVar(name) => self.bare_name('%', name),
            Expr::CodeVar(name) => self.bare_name('&', name),
            Expr::AssignExpr { name, .. } => self.declared_name(name),
            _ => {}
        }
        let declared = Declared::by_params_of_expr(expr);
        self.hiding(&declared, |this| walk_expr_mut(this, expr));
    }

    // The code in a regex reads the method's own binding.
    fn visit_regex_node_mut(&mut self, _node: &mut RegexNode) {}
}

/// `my $a := $!a` for the attribute `name`, spelled as a declaration spells it.
// Cost: O(|name|).
fn binding(name: &str) -> Stmt {
    let attribute = match name.as_bytes().first() {
        Some(b'@') => Expr::ArrayVar(format!("!{}", &name[1..])),
        Some(b'%') => Expr::HashVar(format!("!{}", &name[1..])),
        Some(b'&') => Expr::CodeVar(format!("!{}", &name[1..])),
        _ => Expr::Var(format!("!{name}")),
    };
    let kind = bind_decl::is_scalar_bind_name(name).then_some(BindKind::Scalar);
    bind_decl::expand(super::prefix_phaser_decls::var_decl(
        name.to_string(),
        attribute,
        Default::default(),
        kind,
    ))
}

/// Whether a piece of code holds a regex or a substitution.
#[derive(Default)]
struct HoldsRegex {
    found: bool,
}

impl HoldsRegex {
    // Cost: O(n), n = size of `stmt`.
    fn anywhere_in(stmt: &Stmt) -> bool {
        let mut scan = Self::default();
        walk_stmt(&mut scan, stmt);
        scan.found
    }
}

impl<'ast> Visit<'ast> for HoldsRegex {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if matches!(stmt, Stmt::TokenDecl { .. } | Stmt::RuleDecl { .. }) {
            self.found = true;
        }
        if !self.found {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::RegexLiteral { .. }
            | Expr::MatchRegexTree { .. }
            | Expr::MatchRegex(_)
            | Expr::MatchRegexDynamicAdverbs { .. }
            | Expr::Subst { .. }
            | Expr::NonDestructiveSubst { .. }
            | Expr::Host(_) => self.found = true,
            Expr::Literal(value) if value.as_regex().is_some() => self.found = true,
            _ => {}
        }
        if !self.found {
            walk_expr(self, expr);
        }
    }
}

/// The variables one node or one statement list declares for itself, spelled as
/// a declaration spells them.
#[derive(Default)]
struct Declared {
    names: HashSet<String>,
}

impl Declared {
    /// The parameters of the block or routine `stmt`.
    // Cost: O(p), p = parameters.
    fn by_params_of_stmt(stmt: &Stmt) -> Self {
        let mut declared = Self::default();
        walk_stmt(&mut Params(&mut declared), stmt);
        declared
    }

    /// The parameters of the closure `expr`.
    // Cost: O(p), p = parameters.
    fn by_params_of_expr(expr: &Expr) -> Self {
        let mut declared = Self::default();
        if super::scope_scan::is_code_object(expr) {
            walk_expr(&mut Params(&mut declared), expr);
        }
        declared
    }

    /// The variables the statements of `body` declare in its own scope.
    // Cost: O(n), n = size of `body` outside the blocks nested in it.
    fn by_list(body: &[Stmt]) -> Self {
        let mut declared = Self::default();
        let mut list = OwnDeclarations(&mut declared);
        for stmt in body {
            list.visit_stmt(stmt);
        }
        declared
    }

    // Cost: O(|name|).
    fn add(&mut self, name: &str) {
        let name = name.strip_prefix('$').unwrap_or(name);
        self.names.insert(name.to_string());
    }
}

/// Collects the parameters of the node it is started on, and stops there.
struct Params<'a>(&'a mut Declared);

impl<'ast> Visit<'ast> for Params<'_> {
    fn visit_stmt(&mut self, _stmt: &'ast Stmt) {}
    fn visit_expr(&mut self, _expr: &'ast Expr) {}
    fn visit_stmts(&mut self, _body: &'ast [Stmt]) {}
    fn visit_regex_node(&mut self, _node: &'ast RegexNode) {}

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        if matches!(kind, NameKind::Param | NameKind::BlockParam) {
            self.0.add(name);
        }
    }
}

/// Collects the declarations of one statement list, the blocks nested in it
/// aside.
struct OwnDeclarations<'a>(&'a mut Declared);

impl<'ast> Visit<'ast> for OwnDeclarations<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let crate::ast::sequence!(parts) = stmt {
            for part in parts {
                self.visit_stmt(part);
            }
        } else if !super::scope_scan::is_scope_declaration(stmt) {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !super::scope_scan::is_code_object(expr) {
            walk_expr(self, expr);
        }
    }

    fn visit_stmts(&mut self, _body: &'ast [Stmt]) {}
    fn visit_regex_node(&mut self, _node: &'ast RegexNode) {}

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        if kind == NameKind::VarDecl {
            self.0.add(name);
        }
    }
}
