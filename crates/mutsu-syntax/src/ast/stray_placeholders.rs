//! Placeholders no signature can take, found over a whole unit: rakudo rejects
//! them at compile time, whether the construct sits in the mainline or in a
//! routine.
//!
//! `@_` and `%_` are variables once the code around has read them: rakudo
//! declares the implicit slurpy of a routine or block at its first read, so
//! `sub f { my $n = @_; do { @_ } }` reads `f`'s in the `do`, and
//! `sub f { do { @_ } }` is an error. A method declares `%_` whether it reads
//! it or not. Both are lexicals, so a routine declared after the read sees them
//! too. The walk follows the source order and
//! carries which of the two are declared at each point.

use super::placeholder_kind::{is_blockless_prefix, start_block_body};
use super::placeholders::is_implicit_placeholder_block;
use super::scope_scan::{is_code_object, is_scope_declaration};
use super::{Expr, ParamDef, RoutineDeclarator, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmt};

/// A placeholder in a body that cannot take it.
#[derive(Debug, PartialEq, Eq)]
pub enum StrayPlaceholder {
    /// In a `do`/`try`/`once`/`gather` block, which has no signature.
    Block(String),
    /// In a pointy block, whose signature is written out.
    Signature(String),
}

/// Whether `@_` / `%_` is a variable at the current point.
#[derive(Clone, Copy, Default)]
struct Declared {
    array: bool,
    hash: bool,
}

impl Declared {
    // Cost: O(p), p = parameters.
    fn add_params(&mut self, defs: &[ParamDef]) {
        self.array |= defs.iter().any(|pd| pd.name == "@_");
        self.hash |= defs.iter().any(|pd| pd.name == "%_");
    }

    fn has(self, placeholder: &str) -> bool {
        placeholder == "@_" && self.array || placeholder == "%_" && self.hash
    }
}

#[derive(Default)]
struct StrayFinder {
    declared: Declared,
    found: Option<StrayPlaceholder>,
}

impl StrayFinder {
    /// The first placeholder directly in `body` that is not a variable.
    // Cost: O(n), n = size of the body's own placeholder scope.
    fn first_in(&self, body: &[Stmt]) -> Option<String> {
        super::collect_unattached_placeholders(body)
            .into_iter()
            .find(|ph| !self.declared.has(ph))
    }

    /// Walk a nested scope: what it declares ends with it.
    fn nested(&mut self, declared: Declared, walk: impl FnOnce(&mut Self)) {
        let outer = std::mem::replace(&mut self.declared, declared);
        walk(self);
        self.declared = outer;
    }
}

impl<'ast> Visit<'ast> for StrayFinder {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found.is_some() {
            return;
        }
        let start = match expr {
            Expr::Call { name, args, .. } if *name == crate::sym!("start") && args.len() == 1 => {
                start_block_body(&args[0])
            }
            _ => None,
        };
        match start {
            Some((body, false)) => {
                crate::ast_visit::walk_stmts(self, body);
                return;
            }
            Some((body, true)) => self.found = self.first_in(body).map(StrayPlaceholder::Block),
            None => {}
        }
        match expr {
            _ if self.found.is_some() => {}
            _ if is_blockless_prefix(expr) => walk_expr(self, expr),
            Expr::DoBlock {
                body,
                origin: super::DoBlockOrigin::SourceBlock,
                ..
            }
            | Expr::Try { body, .. }
            | Expr::Once { body }
            | Expr::Gather(body) => {
                self.found = self.first_in(body).map(StrayPlaceholder::Block);
                self.nested(self.declared, |v| walk_expr(v, expr));
            }
            Expr::Lambda {
                body,
                is_whatever_code: false,
                ..
            } => {
                self.found = self.pointy(body);
                self.nested(self.declared, |v| walk_expr(v, expr));
            }
            Expr::AnonSubParams {
                param_defs,
                body,
                is_whatever_code: false,
                declarator,
                ..
            } => {
                let mut inner = self.declared;
                inner.hash |= matches!(
                    declarator,
                    RoutineDeclarator::Method | RoutineDeclarator::Submethod
                );
                if !is_implicit_placeholder_block(expr) {
                    inner.add_params(param_defs);
                    if matches!(
                        declarator,
                        RoutineDeclarator::Block | RoutineDeclarator::PointyBlock
                    ) {
                        self.nested(inner, |v| v.found = v.pointy(body));
                    }
                }
                self.nested(inner, |v| walk_expr(v, expr));
            }
            _ if is_code_object(expr) => self.nested(self.declared, |v| walk_expr(v, expr)),
            _ => walk_expr(self, expr),
        }
    }

    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found.is_some() {
            return;
        }
        match stmt {
            Stmt::SubDecl { param_defs, .. } => {
                let mut inner = self.declared;
                inner.add_params(param_defs);
                self.nested(inner, |v| walk_stmt(v, stmt));
            }
            Stmt::MethodDecl { param_defs, .. } => {
                let mut inner = self.declared;
                inner.hash = true;
                inner.add_params(param_defs);
                self.nested(inner, |v| walk_stmt(v, stmt));
            }
            // A regex is a method, and an attribute's initializer runs as one.
            Stmt::TokenDecl { .. } | Stmt::RuleDecl { .. } | Stmt::HasDecl { .. } => {
                let mut inner = self.declared;
                inner.hash = true;
                self.nested(inner, |v| walk_stmt(v, stmt));
            }
            _ if is_scope_declaration(stmt) => {
                self.nested(self.declared, |v| walk_stmt(v, stmt));
            }
            _ => self.visit_body_stmt(stmt),
        }
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        match kind {
            _ if name != "_" => {}
            NameKind::ArrayVar => self.declared.array = true,
            NameKind::HashVar => self.declared.hash = true,
            _ => {}
        }
    }
}

impl StrayFinder {
    // Cost: O(n), n = size of the body's own placeholder scope.
    fn pointy(&self, body: &[Stmt]) -> Option<StrayPlaceholder> {
        // The parser refuses `$^a` in a pointy block itself.
        self.first_in(body)
            .filter(|ph| matches!(ph.as_str(), "@_" | "%_"))
            .map(StrayPlaceholder::Signature)
    }

    /// A statement with a block body: its header is read in this scope, its
    /// body in one of its own.
    // Cost: O(n), n = size of the statement.
    fn visit_body_stmt(&mut self, stmt: &Stmt) {
        if !super::placeholders::has_block_body(stmt)
            || super::placeholder_kind::placeholder_body_kind(stmt)
                == super::placeholder_kind::PlaceholderBodyKind::Transparent
        {
            walk_stmt(self, stmt);
            return;
        }
        super::scope_scan::walk_control_header(self, stmt);
        if let Some(body) = pointy_control_body(stmt) {
            self.found = self.pointy(body);
        }
        self.nested(self.declared, |v| walk_stmt(v, stmt));
    }
}

/// The body of a control statement written with a pointy block.
// Cost: O(1).
fn pointy_control_body(stmt: &Stmt) -> Option<&[Stmt]> {
    match stmt.peel_parsed() {
        Stmt::For {
            param,
            params,
            explicit_zero_params,
            body,
            ..
        } if param.is_some() || !params.is_empty() || *explicit_zero_params => Some(body),
        Stmt::If {
            binding_var: Some(_),
            then_branch,
            ..
        } => Some(then_branch),
        _ => None,
    }
}

/// The first placeholder in `stmts` that no signature can take, or `None`.
// Cost: O(n·d), n = size of `stmts`' subtree, d = depth of nested headers and
// signature-less blocks.
pub fn find_stray_placeholder(stmts: &[Stmt]) -> Option<StrayPlaceholder> {
    let mut finder = StrayFinder::default();
    for stmt in stmts {
        finder.visit_stmt(stmt);
    }
    finder.found
}

#[cfg(test)]
mod tests {
    use super::*;

    fn stray(src: &str) -> Option<StrayPlaceholder> {
        find_stray_placeholder(&crate::parser::parse_program(src).expect("parse").0)
    }

    #[test]
    fn a_read_before_the_block_declares_the_slurpy() {
        let block = |ph: &str| Some(StrayPlaceholder::Block(ph.to_string()));
        assert_eq!(stray("sub f { do { @_ } }"), block("@_"));
        assert_eq!(stray("sub f { my $n = @_; do { @_ } }"), None);
        assert_eq!(stray("sub f { do { $^a } }"), block("$^a"));
        assert_eq!(stray("sub f { try @_.elems }"), None);
        assert_eq!(stray("sub f(*@_) { gather { take @_ } }"), None);
        assert_eq!(stray("sub f { if 1 { @_ }; try { @_ } }"), block("@_"));
        assert_eq!(stray("sub f { start { @_ } }"), block("@_"));
        assert_eq!(stray("sub f { start @_.elems }"), None);
    }

    #[test]
    fn a_pointy_block_reads_the_slurpy_around_it() {
        let pointy = Some(StrayPlaceholder::Signature("@_".to_string()));
        assert_eq!(stray("sub f { -> $x { @_[$x] } }"), pointy);
        assert_eq!(stray("sub f { my $n = @_; -> $x { @_[$x] } }"), None);
        assert_eq!(stray("sub f { my $n = @_; -> { @_[0] } }"), None);
        assert_eq!(stray("sub f { my $n = @_; sub g { -> $x { @_ } } }"), None);
        assert_eq!(stray("for 1 -> $x { @_ }"), pointy);
    }

    #[test]
    fn a_method_declares_the_named_slurpy() {
        let pointy = Some(StrayPlaceholder::Signature("%_".to_string()));
        assert_eq!(stray("-> $x { %_ }"), pointy);
        assert_eq!(stray("sub f { -> $x { %_ } }"), pointy);
        assert_eq!(stray("class C { method m { -> $x { %_ } } }"), None);
        assert_eq!(stray("class C { method m { sub g { do { %_ } } } }"), None);
        assert_eq!(stray("class C { has $.a = -> $x { %_ } }"), None);
        assert_eq!(stray("my $m = method { do { %_ } }"), None);
        assert_eq!(
            stray("sub f { do { %_ } }"),
            Some(StrayPlaceholder::Block("%_".to_string()))
        );
    }
}
