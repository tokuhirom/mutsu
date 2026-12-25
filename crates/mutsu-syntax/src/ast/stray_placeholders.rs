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

use super::block_slurpies::{BlockSlurpies, key};
use super::parsed::{BlockParams, OuterArgs, ParsedBlock, ParsedStmt, RoutineSite};
use super::placeholder_kind::{is_blockless_prefix, start_block_body};
use super::placeholders::is_implicit_placeholder_block;
use super::scope_scan::{is_code_object, is_scope_declaration};
use super::{Expr, ParamDef, RoutineDeclarator, SrcSpan, Stmt};
use crate::ast_visit::{NameKind, Visit, VisitMut, walk_expr, walk_stmt};

/// A placeholder in a body that cannot take it.
#[derive(Debug, PartialEq, Eq)]
pub enum StrayPlaceholder {
    /// In a `do`/`try`/`once`/`gather` block, which has no signature.
    Block(String),
    /// In a pointy block or a method whose signature is written out.
    Signature(String),
    /// In a method without a signature, which never takes a placeholder.
    Method {
        placeholder: String,
        name: String,
        submethod: bool,
    },
    /// `@_` in the initializer of an attribute.
    Attribute(String),
}

impl StrayPlaceholder {
    /// The exception class, the placeholder and the message rakudo refuses
    /// the program with.
    // Cost: O(1).
    pub fn into_error(self) -> (&'static str, String, String) {
        match self {
            StrayPlaceholder::Block(ph) => {
                let message = format!(
                    "Placeholder variable '{ph}' may not be used here because the surrounding \
                     block does not take a signature."
                );
                ("X::Placeholder::Block", ph, message)
            }
            StrayPlaceholder::Signature(ph) => {
                let message =
                    format!("Placeholder variable '{ph}' cannot override existing signature");
                ("X::Signature::Placeholder", ph, message)
            }
            StrayPlaceholder::Method {
                placeholder: ph,
                name,
                submethod,
            } => {
                let declarator = if submethod { "submethod" } else { "method" };
                let param = ph.replace(['^', ':'], "");
                let message = format!(
                    "Placeholder variables (eg. {ph}) cannot be used in a method.\n\
                     Please specify an explicit signature, like {declarator} {name} ({param}) {{ ... }}"
                );
                ("X::AdHoc", ph, message)
            }
            StrayPlaceholder::Attribute(ph) => {
                let message =
                    format!("Cannot use placeholder parameter {ph} in an attribute initializer");
                ("X::Placeholder::Attribute", ph, message)
            }
        }
    }
}

/// Whether `@_` / `%_` is a variable at the current point.
type Declared = OuterArgs;

impl Declared {
    // Cost: O(p), p = parameters.
    fn add_params(&mut self, defs: &[ParamDef]) {
        self.array |= defs.iter().any(|pd| pd.name == "@_");
        self.hash |= defs.iter().any(|pd| pd.name == "%_");
    }

    /// The `-> @_` / `-> %_` a control statement binds its block's value to.
    // Cost: O(p), p = parameters.
    fn add_control_params(&mut self, stmt: &Stmt) {
        let mut add = |name: &str| {
            self.array |= name == "@_";
            self.hash |= name == "%_";
        };
        match stmt.peel_parsed() {
            Stmt::For { param, params, .. } => {
                param.iter().chain(params).for_each(|name| add(name));
            }
            Stmt::If {
                binding_var: Some(name),
                ..
            } => add(name),
            _ => {}
        }
    }

    fn has(self, placeholder: &str) -> bool {
        placeholder == "@_" && self.array || placeholder == "%_" && self.hash
    }
}

#[derive(Default)]
struct StrayFinder {
    declared: Declared,
    found: Option<StrayPlaceholder>,
    /// Whether `declared.hash` is the `%_` of a method that has not read it
    /// yet: a routine that reads `%_` itself then takes its own.
    method_hash_unread: bool,
    /// The routines without parameters declared where `@_` or `%_` is a
    /// variable.
    routines: Vec<(RoutineSite, OuterArgs)>,
    /// With `Some`, only look for the blocks that take `@_` / `%_` themselves:
    /// no placeholder is refused, and the walk goes to the end.
    blocks: Option<BlockSlurpies>,
}

impl StrayFinder {
    /// The first placeholder directly in `body` that is not a variable.
    // Cost: O(n), n = size of the body's own placeholder scope.
    fn first_in(&self, body: &[Stmt]) -> Option<String> {
        super::collect_unattached_placeholders(body)
            .into_iter()
            .find(|ph| !self.declared.has(ph))
    }

    /// Whether a stray placeholder ends the walk.
    // Cost: O(1).
    fn stopped(&mut self) -> bool {
        if self.blocks.is_some() {
            self.found = None;
        }
        self.found.is_some()
    }

    /// Record the slurpies the block `at`, without a written signature, takes
    /// itself.
    // Cost: O(n), n = size of the body's own placeholder scope.
    fn note_block(&mut self, at: usize, body: &[Stmt]) {
        let Some(blocks) = &mut self.blocks else {
            return;
        };
        let reads = super::collect_unattached_placeholders(body);
        let own = OuterArgs {
            array: !self.declared.array && reads.iter().any(|ph| ph == "@_"),
            hash: !self.declared.hash && reads.iter().any(|ph| ph == "%_"),
        };
        if own.array || own.hash {
            blocks.insert(at, own);
        }
    }

    /// The blocks of a statement the parser keeps in its source shape, each in a
    /// scope of its own.
    // Cost: O(n), n = size of the statement.
    fn visit_parsed_blocks(&mut self, node: &ParsedStmt) {
        super::scope_scan::walk_parsed_header(self, node);
        for block in node.blocks() {
            let mut inner = self.declared;
            match &block.params {
                BlockParams::None => self.note_block(key::<ParsedBlock>(block), &block.body),
                BlockParams::List(defs) => inner.add_params(defs),
                BlockParams::Topic { def, .. } => {
                    inner.add_params(def.as_deref().map_or(&[], std::slice::from_ref));
                }
            }
            self.nested(inner, |v| crate::ast_visit::walk_stmts(v, &block.body));
        }
    }

    /// Walk a nested scope: what it declares ends with it.
    fn nested(&mut self, declared: Declared, walk: impl FnOnce(&mut Self)) {
        let outer = std::mem::replace(&mut self.declared, declared);
        let unread = self.method_hash_unread;
        walk(self);
        self.method_hash_unread = unread;
        self.declared = outer;
    }
}

impl<'ast> Visit<'ast> for StrayFinder {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.stopped() {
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
            _ if self.stopped() => {}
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
        if self.stopped() {
            return;
        }
        match stmt {
            Stmt::SubDecl {
                params,
                param_defs,
                spans,
                body,
                ..
            } => {
                let mut inner = self.declared;
                if let Some(spans) = spans
                    && params.is_empty()
                    && param_defs.is_empty()
                    && (inner.array || inner.hash)
                {
                    let mut outer = inner;
                    outer.hash &= !self.method_hash_unread
                        || !super::collect_unattached_placeholders(body)
                            .iter()
                            .any(|ph| ph == "%_");
                    self.routines.push((spans.site, outer));
                }
                inner.add_params(param_defs);
                let own_hash = param_defs.iter().any(|pd| pd.name == "%_");
                self.nested(inner, |v| {
                    v.method_hash_unread &= !own_hash;
                    walk_stmt(v, stmt);
                });
            }
            Stmt::MethodDecl {
                name,
                param_defs,
                body,
                is_submethod,
                spans,
                ..
            } => {
                let mut inner = self.declared;
                inner.hash = true;
                inner.add_params(param_defs);
                let explicit = !param_defs.is_empty()
                    || spans.as_ref().is_some_and(|s| s.signature != SrcSpan::NONE);
                self.nested(inner, |v| {
                    v.found = v.first_in(body).map(|placeholder| {
                        if explicit {
                            StrayPlaceholder::Signature(placeholder)
                        } else {
                            StrayPlaceholder::Method {
                                placeholder,
                                name: name.resolve(),
                                submethod: *is_submethod,
                            }
                        }
                    });
                });
                let unread = !param_defs.iter().any(|pd| pd.name == "%_");
                self.nested(inner, |v| {
                    v.method_hash_unread = unread;
                    walk_stmt(v, stmt);
                });
            }
            // A regex is a method, and an attribute's initializer runs as one.
            Stmt::TokenDecl { .. } | Stmt::RuleDecl { .. } | Stmt::HasDecl { .. } => {
                let mut inner = self.declared;
                inner.hash = true;
                if let Stmt::HasDecl {
                    default: Some(default),
                    ..
                } = stmt
                {
                    self.found = super::collect_unattached_placeholders(std::slice::from_ref(
                        &Stmt::Expr(default.clone()),
                    ))
                    .into_iter()
                    .find(|ph| !inner.has(ph))
                    .map(StrayPlaceholder::Attribute);
                }
                self.nested(inner, |v| walk_stmt(v, stmt));
            }
            // `with X -> %_` declares the variable ahead of its block's body.
            Stmt::VarDecl { name, .. } if matches!(name.as_str(), "@_" | "%_") => {
                walk_stmt(self, stmt);
                self.declared.array |= name == "@_";
                self.declared.hash |= name == "%_";
            }
            _ if is_scope_declaration(stmt) => {
                self.nested(self.declared, |v| walk_stmt(v, stmt));
            }
            _ => self.visit_body_stmt(stmt),
        }
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        match (name, kind) {
            ("_", NameKind::ArrayVar) | ("@_", NameKind::AssignTarget | NameKind::TempTarget) => {
                self.declared.array = true;
            }
            ("_", NameKind::HashVar) | ("%_", NameKind::AssignTarget | NameKind::TempTarget) => {
                self.declared.hash = true;
                self.method_hash_unread = false;
            }
            _ => {}
        }
    }
}

impl StrayFinder {
    // Cost: O(n), n = size of the body's own placeholder scope.
    fn pointy(&self, body: &[Stmt]) -> Option<StrayPlaceholder> {
        // `with X -> @_` and `block_slurpies` declare the variable in the body.
        let declares = |name: &str| super::implicit_args::declares_args(body, name);
        // The parser refuses `$^a` in a pointy block itself.
        super::collect_unattached_placeholders(body)
            .into_iter()
            .find(|ph| !self.declared.has(ph) && !declares(ph))
            .filter(|ph| matches!(ph.as_str(), "@_" | "%_"))
            .map(StrayPlaceholder::Signature)
    }

    /// A statement with a block body: its header is read in this scope, its
    /// body in one of its own.
    // ast-walkers: allow -- it goes on through the visitor, and calls itself
    // only for the statement a parsed `for` wraps.
    // Cost: O(n), n = size of the statement.
    fn visit_body_stmt(&mut self, stmt: &Stmt) {
        if !super::placeholders::has_block_body(stmt)
            || super::placeholder_kind::placeholder_body_kind(stmt)
                == super::placeholder_kind::PlaceholderBodyKind::Transparent
        {
            walk_stmt(self, stmt);
            return;
        }
        if self.blocks.is_some()
            && let Stmt::Ast(node) = stmt
        {
            if let ParsedStmt::For { stmt, .. } = node.as_ref() {
                return self.visit_body_stmt(stmt);
            }
            if !node.blocks().is_empty() {
                return self.visit_parsed_blocks(node);
            }
        }
        super::scope_scan::walk_control_header(self, stmt);
        match stmt {
            Stmt::For {
                param,
                params,
                explicit_zero_params: false,
                body,
                ..
            } if params.is_empty() && param.as_ref().is_none_or(|p| p.starts_with('^')) => {
                self.note_block(key(stmt), body);
            }
            Stmt::Whenever { params, body, .. } if params.is_empty() => {
                self.note_block(key(stmt), body);
            }
            _ => {}
        }
        let mut inner = self.declared;
        let pointy = pointy_control_body(stmt);
        if pointy.is_some() {
            inner.add_control_params(stmt);
        }
        self.nested(inner, |v| {
            if let Some(body) = pointy {
                v.found = v.pointy(body);
            }
            walk_stmt(v, stmt);
        });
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

/// The blocks of `stmts`' control statements that take the `@_` / `%_` they
/// read themselves.
// Cost: O(n·d), as `find_stray_placeholder`.
pub(super) fn block_slurpies(stmts: &[Stmt]) -> BlockSlurpies {
    let mut finder = StrayFinder {
        blocks: Some(BlockSlurpies::default()),
        ..Default::default()
    };
    crate::ast_visit::walk_stmts(&mut finder, stmts);
    finder.blocks.unwrap_or_default()
}

/// Record on each routine declared without parameters the `@_` / `%_` of the
/// code around it (`RoutineSpans::outer_args`). A unit with a stray
/// placeholder is left alone: it does not compile.
// Cost: that of `find_stray_placeholder`; O(n) when nothing is recorded.
pub fn mark_outer_args(stmts: &mut [Stmt]) {
    struct Marker(std::collections::HashMap<u64, OuterArgs>);
    impl VisitMut for Marker {
        fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
            if let Stmt::SubDecl {
                spans: Some(spans), ..
            } = stmt
                && let Some(outer) = self.0.get(&spans.site.0)
            {
                spans.outer_args = *outer;
            }
            crate::ast_visit::walk_stmt_mut(self, stmt);
        }
    }
    let mut finder = StrayFinder::default();
    for stmt in stmts.iter() {
        finder.visit_stmt(stmt);
    }
    if finder.found.is_some() || finder.routines.is_empty() {
        return;
    }
    let sites = finder
        .routines
        .into_iter()
        .filter(|(site, _)| site.0 != 0)
        .map(|(site, outer)| (site.0, outer))
        .collect();
    crate::ast_visit::walk_stmts_mut(&mut Marker(sites), stmts);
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
        assert_eq!(stray("for [1], [2] -> @_ { @_.map(-> $x { @_ }) }"), None);
        assert_eq!(stray("with [1] -> @_ { do { @_ } }"), None);
        assert_eq!(stray("with {} -> %_ { do { %_ } }"), None);
        assert_eq!(stray("if [1] -> @_ { @_ }; -> { @_ }"), pointy);
    }

    #[test]
    fn a_method_takes_no_placeholder() {
        let method = |ph: &str| {
            Some(StrayPlaceholder::Method {
                placeholder: ph.to_string(),
                name: "m".to_string(),
                submethod: false,
            })
        };
        assert_eq!(stray("class C { method m { @_ } }"), method("@_"));
        assert_eq!(stray("role R { method m { $^a } }"), method("$^a"));
        assert_eq!(stray("sub f { class C { method m { @_ } } }"), method("@_"));
        assert_eq!(stray("sub f(*@_) { class C { method m { @_ } } }"), None);
        assert_eq!(stray("class C { method m { { @_ }() } }"), None);
        assert_eq!(stray("class C { method m { %_ } }"), None);
        assert_eq!(stray("class C { method m(*@_) { @_ } }"), None);
        assert_eq!(
            stray("class C { method m() { @_ } }"),
            Some(StrayPlaceholder::Signature("@_".to_string()))
        );
    }

    #[test]
    fn an_attribute_initializer_reads_the_slurpy_around_the_class() {
        assert_eq!(
            stray("class C { has $.a = @_[0] }"),
            Some(StrayPlaceholder::Attribute("@_".to_string()))
        );
        assert_eq!(stray("sub f(*@_) { class C { has $.a = @_[0] } }"), None);
        assert_eq!(stray("class C { has $.a = { @_[0] } }"), None);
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
