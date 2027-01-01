//! The AST half of the frame-lexical proof (ADR-0113): which mentions of a
//! candidate routine's name a routine body makes, read off its AST through
//! the typed visitor (ADR-0137). See `frame_lexical_routines.rs`.

use crate::ast::{Expr, ParamDef, Stmt};
use crate::ast_visit::{
    NameKind, Visit, contains_word, walk_expr, walk_param, walk_regex_node, walk_stmt,
};
use crate::regex_tree::RegexNode;
use crate::symbol::Symbol;
use std::collections::{HashMap, HashSet};

/// Names that make the whole body ineligible: they reach a routine by a name
/// computed at run time, or observe the routine as a code object or through
/// the dispatcher.
const REJECT_ALL_NAMES: &[&str] = &[
    "EVAL",
    "EVALFILE",
    "evalbytes",
    "callframe",
    "callframes",
    "samewith",
    "callsame",
    "nextsame",
    "callwith",
    "nextwith",
    "nextcallee",
    "lastcall",
    "?ROUTINE",
    "&?ROUTINE",
];

/// Pseudo-packages that can reach a lexical by name.
const REJECT_ALL_PREFIXES: &[&str] = &[
    "MY::",
    "OUTER::",
    "OUTERS::",
    "CALLER::",
    "CALLERS::",
    "LEXICAL::",
    "UNIT::",
    "DYNAMIC::",
];

#[derive(Default)]
pub(super) struct AstScan {
    pub(super) names: HashSet<String>,
    pub(super) calls: HashMap<String, usize>,
    pub(super) decls: HashMap<String, usize>,
    /// Names read as a code object (`&name`, the `CodeVar` node).
    pub(super) values: HashSet<String>,
    pub(super) rejected: HashSet<String>,
    pub(super) reject_all: bool,
    /// Names the body's own class/role/enum/subset declarations introduce
    /// (an enum's keys included): a `my sub` whose declaration mentions one
    /// resolves its types per call and is not a frame lexical.
    pub(super) local_types: HashSet<String>,
    /// How many parameters enclose the node being visited.
    pub(super) params: usize,
}

impl AstScan {
    // Cost: O(n), n = size of `body`'s AST.
    pub(super) fn scan(&mut self, body: &[Stmt]) {
        let mut collect = LocalTypes::default();
        for stmt in body {
            collect.visit_stmt(stmt);
        }
        self.local_types = collect.names;
        for stmt in body {
            self.visit_stmt(stmt);
        }
    }
}

impl<'ast> Visit<'ast> for AstScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.reject_all {
            return;
        }
        // A package or an `augment` can reach any name, so it disqualifies
        // the body.
        if matches!(stmt, Stmt::Package { .. } | Stmt::AugmentClass { .. }) {
            self.reject_all = true;
            return;
        }
        // A method outlives the call with its class; it reads the routine's
        // `&name` binding (`Compiler::lexsubs_for_methods`).
        if matches!(stmt, Stmt::ClassDecl { .. } | Stmt::RoleDecl { .. }) {
            let named = self.names.iter().filter(|name| stmt_names(stmt, name));
            self.rejected.extend(named.cloned());
        }
        // A lexical type declaration makes a parameter's type constraint
        // resolve differently per call, which the once-per-interpreter
        // derivation could not follow: a `my sub` that MENTIONS one of the
        // body's own types is not a frame lexical, the others are (#16099: a
        // `my sub` beside a `my subset` must stay invisible to a callee's
        // `EVAL`, which only the frame-lexical route guarantees).
        if let Stmt::SubDecl { name, .. } = stmt
            && self.local_types.iter().any(|t| stmt_names(stmt, t))
        {
            self.rejected.insert(name.as_str().to_string());
        }
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.reject_all {
            return;
        }
        // Symbolic and indirect lookups reach a routine by a computed name.
        if matches!(
            expr,
            Expr::IndirectCodeLookup { .. }
                | Expr::IndirectTypeLookup(..)
                | Expr::IndirectTypeLookupTail { .. }
                | Expr::IndirectTypeLookupAssign { .. }
                | Expr::IndirectSymbolBind { .. }
                | Expr::SymbolicDeref { .. }
                | Expr::SymbolicDerefAssign { .. }
                | Expr::PseudoStash(..)
                | Expr::UserRoutineCall { .. }
                | Expr::RoutineMagic
        ) {
            self.reject_all = true;
            return;
        }
        // The body of a `gather` is compiled at run time, without this body's
        // lexical routine table.
        if let Expr::Gather(body) = expr {
            for name in &self.names {
                if body.iter().any(|stmt| stmt_names(stmt, name)) {
                    self.rejected.insert(name.clone());
                }
            }
        }
        walk_expr(self, expr);
    }

    fn visit_param(&mut self, param: &'ast ParamDef) {
        self.params += 1;
        walk_param(self, param);
        self.params -= 1;
    }

    fn visit_name(&mut self, s: &str, kind: NameKind) {
        if self.reject_all {
            return;
        }
        if REJECT_ALL_PREFIXES.iter().any(|p| s.contains(p)) {
            self.reject_all = true;
            return;
        }
        // Source text compiled later (a `s///` replacement, a regex code
        // block's text) can call anything it names.
        if kind == NameKind::Source {
            if REJECT_ALL_NAMES.iter().any(|w| contains_word(s, w)) {
                self.reject_all = true;
                return;
            }
            for name in &self.names {
                if contains_word(s, name) {
                    self.rejected.insert(name.clone());
                }
            }
            return;
        }
        if REJECT_ALL_NAMES.contains(&s) {
            self.reject_all = true;
            return;
        }
        if self.names.contains(s) {
            match kind {
                // A default, `where` or shape expression runs from the
                // binder, which no lexical routine table equips.
                NameKind::Call | NameKind::CodeVar if self.params > 0 => {
                    self.rejected.insert(s.to_string());
                }
                NameKind::Call => *self.calls.entry(s.to_string()).or_default() += 1,
                NameKind::SubDecl => *self.decls.entry(s.to_string()).or_default() += 1,
                NameKind::CodeVar => {
                    self.values.insert(s.to_string());
                }
                // A scalar or sigilless variable of the same name (`$name`
                // is `name` in the AST): a different symbol than `&name`.
                NameKind::Var
                | NameKind::VarDecl
                | NameKind::AssignTarget
                | NameKind::MarkReadonly
                | NameKind::Param => {}
                _ => {
                    self.rejected.insert(s.to_string());
                }
            }
            return;
        }
        // `&name`, `Pkg::name`, `&Pkg::name`: the routine as a code object or
        // by a qualified name.
        let tail = s.rsplit("::").next().unwrap_or(s);
        let tail = tail.strip_prefix('&').unwrap_or(tail);
        if tail != s && self.names.contains(tail) {
            self.rejected.insert(tail.to_string());
        }
    }
}

/// The names the type declarations of a body introduce.
#[derive(Default)]
struct LocalTypes {
    names: HashSet<String>,
}

impl<'ast> Visit<'ast> for LocalTypes {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::ClassDecl { name, .. }
            | Stmt::RoleDecl { name, .. }
            | Stmt::SubsetDecl { name, .. } => {
                self.names.insert(name.as_str().to_string());
            }
            Stmt::EnumDecl { name, variants, .. } => {
                self.names.insert(name.as_str().to_string());
                self.names.extend(variants.iter().map(|(v, _)| v.clone()));
            }
            _ => {}
        }
        walk_stmt(self, stmt);
    }
}

/// Whether the routine that `stmt` declares keeps something from one call to
/// the next: a `state` variable, an anonymous one (`$++`), a `once`.
// Cost: O(n), n = size of `stmt`'s AST, up to the first one.
pub(super) fn declares_stateful_routine(stmt: &Stmt) -> bool {
    struct Find {
        found: bool,
    }
    impl<'ast> Visit<'ast> for Find {
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            self.found |= matches!(stmt, Stmt::VarDecl { is_state: true, .. });
            if !self.found {
                walk_stmt(self, stmt);
            }
        }
        fn visit_expr(&mut self, expr: &'ast Expr) {
            self.found |= matches!(expr, Expr::Once { .. });
            if !self.found {
                walk_expr(self, expr);
            }
        }
        fn visit_name(&mut self, s: &str, _: NameKind) {
            self.found |= s
                .trim_start_matches(['$', '@', '%', '&'])
                .starts_with("__ANON_");
        }
    }
    let mut find = Find { found: false };
    if matches!(stmt, Stmt::SubDecl { .. }) {
        find.visit_stmt(stmt);
    }
    find.found
}

/// Whether `stmt` names `sym` at all — as a call, a variable, a type, a
/// method, by a qualified name or in source text compiled later. String
/// literals do not count.
// Cost: O(n), n = size of `stmt`'s AST.
pub(super) fn stmt_names(stmt: &Stmt, sym: &str) -> bool {
    struct Find<'a> {
        sym: &'a str,
        found: bool,
    }
    impl<'ast> Visit<'ast> for Find<'_> {
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            if !self.found {
                walk_stmt(self, stmt);
            }
        }
        fn visit_expr(&mut self, expr: &'ast Expr) {
            if !self.found {
                walk_expr(self, expr);
            }
        }
        fn visit_name(&mut self, s: &str, kind: NameKind) {
            let tail = s.rsplit("::").next().unwrap_or(s);
            let tail = tail.strip_prefix('&').unwrap_or(tail);
            self.found |= s == self.sym
                || tail == self.sym
                || (kind == NameKind::Source && contains_word(s, self.sym));
        }
    }
    let mut find = Find { sym, found: false };
    find.visit_stmt(stmt);
    find.found
}

/// The routines of a body that code other than its closures, methods and
/// regexes names: a `subset`'s `where` or an `s///` replacement is compiled
/// apart and looks a routine up by name whenever it runs, so a `&name` binding
/// does not serve it.
pub(super) struct NamedApart<'a> {
    names: &'a [Symbol],
    pub(super) found: HashSet<Symbol>,
    /// Inside a regex, whose literal holds the bindings its code calls
    /// (`Compiler::regex_code_routine_captures`).
    in_regex: bool,
    /// Inside a named routine, which calls the routines around it by name: a
    /// regex there holds no binding of them.
    in_routine: bool,
}

impl<'a> NamedApart<'a> {
    pub(super) fn of(names: &'a [Symbol]) -> Self {
        NamedApart {
            names,
            found: HashSet::new(),
            in_regex: false,
            in_routine: false,
        }
    }

    fn note(&mut self, mentions: impl Fn(&str) -> bool) {
        let all = REJECT_ALL_NAMES.iter().any(|word| mentions(word));
        let named = self
            .names
            .iter()
            .filter(|name| all || (!self.in_regex && mentions(name.as_str())));
        self.found.extend(named.copied());
    }
}

impl<'ast> Visit<'ast> for NamedApart<'_> {
    // Cost: O(n * r) in a type declaration, n = its size, r = the routines.
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if matches!(
            stmt,
            Stmt::SubsetDecl { .. }
                | Stmt::AugmentClass { .. }
                | Stmt::Package { .. }
                | Stmt::TokenDecl { .. }
                | Stmt::RuleDecl { .. }
        ) {
            self.note(|word| stmt_names(stmt, word));
            return;
        }
        // The methods, attribute defaults and rules of a class or role hold
        // the bindings.
        if let Stmt::ClassDecl { body, .. } | Stmt::RoleDecl { body, .. } = stmt {
            for member in crate::ast::scope_members(body) {
                if !matches!(
                    member,
                    Stmt::MethodDecl { .. }
                        | Stmt::HasDecl { .. }
                        | Stmt::TokenDecl { .. }
                        | Stmt::RuleDecl { .. }
                ) {
                    self.note(|word| stmt_names(member, word));
                }
            }
            return;
        }
        let outside = self.in_routine;
        self.in_routine |= matches!(stmt, Stmt::SubDecl { .. });
        walk_stmt(self, stmt);
        self.in_routine = outside;
    }

    fn visit_regex_node(&mut self, node: &'ast RegexNode) {
        let outside = std::mem::replace(&mut self.in_regex, !self.in_routine);
        walk_regex_node(self, node);
        self.in_regex = outside;
    }

    fn visit_name(&mut self, s: &str, kind: NameKind) {
        if kind == NameKind::Source {
            self.note(|word| contains_word(s, word));
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse(src: &str) -> Vec<Stmt> {
        crate::parser::parse_program(src).expect("parse").0
    }

    fn scan(src: &str, name: &str) -> AstScan {
        let mut s = AstScan {
            names: [name.to_string()].into_iter().collect(),
            ..AstScan::default()
        };
        s.scan(&parse(src));
        s
    }

    #[test]
    fn string_literal_naming_a_reject_word_does_not_reject_all() {
        let s = scan(r#"my sub f() { 1 }; say "EVAL"; say 'samewith'; f()"#, "f");
        assert!(!s.reject_all);
        assert_eq!(s.calls.get("f"), Some(&1));
        assert_eq!(s.decls.get("f"), Some(&1));
    }

    #[test]
    fn a_call_to_eval_rejects_all() {
        assert!(scan(r#"my sub f() { 1 }; EVAL "f()""#, "f").reject_all);
    }

    #[test]
    fn a_string_literal_with_the_routine_name_is_not_a_mention() {
        let s = scan(r#"my sub f() { 1 }; say "f"; f()"#, "f");
        assert!(s.rejected.is_empty());
    }

    #[test]
    fn a_qualified_or_code_object_mention_is_recorded() {
        let s = scan("my sub f() { 1 }; say &f; f()", "f");
        assert!(s.values.contains("f"));
        let s = scan("my sub f() { 1 }; say $x.f; f()", "f");
        assert!(s.rejected.contains("f"));
    }

    #[test]
    fn stmt_names_ignores_string_literals() {
        let names = |src: &str| parse(src).iter().any(|s| stmt_names(s, "g"));
        assert!(!names(r#"say "g""#));
        assert!(names("g()"));
        assert!(names("say &Foo::g"));
    }
}
