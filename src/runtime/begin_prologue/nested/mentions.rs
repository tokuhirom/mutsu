//! Every name a piece of code mentions, for the types a lifted BEGIN needs
//! (ADR-0134, slice 2; [`super::decls`]).

use crate::ast::{Expr, PhaserKind, Stmt};
use crate::ast_visit::{NameKind, Visit, contains_word, walk_expr, walk_stmt};

/// Every name some code mentions, and whether it can reach a name the scan
/// cannot list.
#[derive(Default)]
pub(super) struct Mentions {
    pub(super) names: Vec<(String, NameKind)>,
    /// A symbolic lookup or a pseudo-package (`::($name)`, `MY::{...}`).
    pub(super) symbolic: bool,
    /// The terms a `MY::name` lookup of a literal sigilless name reads
    /// (`MY::helper()`): the entry `name` of the lexical scopes, never the
    /// routine `&name` (#20166). Not a symbolic lookup: what it finds is the
    /// term the scopes bind, if any.
    pub(super) my_terms: Vec<String>,
    /// A `BEGIN` of its own.
    pub(super) has_begin: bool,
    /// It may change a type through its metaobject (`K.^add_method(...)`,
    /// `K.HOW`, `augment`).
    pub(super) changes_type: bool,
    /// The types it may change by a metamethod called on the type's bare
    /// name (`K.^add_method(...)`), when `changes_type` comes only from
    /// those (`changes_unnamed_type` is false).
    pub(super) changed_types: Vec<String>,
    /// It may change a type it does not name directly: `augment`, `.HOW`, a
    /// metamethod on another expression, or an unreadable `EVAL`.
    pub(super) changes_unnamed_type: bool,
    /// The names the code mentions itself, outside the source text of an
    /// `EVAL` it runs: an `EVAL` compiles that text when it runs, so a name in
    /// it is the one the scope provides then (ADR-20414 A2).
    pub(super) direct: rustc_hash::FxHashSet<String>,
    /// Whether the code itself, outside an `EVAL`'s text, may change a type
    /// (`changes_type` without what the `EVAL`s do).
    pub(super) direct_changes_type: bool,
    /// [`Mentions::changes_unnamed_type`] outside an `EVAL`'s text.
    pub(super) direct_changes_unnamed_type: bool,
    /// [`Mentions::changed_types`] outside an `EVAL`'s text.
    pub(super) direct_changed_types: Vec<String>,
    /// It runs an `EVAL` whose text the scan cannot read (not a literal, or
    /// one that does not parse alone): that text may name anything.
    pub(super) unreadable_eval: bool,
}

/// The metamethods that only read a type. Any other may change it.
const READ_ONLY_METAMETHODS: &[&str] = &[
    "name",
    "shortname",
    "mro",
    "can",
    "isa",
    "does",
    "lookup",
    "find_method",
    "methods",
    "attributes",
    "roles",
    "parents",
    "ver",
    "auth",
    "api",
    "archetypes",
    "is_composed",
    "enum_values",
    "enum_value_list",
];

impl Mentions {
    /// Whether the code reads a bare word.
    // Cost: O(n), n = the names.
    pub(super) fn has_terms(&self) -> bool {
        self.names.iter().any(|(_, kind)| matches!(kind, NameKind::Term))
    }
}

impl<'ast> Visit<'ast> for Mentions {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        self.has_begin |= matches!(
            stmt,
            Stmt::Phaser {
                kind: PhaserKind::Begin,
                ..
            }
        );
        if matches!(stmt, Stmt::AugmentClass { .. }) {
            self.changes_type = true;
            self.changes_unnamed_type = true;
            self.direct_changes_type = true;
            self.direct_changes_unnamed_type = true;
        }
        if let Stmt::Call { name, args, .. } = stmt {
            let source = match args.as_slice() {
                [crate::ast::CallArg::Positional(arg)] => literal_str(arg),
                _ => None,
            };
            self.note_call(name.as_str(), source);
        }
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        self.has_begin |= matches!(
            expr,
            Expr::PhaserExpr {
                kind: PhaserKind::Begin,
                ..
            }
        );
        if let Expr::MethodCall {
            target,
            name,
            args,
            modifier,
            ..
        } = expr
        {
            let name = name.resolve();
            let meta = *modifier == Some('^') && !READ_ONLY_METAMETHODS.contains(&name.as_str());
            if name == "HOW" || meta {
                self.changes_type = true;
                self.direct_changes_type = true;
                match target.as_ref() {
                    Expr::BareWord(ty) if meta => {
                        if !self.changed_types.contains(ty) {
                            self.changed_types.push(ty.clone());
                        }
                        if !self.direct_changed_types.contains(ty) {
                            self.direct_changed_types.push(ty.clone());
                        }
                    }
                    _ => {
                        self.changes_unnamed_type = true;
                        self.direct_changes_unnamed_type = true;
                    }
                }
            }
            if modifier.is_none() {
                // `q[...].EVAL`
                let source = args.is_empty().then(|| literal_str(target)).flatten();
                self.note_call(name.as_str(), source);
            }
        }
        if let Expr::Call { name, args, .. } = expr {
            let source = match args.as_slice() {
                [arg] => literal_str(arg),
                _ => None,
            };
            self.note_call(name.as_str(), source);
        }
        // `&::('helper')` of a literal plain name is `&helper` found at run
        // time: the same routine, as no declaration can come between.
        if let Some(name) = literal_code_lookup(expr) {
            self.visit_name(&name, NameKind::CodeVar);
            return;
        }
        if let Some(name) = my_term_lookup(expr) {
            if !self.my_terms.contains(&name) {
                self.my_terms.push(name);
            }
            return;
        }
        walk_expr(self, expr);
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        self.symbolic |= kind == NameKind::Symbolic;
        self.direct.insert(name.to_string());
        self.names.push((name.to_string(), kind));
    }
}

/// Whether `body` reads or writes an attribute by its private name (`$!x`,
/// `@!l`) outside a type it declares itself: a method literal in a class body,
/// which belongs to that class.
// Cost: O(n), n = size of `body`.
pub(super) fn reads_outer_attribute(body: &[Stmt]) -> bool {
    #[derive(Default)]
    struct Attributes(bool);
    impl<'ast> Visit<'ast> for Attributes {
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            if !matches!(
                stmt,
                Stmt::ClassDecl { .. } | Stmt::RoleDecl { .. } | Stmt::AugmentClass { .. }
            ) {
                walk_stmt(self, stmt);
            }
        }
        fn visit_name(&mut self, name: &str, kind: NameKind) {
            let variable = matches!(
                kind,
                NameKind::Var | NameKind::ArrayVar | NameKind::HashVar | NameKind::AssignTarget
            );
            self.0 |= variable
                && name
                    .trim_start_matches(['$', '@', '%', '&'])
                    .strip_prefix('!')
                    .is_some_and(|rest| !rest.is_empty());
        }
    }
    let mut found = Attributes::default();
    for stmt in body {
        found.visit_stmt(stmt);
    }
    found.0
}

impl Mentions {
    /// An `EVAL` (`EVALFILE`) compiles source text the scan cannot read: it
    /// may name any type, and do anything to one. When the text is a literal
    /// (`EVAL q[K.^name]`) that parses on its own, what it mentions is read
    /// from its tree instead. One that does not parse alone (it uses an
    /// operator of the scope, say) counts as unreadable.
    fn note_call(&mut self, name: &str, source: Option<String>) {
        if !matches!(name, "EVAL" | "EVALFILE") {
            return;
        }
        let parsed = source
            .filter(|_| name == "EVAL")
            .and_then(|src| crate::parser::parse_program(&src).ok());
        match parsed {
            Some((stmts, _)) => {
                let inner = Mentions::of(&stmts);
                self.names.extend(inner.names);
                self.symbolic |= inner.symbolic;
                for term in inner.my_terms {
                    if !self.my_terms.contains(&term) {
                        self.my_terms.push(term);
                    }
                }
                self.unreadable_eval |= inner.unreadable_eval;
                self.has_begin |= inner.has_begin;
                self.changes_type |= inner.changes_type;
                self.changes_unnamed_type |= inner.changes_unnamed_type;
                for ty in inner.changed_types {
                    if !self.changed_types.contains(&ty) {
                        self.changed_types.push(ty);
                    }
                }
            }
            None => {
                self.symbolic = true;
                self.unreadable_eval = true;
                self.changes_type = true;
                self.changes_unnamed_type = true;
            }
        }
    }

    pub(super) fn of<'a>(stmts: impl IntoIterator<Item = &'a Stmt>) -> Mentions {
        let mut mentions = Mentions::default();
        for stmt in stmts {
            mentions.visit_stmt(stmt);
        }
        mentions
    }

    /// The code variables the code assigns to (`&g = ...`) without declaring
    /// them itself.
    pub(super) fn code_var_writes(&self) -> Vec<String> {
        let declared = |name: &str| {
            self.names
                .iter()
                .any(|(n, kind)| *kind == NameKind::VarDecl && n == name)
        };
        self.names
            .iter()
            .filter(|(name, kind)| {
                *kind == NameKind::AssignTarget && name.starts_with('&') && !declared(name)
            })
            .map(|(name, _)| name.clone())
            .collect()
    }

    /// Whether some mentioned name is `declared`, or a name qualified by it
    /// (`K::x`, `$P::v`) or qualifying it. A name counts wherever it occurs as
    /// a whole word, which errs toward naming it: that only costs a repeat.
    // Cost: O(n * m), n = total length of the mentioned names, m = `declared.len()`.
    pub(super) fn names(&self, declared: &str) -> bool {
        self.symbolic
            || self
                .names
                .iter()
                .any(|(name, _)| contains_word(name, declared))
    }
}

/// The routine name a symbolic code lookup of a literal plain identifier
/// names (`&::('helper')`): not a qualified name, which may name a package
/// member or a pseudo-package's entry.
// Cost: O(len(name)).
pub(super) fn literal_code_lookup(expr: &Expr) -> Option<String> {
    let Expr::SymbolicDeref { sigil, expr } = expr else {
        return None;
    };
    if sigil != "&" {
        return None;
    }
    let name = literal_str(expr)?;
    plain_identifier(&name).then_some(name)
}

/// The sigilless name a `MY::name` lookup (`MY::{'name'}`) of a literal
/// plain identifier reads.
// Cost: O(len(name)).
pub(super) fn my_term_lookup(expr: &Expr) -> Option<String> {
    let Expr::Index { target, index, .. } = expr else {
        return None;
    };
    if !matches!(target.as_ref(), Expr::PseudoStash(pkg) if pkg == "MY::") {
        return None;
    }
    let name = literal_str(index)?;
    plain_identifier(&name).then_some(name)
}

/// Whether `MY::term` finds nothing at the `BEGIN`, in its run at parse time
/// as in the prologue: no scope open at the program's parse position binds
/// the term (a sigilless variable, constant, type or enum value), no
/// variable of the scopes or the unit has its name, and it names no core
/// type or term. A routine `&term` of a scope is not the entry `MY::term`
/// looks up, so the lookup fails as on rakudo (#20166). Only the program's
/// parse, whose open scopes are the `BEGIN`'s lexical scopes, can tell.
// Cost: O(s + v), s = open scopes, v = variables the scopes declare.
pub(super) fn my_term_unbound(term: &str, reach: &super::closed::UnitReach<'_>) -> bool {
    reach.literal_eval_ok
        && !crate::parser::binds_term_name(term)
        && !(reach.scope_declares_var)(term)
        && !(reach.unit_var)(term)
        && !crate::parser::unit_declares_var(term)
        && !crate::known_types::is_known_type_constraint(term)
        && !crate::known_compound_types::is_known_compound_type(term)
        && !crate::runtime::Interpreter::is_builtin_function(term)
}

/// Whether `name` is a plain identifier: no sigil, twigil or qualifier.
// Cost: O(len(name)).
fn plain_identifier(name: &str) -> bool {
    name.chars().next().is_some_and(|c| c.is_alphabetic() || c == '_')
        && name
            .split(['-', '\''])
            .all(|part| !part.is_empty() && part.chars().all(|c| c.is_alphanumeric() || c == '_'))
}

/// The text of a string literal (`'...'`, `q[...]`, a `"..."` that
/// interpolates nothing).
fn literal_str(expr: &Expr) -> Option<String> {
    match expr {
        Expr::Literal(value) => match value.view() {
            crate::ast::LitView::Str(s) => Some(s.to_string()),
            _ => None,
        },
        _ => None,
    }
}
