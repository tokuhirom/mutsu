//! A declaration a blockless `BEGIN`, `CHECK` or `INIT` is written over inside
//! an expression (`(BEGIN my @l).push(1)`): the phaser opens no scope, so the
//! variable belongs to the scope around it, and the phaser's value is the
//! variable's static container, which every entry of that scope shares
//! (#23217).
//!
//! rakudo gives each entry of the scope its own variable, cloned from the
//! static container when the entry first touches it. The clone copies a
//! scalar's value; a cloned array or hash that already has elements shares
//! them with the static one. The rewrite spells that out around the statement
//! the phaser stands in:
//!
//! ```raku
//! my \static := BEGIN { my $x = 5; ($x,) };   # runs once
//! my $x := static[0];
//! STATEMENT;                                  # reads $x where the phaser stood
//! my $own = $x; $x := $own;                   # ahead of the next use of $x
//! ```
//!
//! A statement with a block (`if (BEGIN my $x = 5) { $x++ }`) uses `$x` itself,
//! so it gets the clone ahead of it and reads `static[0]` for the phaser.
//!
//! The unit's top level is entered once, so there the phaser simply becomes
//! the statement `BEGIN my $x = 5;` ahead of STATEMENT.
//!
//! An `ENTER` written as a term (`my $x = ENTER { now }`) runs on entry to the
//! scope it stands in, in source order with the scope's `ENTER` statements:
//! `my $slot; ENTER { $slot := VALUE }` goes ahead of the statement, which reads
//! the slot. The slot is bound, because the term stands for the container the
//! block returned: `my $x := ENTER { my $q = 5; $q }` makes a writable `$x`.
//!
//! A `LEAVE`, `KEEP` or `UNDO` written as a term (`f(LEAVE { })`), and the one
//! of a `will leave` trait on a declaration written as a term, run on exit from
//! the scope they stand in. The term answers `Nil`, the declaration its
//! variable.

use super::bind_decl::{self, BindKind};
use super::default_at_begin;
use super::outer_topic::{is_outer_topic, outer_topic_name};
use super::var_marks::{TermMark, VarMarks};
use super::{AssignOp, DoBlockOrigin, Expr, Literal, ParamDef, PhaserKind, Stmt};
use crate::ast_visit::{
    NameKind, Visit, VisitMut, walk_expr_mut, walk_param_mut, walk_stmt, walk_stmt_mut,
};

/// Move the declarations of the prefix phasers in a unit's top-level `stmts`,
/// and in every block below, to the scope each phaser stands in.
///
/// The same walk finds out whether a block reads the topic of a block around
/// it (`$OUTER::_`), which `outer_topic` then names.
// Cost: O(n), n = size of the tree.
pub fn hoist(stmts: &mut Vec<Stmt>) {
    let mut hoist = Hoist {
        dynamic_is_lexical: !crate::parser::current_language_version_starts_with("6.e"),
        ..Default::default()
    };
    hoist.visit_stmts_mut(stmts);
    if hoist.outer_topic {
        super::outer_topic::name_topics(stmts);
    }
}

/// Move the `ENTER` and exit terms of a unit's top-level `stmts` alone, ahead
/// of the split that takes the unit's phasers out of its body.
// Cost: O(n), n = size of the tree.
pub fn hoist_enter_terms(stmts: &mut Vec<Stmt>) {
    let mut hoist = Hoist {
        enter_only: true,
        ..Default::default()
    };
    hoist.visit_stmts_mut(stmts);
}

/// `begin` with its body's `ENTER` phasers and terms ahead of the rest, for a
/// `BEGIN` that runs before the unit is finished ([`hoist`]); `None` when the
/// body has none.
// Cost: O(n), n = size of the body.
pub fn begin_enters_first(begin: &Stmt) -> Option<Stmt> {
    struct HasEnter(bool);
    impl<'ast> Visit<'ast> for HasEnter {
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            self.0 |= matches!(
                stmt,
                Stmt::Phaser {
                    kind: PhaserKind::Enter,
                    ..
                }
            );
            walk_stmt(self, stmt);
        }
        fn visit_expr(&mut self, expr: &'ast Expr) {
            self.0 |= matches!(
                expr,
                Expr::PhaserExpr {
                    kind: PhaserKind::Enter,
                    ..
                }
            );
            crate::ast_visit::walk_expr(self, expr);
        }
    }
    let mut enters = HasEnter(false);
    enters.visit_stmt(begin);
    if !enters.0 {
        return None;
    }
    let mut begin = begin.clone();
    if let Stmt::Phaser {
        body, bare: false, ..
    } = &mut begin
    {
        hoist_enter_terms(body);
        enter_first(body, 0);
    }
    Some(begin)
}

/// Whether `stmt` is a plain declaration that runs nothing, so a scope can make
/// it before its `ENTER` phasers run.
// Cost: O(n), n = size of its `is default` value.
pub fn is_enter_hoistable_decl(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::VarDecl {
            has_initializer: false,
            is_state: false,
            is_our: false,
            constant: None,
            bind: None,
            where_constraint: None,
            custom_traits,
            ..
        } => custom_traits.iter().all(is_fixed_default),
        // A variable that keeps its value, which an `ENTER` may count with.
        Stmt::VarDecl {
            is_state: true,
            has_initializer: false,
            is_our: false,
            constant: None,
            bind: None,
            where_constraint: None,
            custom_traits,
            ..
        } => custom_traits.iter().all(is_fixed_default),
        Stmt::VarDecl {
            constant: Some(super::ConstantSigil::Code),
            expr: Expr::Literal(_) | Expr::Host(_),
            type_constraint: None,
            is_state: false,
            is_our: false,
            is_export: false,
            bind: None,
            where_constraint: None,
            custom_traits,
            ..
        } => custom_traits.is_empty(),
        _ => false,
    }
}

/// Whether a variable's trait is an `is default` whose value is the same
/// wherever in the scope the declaration runs: a compile-time one, or one that
/// names nothing but a type.
// Cost: O(n), n = size of the value.
fn is_fixed_default((name, value): &(String, Option<Expr>)) -> bool {
    struct Names(bool);
    impl Visit<'_> for Names {
        fn visit_name(&mut self, _: &str, _: NameKind) {
            self.0 = true;
        }
        fn visit_expr(&mut self, expr: &Expr) {
            self.0 |= matches!(
                expr,
                Expr::BareWord(_) | Expr::PhaserExpr { .. } | Expr::DoStmt(_)
            );
            crate::ast_visit::walk_expr(self, expr);
        }
    }
    name == "default"
        && value.as_ref().is_some_and(|value| {
            // `default_at_begin` leaves a lone word only when it is a type or
            // a constant; the unit's prologue left its value in a slot.
            match value {
                Expr::BareWord(_)
                | Expr::PhaserExpr {
                    kind: PhaserKind::Begin,
                    ..
                } => return true,
                Expr::ZenSlice(slot) => {
                    if let Expr::Var(name) = &**slot
                        && crate::anon_names::is_begin_value_slot(name)
                    {
                        return true;
                    }
                }
                _ => {}
            }
            let mut names = Names(false);
            names.visit_expr(value);
            !names.0
        })
}

/// Move the `PRE` and then the `ENTER` phasers of a unit's reordered top-level
/// `stmts` to the start of its mainline, behind the plain declarations they may
/// read or assign.
/// `prologue` is the length of the unit's BEGIN prologue.
// Cost: O(n), n = top-level statements.
pub fn enter_first(stmts: &mut Vec<Stmt>, prologue: usize) {
    let is_phaser = |stmt: &Stmt, kinds: &[PhaserKind]| matches!(stmt, Stmt::Phaser { kind, .. } if kinds.contains(kind));
    let is_enter = |stmt: &Stmt| is_phaser(stmt, &[PhaserKind::Enter]);
    // An `our` symbol exists from compile time on.
    let is_plain_our = |stmt: &Stmt| {
        matches!(
            stmt,
            Stmt::VarDecl {
                is_our: true,
                has_initializer: false,
                constant: None,
                bind: None,
                custom_traits,
                ..
            } if custom_traits.is_empty()
        )
    };
    let is_pre = |stmt: &Stmt| is_phaser(stmt, &[PhaserKind::Pre]);
    if !stmts[prologue..]
        .iter()
        .any(|stmt| is_enter(stmt) || is_pre(stmt))
    {
        return;
    }
    // An `ENTER` that ends the unit gives it its value.
    if let Some(tail) = super::last_value_stmt_index(stmts, super::TailSkip::Markers)
        && tail >= prologue
        && is_enter(&stmts[tail])
        && let Stmt::Phaser { body, .. } = &mut stmts[tail]
    {
        let mut hoist = Hoist::default();
        let value = hoist.enter_ahead(std::mem::take(body), false);
        stmts.splice(
            tail..=tail,
            hoist.around.before.into_iter().chain([Stmt::Expr(value)]),
        );
    }
    // A `PRE` that ends the unit gives it no value.
    let pre_is_tail = super::last_value_stmt_index(stmts, super::TailSkip::Markers)
        .is_some_and(|tail| tail >= prologue && is_pre(&stmts[tail]));
    let mut start = stmts
        .iter()
        .rposition(|stmt| is_phaser(stmt, &[PhaserKind::Check, PhaserKind::Init]))
        .map_or(prologue, |last| prologue.max(last + 1));
    while stmts.get(start).is_some_and(is_pre) {
        start += 1;
    }
    let mut decls = Vec::new();
    let mut pre = Vec::new();
    let mut enter = Vec::new();
    let mut rest = Vec::new();
    for stmt in stmts.drain(start..) {
        if is_pre(&stmt) {
            pre.push(stmt);
        } else if is_enter(&stmt) {
            enter.push(stmt);
        } else if is_enter_hoistable_decl(&stmt) || is_plain_our(&stmt) {
            decls.push(stmt);
        } else {
            rest.push(stmt);
        }
    }
    stmts.extend(decls);
    stmts.extend(pre);
    stmts.extend(enter);
    stmts.extend(rest);
    if pre_is_tail {
        stmts.push(Stmt::Expr(Expr::Literal(Literal::NIL)));
    }
}

/// The statements that go around the one being walked.
#[derive(Default)]
struct Around {
    before: Vec<Stmt>,
    /// The clones the scope's entry makes of the static containers the
    /// statement uses, by variable: each goes ahead of the variable's next use.
    clones: Vec<(String, Vec<Stmt>)>,
    /// The exit phasers of `will` traits, which go to the front of the scope:
    /// they run after its exit blocks.
    trait_exits: Vec<Stmt>,
}

#[derive(Default)]
struct Hoist {
    /// How many statement lists with a scope of their own the walk is inside.
    depth: usize,
    /// Whether the walk is in the head of a conditional, loop or topicalizer.
    in_head: bool,
    /// Whether the next statement list the walk enters is a desugaring's, which
    /// is part of the scope around it.
    no_scope: bool,
    /// Whether an `ENTER` term stays where it is: in a parameter's default or
    /// an attribute's initializer, which no statement list holds.
    keep_enter: bool,
    /// Whether only `ENTER` and exit terms are moved.
    enter_only: bool,
    /// Whether `DYNAMIC::<$x>` is `LEXICAL::<$x>` ([`super::plain_dynamic_names`]).
    dynamic_is_lexical: bool,
    /// Whether the walk met an `$OUTER::_`.
    outer_topic: bool,
    /// The names a `BEGIN` cannot reach where the walk is
    /// ([`default_at_begin`]).
    unreachable: Vec<default_at_begin::Unreachable>,
    around: Around,
}

/// What a prefix phaser declares.
enum Declared {
    /// Lexical variables, by name in `VarDecl` spelling.
    Vars(Vec<String>),
    /// A constant or a routine, which exists from compile time on whichever
    /// phaser it is written under.
    CompileTime(Expr),
}

/// What `decl`, the operand of a prefix phaser, declares; `None` when it
/// declares nothing or a kind of variable whose own rules cover it (`our`,
/// `state`).
// Cost: O(d), d = declarations in `decl`.
fn declared(decl: &Stmt) -> Option<Declared> {
    match decl {
        Stmt::VarDecl {
            name,
            constant: Some(_),
            ..
        } => Some(Declared::CompileTime(match name.as_bytes().first() {
            Some(b'@' | b'%' | b'&') => read_var(name),
            _ => Expr::BareWord(name.clone()),
        })),
        Stmt::VarDecl {
            name,
            is_state: false,
            is_our: false,
            anonymous: false,
            marks,
            ..
        } if marks.term == TermMark::No => Some(Declared::Vars(vec![name.clone()])),
        Stmt::DestructureGroup(decls) => {
            let mut names = Vec::new();
            for decl in decls {
                match decl {
                    Stmt::VarDecl {
                        is_state, is_our, ..
                    } if *is_state || *is_our => return None,
                    Stmt::VarDecl { name, .. } if !name.contains("__") => names.push(name.clone()),
                    _ => {}
                }
            }
            (!names.is_empty()).then_some(Declared::Vars(names))
        }
        Stmt::SubDecl {
            name,
            name_expr: None,
            multi: false,
            ..
        } => Some(Declared::CompileTime(Expr::CodeVar(name.resolve()))),
        _ => None,
    }
}

/// The declaration a blockless phaser's `body` consists of.
// Cost: O(1).
pub fn sole_declaration(body: &[Stmt]) -> Option<&Stmt> {
    let stmt = match body {
        [Stmt::Expr(Expr::DoStmt(stmt))] => Some(stmt.as_ref()),
        [stmt] => Some(stmt),
        _ => None,
    }?;
    matches!(
        stmt,
        Stmt::VarDecl { .. } | Stmt::DestructureGroup(_) | Stmt::SubDecl { .. }
    )
    .then_some(stmt)
}

/// The expression reading the variable `name` (in `VarDecl` spelling).
// Cost: O(n), n = name length.
pub(super) fn read_var(name: &str) -> Expr {
    match name.as_bytes().first() {
        Some(b'@') => Expr::ArrayVar(name[1..].to_string()),
        Some(b'%') => Expr::HashVar(name[1..].to_string()),
        Some(b'&') => Expr::CodeVar(name[1..].to_string()),
        _ => Expr::Var(name.to_string()),
    }
}

/// A plain declaration of `name` initialized with `expr`.
// Cost: O(1).
pub(super) fn var_decl(name: String, expr: Expr, marks: VarMarks, bind: Option<BindKind>) -> Stmt {
    Stmt::VarDecl {
        name,
        anonymous: false,
        expr,
        type_constraint: None,
        is_state: false,
        is_our: false,
        is_dynamic: false,
        is_export: false,
        export_tags: Vec::new(),
        custom_traits: Vec::new(),
        // As the parser writes it: a bound right-hand side is no initializer.
        has_initializer: bind.is_none(),
        constant: None,
        bind,
        marks,
        where_constraint: None,
    }
}

/// A name no program can spell.
// Cost: O(1).
pub(super) fn fresh_name(what: &str) -> String {
    static NEXT: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
    let id = NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    format!("__mutsu_phaser_{what}_{id}")
}

/// Whether `stmt` names the variable `name` (in `VarDecl` spelling).
// Cost: O(n), n = size of `stmt`.
pub(super) fn mentions(stmt: &Stmt, name: &str) -> bool {
    struct Find<'a>(&'a str, bool);
    impl Visit<'_> for Find<'_> {
        fn visit_name(&mut self, name: &str, kind: NameKind) {
            let sigil = match kind {
                NameKind::ArrayVar => "@",
                NameKind::HashVar => "%",
                NameKind::CodeVar | NameKind::Call => "&",
                _ => "",
            };
            self.1 |= self.0.strip_prefix(sigil) == Some(name);
        }
    }
    let mut find = Find(name, false);
    walk_stmt(&mut find, stmt);
    find.1
}

/// Whether the variable `decl` declares is dynamic.
// Cost: O(1).
fn declares_dynamic(decl: &Stmt) -> bool {
    matches!(
        decl,
        Stmt::VarDecl {
            is_dynamic: true,
            ..
        }
    )
}

/// `static[index]`.
// Cost: O(n), n = length of `holder`.
fn static_element(holder: &str, index: usize) -> Expr {
    Expr::Index {
        target: Box::new(Expr::BareWord(holder.to_string())),
        index: Box::new(Expr::Literal(Literal::int(index as i64))),
        is_positional: true,
        spelling: super::IndexSpelling::Subscript,
    }
}

/// `my $x := static[index]`.
// Cost: O(n), n = name length.
fn bind_static(name: &str, dynamic: bool, holder: &str, index: usize) -> Stmt {
    let element = static_element(holder, index);
    let marks = VarMarks {
        bound: true,
        ..Default::default()
    };
    let bind = bind_decl::is_scalar_bind_name(name).then_some(BindKind::Scalar);
    let mut decl = var_decl(name.to_string(), element, marks, bind);
    if let Stmt::VarDecl { is_dynamic, .. } = &mut decl {
        *is_dynamic = dynamic;
    }
    bind_decl::expand(decl)
}

/// Give the scope's entry its own variable `name`, declared by `decl`, cloned
/// from the static container it is bound to.
// Cost: O(n), n = size of `decl`'s type and name.
fn own_copy(name: &str, decl: &Stmt) -> Vec<Stmt> {
    let assign = |expr| Stmt::Assign {
        name: name.to_string(),
        expr,
        op: AssignOp::Bind,
        target_is_sigilless: false,
    };
    if name.starts_with(['@', '%']) {
        return vec![assign(Expr::Ternary {
            cond: Box::new(read_var(name)),
            then_expr: Box::new(read_var(name)),
            else_expr: Box::new(Expr::MethodCall {
                target: Box::new(read_var(name)),
                name: crate::symbol::Symbol::intern("clone"),
                args: Vec::new(),
                modifier: None,
                quoted: false,
                sugar: false,
            }),
        })];
    }
    let own = fresh_name("own");
    let mut copy = var_decl(own.clone(), read_var(name), VarMarks::default(), None);
    if let (
        Stmt::VarDecl {
            type_constraint,
            custom_traits,
            where_constraint,
            ..
        },
        Stmt::VarDecl {
            type_constraint: written,
            custom_traits: traits,
            where_constraint: condition,
            ..
        },
    ) = (&mut copy, decl)
    {
        type_constraint.clone_from(written);
        where_constraint.clone_from(condition);
        *custom_traits = traits
            .iter()
            .filter(|(name, _)| name == "default")
            .cloned()
            .collect();
    }
    vec![copy, assign(Expr::Var(own))]
}

impl Hoist {
    /// Move an `ENTER` term with `body` to the entry of the scope; the
    /// expression that reads its value, or that names its container when the
    /// term is all of a binding's `bind_source`.
    // Cost: O(n), n = size of `body`.
    fn enter_ahead(&mut self, mut body: Vec<Stmt>, bind_source: bool) -> Expr {
        self.visit_stmts_mut(&mut body);
        let slot = fresh_name("enter");
        let mut decl = var_decl(
            slot.clone(),
            Expr::Literal(Literal::NIL),
            VarMarks::default(),
            None,
        );
        if let Stmt::VarDecl {
            has_initializer, ..
        } = &mut decl
        {
            *has_initializer = false;
        }
        let assign = Stmt::Assign {
            name: slot.clone(),
            expr: Expr::DoBlock {
                body,
                label: None,
                origin: DoBlockOrigin::SourceBlock,
            },
            op: AssignOp::Bind,
            target_is_sigilless: false,
        };
        self.around.before.push(decl);
        self.around.before.push(Stmt::Phaser {
            kind: PhaserKind::Enter,
            body: vec![assign],
            condition: None,
            end_index: None,
            spans: Default::default(),
            bare: false,
            scope: 0,
        });
        if bind_source {
            Expr::Var(slot)
        } else {
            Expr::ZenSlice(Box::new(Expr::Var(slot)))
        }
    }

    /// Take the phasers of the `will` traits out of `group`, a variable
    /// declaration written as a term. What is left answers the variable.
    // Cost: O(n), n = size of `group`.
    fn will_ahead(&mut self, group: Vec<Stmt>) -> Stmt {
        let (mut exits, rest) = super::var_will::partition_exits(group);
        exits.iter_mut().for_each(|exit| self.visit_stmt_mut(exit));
        self.around.trait_exits.extend(exits);
        let mut left = Vec::new();
        for mut stmt in rest {
            match &stmt {
                // The unit's prologue runs it, behind the declaration.
                Stmt::Phaser { kind, .. } if *kind != PhaserKind::Begin => {
                    self.visit_stmt_mut(&mut stmt);
                    self.around.before.push(stmt);
                }
                _ => left.push(stmt),
            }
        }
        // The prologue gets the declaration with its `begin` phasers, and the
        // term assigns the variable.
        if left.len() > 1
            && let Some(Stmt::VarDecl {
                name,
                expr,
                has_initializer,
                ..
            }) = left.first()
            && let Some(unset) = super::statement_phasers::uninitialized_decl(&left[0])
        {
            let term = if *has_initializer {
                Expr::AssignExpr {
                    name: name.clone(),
                    expr: Box::new(expr.clone()),
                    is_bind: false,
                }
            } else {
                read_var(name)
            };
            left[0] = unset;
            self.around.before.push(Stmt::WillGroup(left));
            return Stmt::Expr(term);
        }
        match left.len() {
            1 => left.remove(0),
            _ => Stmt::WillGroup(left),
        }
    }

    /// Walk a statement modifier's body, which is part of the scope around it.
    // Cost: O(n), n = size of `body`.
    fn visit_modified(&mut self, body: &mut Vec<Stmt>) {
        self.no_scope = true;
        self.visit_stmts_mut(body);
    }

    /// Walk with every `ENTER` term outside a statement list kept in place.
    // Cost: O(1) plus `walk`.
    fn keeping_enter(&mut self, walk: impl FnOnce(&mut Self)) {
        let outer = std::mem::replace(&mut self.keep_enter, true);
        walk(self);
        self.keep_enter = outer;
    }

    /// Take `kind`'s phaser over `decl` out of the statement being walked. The
    /// expression that stands where the phaser stood.
    // Cost: O(n), n = size of `decl`.
    fn take(&mut self, kind: PhaserKind, decl: Stmt, vars: Declared) -> Expr {
        let names = match vars {
            Declared::CompileTime(read) => {
                self.around.before.push(decl);
                return read;
            }
            Declared::Vars(names) => names,
        };
        let mut value = match names.as_slice() {
            [name] if matches!(decl, Stmt::VarDecl { .. }) => read_var(name),
            _ => Expr::ArrayLiteral(names.iter().map(|name| read_var(name)).collect()),
        };
        if self.depth <= 1 {
            self.around.before.push(Stmt::Phaser {
                kind,
                body: vec![decl],
                condition: None,
                end_index: None,
                spans: Default::default(),
                bare: true,
                scope: 0,
            });
            return value;
        }
        let holder = fresh_name("static");
        let containers = Expr::ArrayLiteral(names.iter().map(|name| read_var(name)).collect());
        let marks = VarMarks {
            term: TermMark::Readonly,
            sigilless_decl: true,
            ..Default::default()
        };
        let run = Expr::PhaserExpr {
            kind,
            body: vec![decl.clone(), Stmt::Expr(containers)],
        };
        self.around
            .before
            .push(super::sigilless_decl::term_decl_group(var_decl(
                holder.clone(),
                run,
                marks,
                None,
            )));
        for (index, name) in names.iter().enumerate() {
            let own = match &decl {
                Stmt::DestructureGroup(decls) => decls
                    .iter()
                    .find(|d| matches!(d, Stmt::VarDecl { name: n, .. } if n == name))
                    .unwrap_or(&decl),
                _ => &decl,
            };
            self.around
                .before
                .push(bind_static(name, declares_dynamic(own), &holder, index));
            let clone = own_copy(name, own);
            if self.in_head && !name.starts_with(['@', '%']) {
                self.around.before.extend(clone);
                match &mut value {
                    Expr::ArrayLiteral(reads) => reads[index] = static_element(&holder, index),
                    value => *value = static_element(&holder, index),
                }
            } else {
                self.around.clones.push((name.clone(), clone));
            }
        }
        value
    }
}

impl VisitMut for Hoist {
    /// A statement list with a scope of its own: what a phaser in one of its
    /// statements declares is declared around that statement.
    fn visit_stmts_mut(&mut self, stmts: &mut Vec<Stmt>) {
        super::stub_completion::share_identity(stmts);
        let reachable = self.unreachable.len();
        let is_scope = !self.no_scope;
        if is_scope && !self.enter_only {
            super::statement_phasers::lift(stmts);
        }
        self.visit_scope(stmts);
        if is_scope && !self.enter_only {
            super::enter_state::split(stmts);
        }
        if is_scope {
            self.unreachable.truncate(reachable);
        }
    }

    fn visit_param_mut(&mut self, param: &mut ParamDef) {
        default_at_begin::opened_by_param(param, &mut self.unreachable);
        walk_param_mut(self, param);
    }

    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        if !self.enter_only {
            super::placeholder_names::bind_in_stmt(stmt);
        }
        let reachable = self.unreachable.len();
        default_at_begin::opened_by(stmt, self.depth > 1, &mut self.unreachable);
        self.visit_scope_stmt(stmt);
        // What a sequence declares is declared in the scope around it.
        if !matches!(stmt, crate::ast::sequence!(_)) {
            self.unreachable.truncate(reachable);
        }
        if let Stmt::VarDecl {
            name,
            marks,
            custom_traits,
            ..
        } = stmt
        {
            if !self.enter_only {
                default_at_begin::wrap(custom_traits, &self.unreachable);
            }
            if marks.sigilless_decl {
                self.unreachable
                    .push(default_at_begin::Unreachable::Name(name.clone()));
            }
        }
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        if !self.enter_only {
            super::placeholder_names::bind_in_expr(expr);
        }
        let reachable = self.unreachable.len();
        self.visit_scope_expr(expr);
        self.unreachable.truncate(reachable);
    }
}

impl Hoist {
    /// The body of [`VisitMut::visit_stmts_mut`].
    // Cost: O(n), n = size of `stmts`.
    fn visit_scope(&mut self, stmts: &mut Vec<Stmt>) {
        if std::mem::take(&mut self.no_scope) {
            for stmt in stmts {
                self.visit_stmt_mut(stmt);
            }
            return;
        }
        self.depth += 1;
        let outer = std::mem::take(&mut self.around);
        let in_head = std::mem::take(&mut self.in_head);
        let keep_enter = std::mem::take(&mut self.keep_enter);
        let mut walked = Vec::with_capacity(stmts.len());
        let mut exits = Vec::new();
        // The clones no statement has needed yet.
        let mut pending: Vec<(String, Vec<Stmt>)> = Vec::new();
        for mut stmt in stmts.drain(..) {
            pending.retain_mut(|(name, clone)| {
                let used = mentions(&stmt, name);
                if used {
                    walked.append(clone);
                }
                !used
            });
            self.visit_stmt_mut(&mut stmt);
            let around = std::mem::take(&mut self.around);
            walked.extend(around.before);
            walked.push(stmt);
            pending.extend(around.clones);
            exits.extend(around.trait_exits);
        }
        *stmts = if exits.is_empty() {
            walked
        } else {
            exits.append(&mut walked);
            exits
        };
        self.in_head = in_head;
        self.keep_enter = keep_enter;
        self.around = outer;
        self.depth -= 1;
    }

    /// The body of [`VisitMut::visit_stmt_mut`].
    // Cost: O(n), n = size of `stmt`.
    fn visit_scope_stmt(&mut self, stmt: &mut Stmt) {
        if self.dynamic_is_lexical {
            super::plain_dynamic_names::rename_target(stmt);
        }
        if let Stmt::Assign { name, .. } = stmt {
            self.outer_topic |= is_outer_topic(name);
        }
        if let Stmt::VarDecl {
            expr,
            bind: Some(BindKind::Scalar),
            ..
        }
        | Stmt::Assign {
            expr,
            op: AssignOp::Bind,
            ..
        } = stmt
            && !self.keep_enter
            && let Expr::PhaserExpr {
                kind: PhaserKind::Enter,
                body,
            } = expr
            && sole_declaration(body).is_none()
        {
            let body = std::mem::take(body);
            *expr = self.enter_ahead(body, true);
            // The declaration now binds a variable, which has a form of its own.
            if matches!(stmt, Stmt::VarDecl { .. }) {
                let decl = std::mem::replace(stmt, Stmt::Expr(Expr::Literal(Literal::NIL)));
                *stmt = bind_decl::expand(decl);
            }
            return;
        }
        if !self.enter_only {
            match stmt {
                Stmt::ClassDecl { body, .. } | Stmt::AugmentClass { body, .. } => {
                    super::attribute_refinement::refine_members(body, &[]);
                }
                Stmt::RoleDecl {
                    body, type_params, ..
                } => super::attribute_refinement::refine_members(body, type_params),
                _ => {}
            }
        }
        self.visit_scope_stmt_parts(stmt);
        // The body of a phaser or a package is a block of its own, which its
        // `ENTER` phasers open.
        if !self.enter_only
            && let Stmt::Phaser {
                body, bare: false, ..
            }
            | Stmt::Package {
                body,
                is_unit: false,
                ..
            }
            | Stmt::ClassDecl {
                body,
                is_unit: false,
                ..
            }
            | Stmt::RoleDecl { body, .. } = stmt
        {
            enter_first(body, 0);
        }
    }

    /// Walk the parts of `stmt`, which is no binding of an `ENTER` term.
    // Cost: O(n), n = size of `stmt`.
    fn visit_scope_stmt_parts(&mut self, stmt: &mut Stmt) {
        match stmt {
            // No scope of its own: what its statements declare goes around it.
            crate::ast::sequence!(_) => {
                self.no_scope = true;
                walk_stmt_mut(self, stmt);
            }
            // `INIT my $x = 5;`: as in an expression, but a scope entry has its
            // own variable from the start. A `BEGIN` statement's declaration
            // is the prologue's (ADR-0134).
            Stmt::Phaser {
                kind: kind @ (PhaserKind::Begin | PhaserKind::Check | PhaserKind::Init),
                body,
                bare: true,
                ..
            } if !self.enter_only => {
                let Some((decl, vars)) =
                    sole_declaration(body).and_then(|decl| Some((decl, declared(decl)?)))
                else {
                    return walk_stmt_mut(self, stmt);
                };
                match vars {
                    Declared::CompileTime(_) if matches!(decl, Stmt::SubDecl { .. }) => {
                        *stmt = decl.clone();
                    }
                    Declared::Vars(_) if self.depth > 1 && *kind != PhaserKind::Begin => {
                        let (kind, decl) = (kind.clone(), decl.clone());
                        *stmt = Stmt::Expr(self.take(kind, decl, vars));
                    }
                    _ => {}
                }
            }
            // An `ENTER` statement, and an `ENTER` in a blockless exit phaser
            // (`LEAVE take now - ENTER now`), which is of the scope around it.
            Stmt::Expr(Expr::PhaserExpr {
                kind: PhaserKind::Enter,
                body,
            }) => self.visit_stmts_mut(body),
            Stmt::Phaser {
                kind: PhaserKind::Leave | PhaserKind::Keep | PhaserKind::Undo,
                body,
                bare: true,
                ..
            } => self.visit_modified(body),
            Stmt::If {
                cond,
                then_branch,
                else_branch,
                is_statement_modifier: true,
                ..
            } => {
                let outer = std::mem::replace(&mut self.in_head, true);
                self.visit_expr_mut(cond);
                self.in_head = outer;
                self.visit_modified(then_branch);
                self.visit_modified(else_branch);
            }
            Stmt::SubDecl { .. }
            | Stmt::MethodDecl { .. }
            | Stmt::ProtoDecl { .. }
            | Stmt::HasDecl { .. } => self.keeping_enter(|this| walk_stmt_mut(this, stmt)),
            Stmt::If { .. }
            | Stmt::For { .. }
            | Stmt::While { .. }
            | Stmt::Loop { .. }
            | Stmt::Given { .. }
            | Stmt::When { .. } => {
                let outer = std::mem::replace(&mut self.in_head, true);
                walk_stmt_mut(self, stmt);
                self.in_head = outer;
            }
            _ => walk_stmt_mut(self, stmt),
        }
    }

    /// The body of [`VisitMut::visit_expr_mut`].
    // Cost: O(n), n = size of `expr`.
    fn visit_scope_expr(&mut self, expr: &mut Expr) {
        if self.dynamic_is_lexical {
            super::plain_dynamic_names::rename(expr);
        }
        self.outer_topic |= match expr {
            Expr::AssignExpr { name, .. } => is_outer_topic(name),
            _ => outer_topic_name(expr).is_some(),
        };
        match expr {
            Expr::PhaserExpr {
                kind: kind @ (PhaserKind::Begin | PhaserKind::Check | PhaserKind::Init),
                body,
            } if !self.enter_only && matches!(body.as_slice(), [Stmt::Expr(_)]) => {
                let Some((decl, vars)) =
                    sole_declaration(body).and_then(|decl| Some((decl, declared(decl)?)))
                else {
                    return walk_expr_mut(self, expr);
                };
                let (kind, decl) = (kind.clone(), decl.clone());
                *expr = self.take(kind, decl, vars);
            }
            Expr::PhaserExpr {
                kind: PhaserKind::Enter,
                body,
            } if !self.keep_enter && sole_declaration(body).is_none() => {
                let body = std::mem::take(body);
                *expr = self.enter_ahead(body, false);
            }
            Expr::PhaserExpr {
                kind: kind @ PhaserKind::Leave,
                body,
            } if !self.keep_enter && sole_declaration(body).is_none() => {
                let (kind, mut body) = (kind.clone(), std::mem::take(body));
                self.visit_stmts_mut(&mut body);
                self.around.before.push(Stmt::Phaser {
                    kind,
                    body,
                    condition: None,
                    end_index: None,
                    spans: Default::default(),
                    bare: false,
                    scope: 0,
                });
                *expr = Expr::Literal(Literal::NIL);
            }
            Expr::DoStmt(stmt)
                if !self.keep_enter
                    && matches!(
                        &**stmt,
                        Stmt::Phaser {
                            kind: PhaserKind::Keep
                                | PhaserKind::Undo
                                | PhaserKind::Next
                                | PhaserKind::Last,
                            body,
                            ..
                        } if sole_declaration(body).is_none()
                    ) =>
            {
                self.visit_stmt_mut(stmt);
                let nil = Stmt::Expr(Expr::Literal(Literal::NIL));
                self.around.before.push(std::mem::replace(stmt, nil));
            }
            Expr::DoStmt(stmt)
                if !self.keep_enter
                    && matches!(&**stmt, Stmt::WillGroup(group)
                        if matches!(group.first(), Some(Stmt::VarDecl { .. }))) =>
            {
                if let Stmt::WillGroup(group) = &mut **stmt {
                    let decl = self.will_ahead(std::mem::take(group));
                    **stmt = decl;
                }
                walk_expr_mut(self, expr);
            }
            // A parameter's default or an attribute's initializer has no
            // statement list to declare in.
            Expr::WhateverCurry(body, _) if !self.enter_only && !self.keep_enter => {
                let decls = super::whatever_decls::lift(body);
                self.around.before.extend(decls);
                walk_expr_mut(self, expr);
            }
            Expr::AnonSub { .. } | Expr::AnonSubParams { .. } | Expr::Lambda { .. } => {
                self.keeping_enter(|this| walk_expr_mut(this, expr));
            }
            Expr::DoBlock {
                origin: DoBlockOrigin::Desugar,
                ..
            } => {
                self.no_scope = true;
                walk_expr_mut(self, expr);
            }
            Expr::PhaserExpr { body, .. } if !self.enter_only => {
                let blockless = matches!(body.as_slice(), [Stmt::Expr(_)]);
                walk_expr_mut(self, expr);
                if !blockless && let Expr::PhaserExpr { body, .. } = expr {
                    enter_first(body, 0);
                }
            }
            _ => walk_expr_mut(self, expr),
        }
    }
}
