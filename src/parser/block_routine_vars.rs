//! A mainline block's lexical routine is the block's `&name` lexical
//! (ADR-20766 §2 step 2, #21848).
//!
//! In Raku `sub h { ... }` declares the lexical `&h` of its block, bound to a
//! closure cloned when the block is entered. mutsu registers a block's
//! routine in the flat routine registry under the same key as a unit-level
//! routine of that name, so a unit-level routine called from inside the
//! block resolved its free `h()` to the block's `h`:
//!
//! ```raku
//! sub h {"top"}; sub f { h() }; { my $x = "inner"; my sub h { $x }; say f() }   # rakudo: top
//! ```
//!
//! A `my &h` variable has none of that problem: it lives in the block's
//! scope, a routine or closure declared in the block captures it as it
//! captures any variable (also once escaped), and a unit-level routine never
//! sees it. So this pass gives a mainline block's routine that shape: the
//! block declares `my &h` first and assigns `&h = anon sub h { ... }`, at the
//! block's start when the routine names nothing the block declares, else at
//! the declaration's own position.
//!
//! The pass leaves a routine as it is (registered) when it is a `multi`, an
//! operator, `our`, exported, has custom traits, is declared twice, or is
//! named before its position while it has to stay there.
//!
//! Routines in routine bodies and closures are untouched (ADR-0113 covers
//! them), and so is the unit's own top level.

use crate::ast::{AssignOp, Expr, Stmt, SubScope};
use crate::ast_visit::{NameKind, Visit, VisitMut, contains_word, walk_stmt, walk_stmt_mut};
use crate::ast_visit::{walk_expr, walk_stmts_mut};
use std::collections::{HashMap, HashSet};

/// Rewrite the routines of every mainline block nested in the unit's
/// statements `stmts` (not of `stmts` itself).
// Cost: O(n + r * s), n = AST nodes of the unit's mainline blocks, r =
// routines a block declares, s = size of that block.
pub(crate) fn rewrite_mainline_blocks(stmts: &mut [Stmt]) {
    let mut walker = Mainline;
    for stmt in stmts {
        walker.visit_stmt_mut(stmt);
    }
}

/// Descends only into the statement forms whose bodies are blocks of the
/// mainline: never into an expression (a closure), a routine, a package.
struct Mainline;

impl VisitMut for Mainline {
    fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
        walk_stmts_mut(self, body);
        rewrite_block(body);
    }

    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        if matches!(
            stmt,
            Stmt::Block(_)
                | Stmt::If { .. }
                | Stmt::While { .. }
                | Stmt::Loop { .. }
                | Stmt::For { .. }
                | Stmt::Given { .. }
                | Stmt::When { .. }
                | Stmt::Default(_)
                | Stmt::Label { .. }
                // A `do { ... }` written as a statement's value.
                | Stmt::Expr(_)
                | Stmt::VarDecl { .. }
                | Stmt::Assign { .. }
        ) {
            walk_stmt_mut(self, stmt);
        }
    }

    /// Only a `do { ... }` block is a block of the mainline; every other
    /// expression is left alone, closures above all.
    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        if let Expr::DoBlock { body, .. } = expr {
            self.visit_stmts_mut(body);
        }
    }

    fn visit_param_mut(&mut self, _param: &mut crate::ast::ParamDef) {}
}

/// Routine names that mean something to the runtime by name.
const SPECIAL_ROUTINES: &[&str] = &["MAIN", "USAGE", "GENERATE-USAGE", "EXPORT"];

/// Whether `stmt` is a routine declaration this pass may turn into a `&name`
/// lexical, with its name.
// Cost: O(1).
fn candidate(stmt: &Stmt) -> Option<&str> {
    match stmt {
        Stmt::SubDecl {
            name,
            name_expr: None,
            multi: false,
            is_export: false,
            supersede: false,
            scope: SubScope::My | SubScope::WrittenMy,
            custom_traits,
            ..
        } if custom_traits.is_empty() => {
            let s = name.as_str();
            (!s.is_empty()
                && !s.contains([':', '<', '\u{0}'])
                && !SPECIAL_ROUTINES.contains(&s))
            .then_some(s)
        }
        _ => None,
    }
}

/// Every routine-like declaration of a name in the block's own list, so a
/// name declared twice (or a `proto`/`multi` family) is left alone.
// Cost: O(s), s = statements of `body`.
fn routine_decl_counts(body: &[Stmt]) -> HashMap<String, usize> {
    let mut counts = HashMap::new();
    for stmt in body {
        let name = match stmt {
            Stmt::SubDecl { name, .. } | Stmt::ProtoDecl { name, .. } => name.resolve(),
            _ => continue,
        };
        *counts.entry(name).or_default() += 1;
    }
    counts
}

/// Strip a leading sigil and twigil, so `$x` (stored `x`), `@a`, `&h`, a
/// sigilless `\a` and `$!x` compare by their bare word.
// Cost: O(1).
fn bare(name: &str) -> &str {
    let name = name.strip_prefix(['$', '@', '%', '&', '\\']).unwrap_or(name);
    name.strip_prefix(['!', '.', '^', ':', '?', '*', '=', '~']).unwrap_or(name)
}

/// The names the block's own statements declare (variables and types), by
/// bare word.
#[derive(Default)]
struct BlockNames {
    names: HashSet<String>,
}

impl BlockNames {
    // Cost: O(n), n = size of `body` outside nested routines and closures.
    fn of(body: &[Stmt]) -> Self {
        let mut out = Self::default();
        // Every variable the block declares at any depth (a binding group, a
        // destructuring `my ($a, $b)`, a sigilless `my \a`, a loop
        // parameter): more names only keep more routines in place.
        let mut vars = HashSet::new();
        crate::ast::collect_all_my_decl_names(body, &mut vars);
        out.names.extend(vars.iter().map(|v| bare(v).to_string()));
        for stmt in body {
            match stmt {
                Stmt::ClassDecl { name, .. }
                | Stmt::RoleDecl { name, .. }
                | Stmt::SubsetDecl { name, .. } => {
                    out.names.insert(name.as_str().to_string());
                }
                Stmt::EnumDecl { name, variants, .. } => {
                    out.names.insert(name.as_str().to_string());
                    out.names.extend(variants.iter().map(|(v, _)| v.clone()));
                }
                Stmt::Package { name, .. } => {
                    out.names.insert(name.as_str().to_string());
                }
                _ => {}
            }
        }
        out
    }
}

/// Whether the visited code names any of `names` (by bare word), anywhere:
/// a variable, a call, a type, source text compiled later.
struct Mentions<'a> {
    names: &'a HashSet<String>,
    found: bool,
}

impl<'ast> Visit<'ast> for Mentions<'_> {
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
        if self.found {
            return;
        }
        if kind == NameKind::Source {
            self.found = self.names.iter().any(|n| contains_word(s, n));
            return;
        }
        let tail = s.rsplit("::").next().unwrap_or(s);
        self.found = self.names.contains(bare(s)) || self.names.contains(bare(tail));
    }
}

/// Whether `stmts` name any of `names`.
// Cost: O(n), n = size of `stmts`' AST.
fn mentions(stmts: &[Stmt], names: &HashSet<String>) -> bool {
    if names.is_empty() {
        return false;
    }
    let mut scan = Mentions {
        names,
        found: false,
    };
    for stmt in stmts {
        scan.visit_stmt(stmt);
    }
    scan.found
}

/// Where a routine's `&name = anon sub` assignment goes.
#[derive(Clone, Copy, PartialEq)]
enum Place {
    /// At the block's start: the routine names nothing the block declares.
    Start,
    /// At the declaration's own position.
    Here,
}

/// Whether the visited code runs anything at compile time (a `BEGIN` or
/// `CHECK`, also in value position or a nested block): such code calls a
/// routine of the block before any run of it assigned its `&name`.
#[derive(Default)]
struct CompileTimeCode {
    found: bool,
}

impl<'ast> Visit<'ast> for CompileTimeCode {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found {
            return;
        }
        if matches!(
            stmt,
            Stmt::Phaser {
                kind: crate::ast::PhaserKind::Begin | crate::ast::PhaserKind::Check,
                ..
            } | Stmt::BeginRan { .. }
                | Stmt::BeginRanAtParse { .. }
                | Stmt::BeginPrologueEnd
        ) {
            self.found = true;
            return;
        }
        walk_stmt(self, stmt);
    }
}

// Cost: O(r * s), r = candidate routines of the block, s = size of `body`.
fn rewrite_block(body: &mut Vec<Stmt>) {
    let mut compile_time = CompileTimeCode::default();
    for stmt in body.iter() {
        compile_time.visit_stmt(stmt);
    }
    if compile_time.found {
        return;
    }
    let counts = routine_decl_counts(body);
    let mut cands: Vec<(usize, String)> = body
        .iter()
        .enumerate()
        .filter_map(|(i, s)| candidate(s).map(|n| (i, n.to_string())))
        .filter(|(_, n)| counts.get(n) == Some(&1))
        .collect();
    if cands.is_empty() {
        return;
    }
    let block_names = BlockNames::of(body);
    // The block's own declarations, without the candidates themselves: a
    // routine naming a sibling candidate is ordered by the fixpoint below.
    let mut declared = block_names.names.clone();
    for (_, name) in &cands {
        declared.remove(name);
    }
    let last = body.len() - 1;
    let mut place: HashMap<String, Place> = cands
        .iter()
        .map(|(i, name)| {
            let here = *i == last || mentions(std::slice::from_ref(&body[*i]), &declared);
            (name.clone(), if here { Place::Here } else { Place::Start })
        })
        .collect();
    // A routine at the start naming one that stays at its position would
    // call it before it is assigned.
    loop {
        let here: HashSet<String> = place
            .iter()
            .filter(|(_, p)| **p == Place::Here)
            .map(|(n, _)| n.clone())
            .collect();
        let mut moved = false;
        for (i, name) in &cands {
            if place[name] == Place::Start
                && mentions(std::slice::from_ref(&body[*i]), &here)
            {
                place.insert(name.clone(), Place::Here);
                moved = true;
            }
        }
        if !moved {
            break;
        }
    }
    // A routine that stays at its position but is named before it (a
    // forward call) keeps the registered form, and so does every start
    // routine naming one of those, to a fixpoint.
    loop {
        let before = cands.len();
        let kept: HashSet<String> = cands
            .iter()
            .filter(|(i, name)| {
                place[name] == Place::Here && {
                    let one: HashSet<String> = std::iter::once(name.clone()).collect();
                    mentions(&body[..*i], &one)
                }
            })
            .map(|(_, n)| n.clone())
            .collect();
        cands.retain(|(_, n)| !kept.contains(n));
        if !kept.is_empty() {
            cands.retain(|(i, n)| {
                !(place[n] == Place::Start && mentions(std::slice::from_ref(&body[*i]), &kept))
            });
        }
        if cands.len() == before {
            break;
        }
    }
    if cands.is_empty() {
        return;
    }
    // A routine staying at its position is declared at the block's start
    // and assigned there; one moved to the start is declared with its
    // closure as the initializer (`forward_code_vars` splits it when an
    // earlier one names it).
    let mut decls = Vec::new();
    let mut starts = Vec::new();
    for (i, name) in &cands {
        let amp = format!("&{name}");
        let mut sub = std::mem::replace(&mut body[*i], Stmt::Block(Vec::new()));
        if let Stmt::SubDecl { scope, .. } = &mut sub {
            *scope = SubScope::Anon;
        }
        let closure = Expr::DoStmt(Box::new(sub));
        match place[name] {
            Place::Here => {
                decls.push(code_var_decl(&amp, None));
                body[*i] = Stmt::Assign {
                    name: amp,
                    expr: closure,
                    op: AssignOp::Assign,
                    target_is_sigilless: false,
                };
            }
            Place::Start => starts.push((*i, code_var_decl(&amp, Some(closure)))),
        }
    }
    // Drop the moved declarations' places, back to front.
    let mut moved: Vec<usize> = starts.iter().map(|(i, _)| *i).collect();
    moved.sort_unstable();
    for i in moved.into_iter().rev() {
        body.remove(i);
    }
    let prefix: Vec<Stmt> = decls
        .into_iter()
        .chain(starts.into_iter().map(|(_, s)| s))
        .collect();
    body.splice(0..0, prefix);
}

/// `my &name = init`, or `my &name;` with no initializer.
// Cost: O(1).
fn code_var_decl(amp: &str, init: Option<Expr>) -> Stmt {
    let has_initializer = init.is_some();
    Stmt::VarDecl {
        name: amp.to_string(),
        anonymous: false,
        expr: init
            .unwrap_or_else(|| Expr::Literal(crate::ast::Literal::from(crate::value::Value::NIL))),
        type_constraint: None,
        is_state: false,
        is_our: false,
        is_dynamic: false,
        is_export: false,
        export_tags: Vec::new(),
        custom_traits: Vec::new(),
        has_initializer,
        constant: None,
        bind: None,
        marks: Default::default(),
        where_constraint: None,
    }
}
