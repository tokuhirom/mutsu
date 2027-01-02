//! The lowering of `ParsedExpr::Supply`: `supply { BODY }` becomes
//! `Supply.on-demand(-> $emitter { BODY })` with the body rewritten around the emitter
//! (ADR-15334).

use crate::ast::{Expr, Stmt, make_anon_sub};
use crate::ast_visit::{
    Visit, VisitMut, walk_expr, walk_expr_mut, walk_stmt, walk_stmt_mut, walk_stmts, walk_stmts_mut,
};
use crate::parser::is_user_declared_sub;
use crate::regex_tree::RegexNode;
use crate::symbol::Symbol;

/// The named argument that marks the `emit` of a `supply { emit EXPR }`, whose
/// block has no other statement.
pub const SOLE_EMIT_MARK: &str = "__mutsu_sole_emit";

/// Prefix of the parameter of a `react` block's closure ([`react_block`]), the
/// `react` counterpart of [`SUPPLY_EMITTER_PREFIX`](crate::parser::SUPPLY_EMITTER_PREFIX).
/// The name differs since the loop that runs a `react` tells its `whenever`
/// callbacks from those of a `supply` by the emitter they captured.
pub const REACT_EMITTER_PREFIX: &str = "__mutsu_react_emitter_";

static SUPPLY_EMITTER_COUNTER: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);

pub(super) fn supply_method_call(body: Vec<Stmt>) -> Expr {
    // `supply { }` takes no signature: `$^a` or `@_` in its block is refused
    // before the lowering (`ast::stray_placeholders`), and one written without
    // a block (`supply emit @_`) reads those of the scope around it. A tree
    // that did not come from source (`EVAL $ast`) passes no such check: its
    // `$^a` stays in a `do` block, which the compiler refuses.
    let is_block = matches!(body.first(), None | Some(Stmt::SetLine(..)));
    if is_block
        && crate::ast::collect_unattached_placeholders(&body)
            .iter()
            .any(|ph| !matches!(ph.as_str(), "@_" | "%_"))
    {
        return Expr::DoBlock {
            body,
            label: None,
            origin: crate::ast::DoBlockOrigin::SourceBlock,
        };
    }
    // Each `supply { ... }` block gets a UNIQUE emitter variable name. The
    // emitter is bound as the on-demand lambda's parameter and `emit` is
    // rewritten to `$emitter.emit(...)`. A shared name would be clobbered when
    // supply blocks nest at runtime: a chained transform
    // `supply { whenever (supply { ... }) { emit ... } }` runs the inner block
    // inside the outer's frame, and with one shared name the outer's `emit`
    // would resolve to the inner emitter (an infinite emit loop). A per-parse
    // unique name keeps each block's `emit` bound to its own emitter.
    let id = SUPPLY_EMITTER_COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    let emitter_name = format!("{}{id}", crate::parser::SUPPLY_EMITTER_PREFIX);
    let lowered_body = rewrite_supply_body(body, &emitter_name);
    Expr::MethodCall {
        target: Box::new(Expr::BareWord("Supply".to_string())),
        name: Symbol::intern("on-demand"),
        args: vec![Expr::Lambda {
            param: emitter_name,
            body: lowered_body,
            is_whatever_code: false,
            param_sigilless: false,
        }],
        modifier: None,
        quoted: false,
        sugar: false,
    }
}

/// The closure a `react { BODY }` hands to whoever waits for it: the block of
/// `supply { BODY }`, which rakudo makes of it too. Its `CLOSE` phasers are
/// registered on the emitter; an `emit` and a `done` stay the calls they are
/// and reach the block by the way of a routine it calls, since the event loop
/// that runs the block on the waiting thread has no taps for the emitter to end.
// Cost: O(n), n = size of the body's subtree.
pub fn react_block(mut stmts: Vec<Stmt>) -> Expr {
    // Named while the block compiles: in a module whose compile is cached, the
    // name must be the one every process gives it.
    let id = if crate::compile_session::in_content_session() {
        crate::compile_session::mint()
    } else {
        SUPPLY_EMITTER_COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
    };
    let emitter_name = format!("{}{id}", REACT_EMITTER_PREFIX);
    let calls = SupplyBody {
        emitter: &emitter_name,
        depth: 0,
    };
    let closes_first = ends_with_its_only_whenever(&stmts);
    let mut closes = false;
    for stmt in &mut stmts {
        if let Stmt::Phaser {
            kind: crate::ast::PhaserKind::Close,
            body,
            ..
        } = stmt
        {
            let phaser = vec![make_anon_sub(std::mem::take(body))];
            *stmt = Stmt::Expr(calls.emitter_call("__mutsu_register_close_phaser", phaser));
            closes = true;
        }
    }
    if closes_first {
        // Behind the line marker that tells a block's body.
        let at = usize::from(matches!(stmts.first(), Some(Stmt::SetLine(..))));
        let mark = calls.emitter_call("__mutsu_closes_first", Vec::new());
        stmts.insert(at, Stmt::Expr(mark));
    }
    if closes {
        stmts = hoist_close_registrations(stmts);
    }
    Expr::Lambda {
        param: emitter_name,
        body: stmts,
        is_whatever_code: false,
        param_sigilless: false,
    }
}

/// Rewrites a `supply { ... }` body for the on-demand lambda whose parameter
/// is `emitter_name`: `emit`/`done` become calls on that emitter, and a CLOSE
/// phaser becomes its registration, hoisted to the head of its block.
// Cost: O(n), n = size of the body's subtree.
fn rewrite_supply_body(mut stmts: Vec<Stmt>, emitter_name: &str) -> Vec<Stmt> {
    let closes_first = ends_with_its_only_whenever(&stmts);
    let mut written = stmts.iter().filter(|stmt| !stmt.is_marker());
    let sole_emit = matches!(
        (written.next(), written.next()),
        (Some(Stmt::Call { name, .. } | Stmt::Expr(Expr::Call { name, .. })), None)
            if is_builtin_emit(name)
    );
    let mut body = SupplyBody {
        emitter: emitter_name,
        depth: 0,
    };
    body.visit_stmts_mut(&mut stmts);
    if sole_emit
        && let Some(Expr::MethodCall { args, .. }) = stmts.iter_mut().find_map(|stmt| match stmt {
            Stmt::Expr(call) => Some(call),
            _ => None,
        })
    {
        args.push(Expr::Binary {
            left: Box::new(Expr::Literal(crate::ast::Literal::str(
                SOLE_EMIT_MARK.to_string(),
            ))),
            op: crate::token_kind::TokenKind::FatArrow,
            right: Box::new(Expr::Literal(crate::ast::Literal::TRUE)),
            form: crate::ast::BinaryForm::ColonPairTrue,
        });
    }
    if closes_first {
        let mark = body.emitter_call("__mutsu_closes_first", Vec::new());
        // Behind the line marker that tells a block's body.
        let at = usize::from(matches!(stmts.first(), Some(Stmt::SetLine(..))));
        stmts.insert(at, Stmt::Expr(mark));
    }
    stmts
}

/// The supply-body rewrite, on the mutable AST visitor (ADR-10499). It covers
/// everything that runs in the supply block's own frame: statements,
/// conditions, operands, inline and `do` blocks, phaser bodies and `whenever`
/// bodies. It stops where code runs elsewhere:
///
/// - a closure the body merely *builds* (`AnonSub`, `Lambda`,
///   `AnonSubParams`, a `gather`) runs wherever it is later called, which is
///   what the dynamic emitter stack is for;
/// - a nested routine or type declaration. Its `emit`/`done` reach the
///   supply that is running when it is called, through the same dynamic
///   emitter stack (`supply { my sub relay($s) { whenever $s { emit … } };
///   relay(…) }`, as in IO::Notification::Recursive);
/// - a `try` body (see the hook);
/// - a `react`, which a `done` in it ends;
/// - a regex tree, a copy of the regex a match runs (#10550).
struct SupplyBody<'a> {
    emitter: &'a str,
    /// Blocks of the body around the statement being visited, its own included.
    depth: usize,
}

impl SupplyBody<'_> {
    /// `$emitter.NAME(ARGS)`.
    fn emitter_call(&self, name: &str, args: Vec<Expr>) -> Expr {
        Expr::MethodCall {
            target: Box::new(Expr::Var(self.emitter.to_string())),
            name: Symbol::intern(name),
            args,
            modifier: None,
            quoted: false,
            sugar: false,
        }
    }
}

impl SupplyBody<'_> {
    /// `done` inside the supply body: `$emitter.done` and a stop of the body.
    fn emitter_done(&self) -> Stmt {
        Stmt::SyntheticBlock(vec![
            Stmt::Expr(self.emitter_call("done", Vec::new())),
            // Not `Stmt::Return`: a routine-return signal raised from a
            // closure created inside a *method* gets stamped with that
            // method's callable id and escapes past the (long-returned)
            // method frame to the tap as an uncaught `CX::Return` —
            // see todo/tickets/supply-done-in-method-supply-block-escapes-as-cx-return.md.
            // `SupplyBodyDone` is always caught at the raising
            // closure's own frame boundary regardless of nesting.
            Stmt::SupplyBodyDone,
        ])
    }
}

/// Whether the last statement of the `supply` body `stmts` is a `whenever` and
/// the only one of the block, those in its closures and routines included.
/// Rakudo tears such a block down before its `done` (`single-last-whenever`).
// Cost: O(n), n = size of the body's subtree.
fn ends_with_its_only_whenever(stmts: &[Stmt]) -> bool {
    let last = stmts.iter().rev().find(|stmt| !stmt.is_marker());
    if !matches!(last, Some(Stmt::Whenever { .. })) {
        return false;
    }
    let mut count = WheneverCount(0);
    walk_stmts(&mut count, stmts);
    count.0 == 1
}

/// Counts the `whenever`s that belong to one `supply` block: not those of a
/// `supply` or `react` inside it.
struct WheneverCount(usize);

impl<'ast> Visit<'ast> for WheneverCount {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::React { .. } => return,
            Stmt::Whenever { .. } => self.0 += 1,
            _ => {}
        }
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::Lambda { param, .. }
                if param.starts_with(crate::parser::SUPPLY_EMITTER_PREFIX) => {}
            Expr::Ast(node)
                if matches!(node.as_ref(), crate::ast::parsed::ParsedExpr::Supply(_)) => {}
            _ => walk_expr(self, expr),
        }
    }
}

fn is_builtin_emit(name: &Symbol) -> bool {
    name.resolve().as_str() == "emit" && !is_user_declared_sub("emit")
}

impl VisitMut for SupplyBody<'_> {
    // Phasers are set up at block entry, not when control textually reaches
    // them. Hoist the CLOSE phaser registrations of each block to its front so
    // a CLOSE that appears after a (potentially non-terminating) loop is still
    // registered before the loop runs — e.g.
    //   supply { until my $done { emit(...) } CLOSE { $done = True } }
    // relies on the CLOSE phaser being able to break the loop.
    //
    // A registration is hoisted no further than the block's own `my`
    // declarations its body reads, though: the phaser closes over those
    // lexicals, and a closure built before `my $id = ...` runs would capture
    // the not-yet-initialised variable (#10832).
    fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
        self.depth += 1;
        walk_stmts_mut(self, body);
        self.depth -= 1;
        *body = hoist_close_registrations(std::mem::take(body));
    }

    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        match stmt {
            // `.emit` (topic method call) inside a supply block is
            // `$emitter.emit($_<>)`: the invocant of a method is the topic's
            // value, not its container.
            Stmt::Expr(Expr::MethodCall {
                target, name, args, ..
            }) if matches!(target.as_ref(), Expr::Var(n) if n == "_")
                && name.resolve().as_str() == "emit"
                && args.is_empty()
                && !is_user_declared_sub("emit") =>
            {
                *stmt = Stmt::Expr(self.emitter_call(
                    "emit",
                    vec![Expr::ZenSlice(Box::new(Expr::Var("_".to_string())))],
                ));
            }
            // Statement-form `emit ARGS;` becomes `$emitter.emit(ARGS)`.
            Stmt::Call { name, args, .. } if is_builtin_emit(name) => {
                let mut positional: Vec<Expr> = std::mem::take(args)
                    .into_iter()
                    .filter_map(|arg| match arg {
                        crate::ast::CallArg::Positional(expr) => Some(expr),
                        crate::ast::CallArg::Slip(expr) => Some(Expr::Unary {
                            op: crate::token_kind::TokenKind::Pipe,
                            expr: Box::new(expr),
                            word: false,
                        }),
                        _ => None,
                    })
                    .collect();
                for e in &mut positional {
                    walk_expr_mut(self, e);
                }
                *stmt = Stmt::Expr(self.emitter_call("emit", positional));
            }
            Stmt::ReactDone => *stmt = self.emitter_done(),
            // A `done` read back from RakuAST is the bare word, which the
            // compiler resolves (a lexical `&done` shadows it); the parser
            // makes the same choice at parse time with `is_user_declared_sub`.
            Stmt::Expr(Expr::BareWord(word)) if word == "done" && !is_user_declared_sub("done") => {
                *stmt = self.emitter_done();
            }
            // A CLOSE phaser in a `supply { ... }` block registers its body as
            // a close callback on the emitter, to run when the tap is closed
            // or the supply terminates. Rewrite it to a registration call so it
            // survives as a value (a bare phaser compiles to a no-op). One in
            // an inner block, a `whenever`'s included, stays a no-op: rakudo
            // runs the CLOSE phasers of the `supply` block alone (#23406).
            Stmt::Phaser {
                kind: crate::ast::PhaserKind::Close,
                body,
                ..
            } if self.depth == 1 => {
                let mut body = std::mem::take(body);
                self.visit_stmts_mut(&mut body);
                let register = vec![make_anon_sub(body)];
                *stmt = Stmt::Expr(self.emitter_call("__mutsu_register_close_phaser", register));
            }
            // A `react` is a block of its own: a `done` in it ends it, not the
            // `supply` around it.
            Stmt::React { .. } => {}
            // See the type doc: a nested routine or type keeps its `emit`s.
            Stmt::SubDecl { .. }
            | Stmt::MethodDecl { .. }
            | Stmt::ProtoDecl { .. }
            | Stmt::TokenDecl { .. }
            | Stmt::RuleDecl { .. }
            | Stmt::ClassDecl { .. }
            | Stmt::RoleDecl { .. }
            | Stmt::Package { .. }
            | Stmt::AugmentClass { .. } => {}
            _ => walk_stmt_mut(self, stmt),
        }
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        match expr {
            // `emit` within an expression — the ternary
            // `$x ~~ T ?? emit($x) !! die "…"` that Cro's middleware role uses.
            // Leaving it bare fell back to the dynamic emitter stack, which in
            // a pipeline is a neighbouring stage's emitter.
            Expr::Call { name, .. } if is_builtin_emit(name) => {
                walk_expr_mut(self, expr);
                if let Expr::Call { args, .. } = expr {
                    let args = std::mem::take(args);
                    *expr = self.emitter_call("emit", args);
                }
            }
            // See the type doc: these run where they are later called.
            Expr::AnonSub { .. }
            | Expr::AnonSubParams { .. }
            | Expr::Lambda { .. }
            | Expr::Gather(_) => {}
            // A rewritten `done` ends with `SupplyBodyDone`, which the `try`'s
            // own frame would catch, so the supply would keep running; a bare
            // `done` in a `try` reaches the drive loop through the dynamic
            // path instead.
            Expr::Try { .. } => {}
            _ => walk_expr_mut(self, expr),
        }
    }

    fn visit_regex_node_mut(&mut self, _node: &mut RegexNode) {}
}

/// Moves each CLOSE registration up to the earliest point of `stmts` that
/// follows every top-level declaration of a variable its body reads (the head
/// of the block when it reads none), keeping the registrations in source
/// order.
// Cost: O(n * d), n = size of the registrations' subtrees plus the statement
// count, d = names declared at the top level of `stmts`.
fn hoist_close_registrations(stmts: Vec<Stmt>) -> Vec<Stmt> {
    let mut rest: Vec<Stmt> = Vec::with_capacity(stmts.len());
    // (number of `rest` statements the registration goes after, registration)
    let mut closes: Vec<(usize, Stmt)> = Vec::new();
    for stmt in stmts.into_iter().flat_map(split_loop_decl) {
        if !is_close_registration(&stmt) {
            rest.push(stmt);
            continue;
        }
        let mut reads = VarReads::default();
        crate::ast_visit::Visit::visit_stmt(&mut reads, &stmt);
        let after_decl = rest
            .iter()
            .rposition(|s| declared_names(s).iter().any(|n| reads.names.contains(*n)))
            .map_or(0, |i| i + 1);
        let floor = closes.last().map_or(0, |(pos, _)| *pos);
        closes.push((after_decl.max(floor), stmt));
    }
    let mut out = Vec::with_capacity(rest.len() + closes.len());
    let mut closes = closes.into_iter().peekable();
    for (i, stmt) in rest.into_iter().enumerate() {
        while let Some((_, close)) = closes.next_if(|(pos, _)| *pos == i) {
            out.push(close);
        }
        out.push(stmt);
    }
    out.extend(closes.map(|(_, close)| close));
    out
}

/// `until my $done { ... }` lowers to a non-lexical
/// [`Stmt::LoopCondDeclGroup`] (the variable lives in the enclosing block). Hoisting a CLOSE registration
/// must be able to land *between* the two -- after the declaration it reads but
/// before the loop that may never end -- so split the pair into two statements.
fn split_loop_decl(stmt: Stmt) -> Vec<Stmt> {
    match stmt {
        Stmt::LoopCondDeclGroup(inner) => inner,
        other => vec![other],
    }
}

/// The variables a statement declares at its own level, spelled the way
/// [`VarReads`] records a read (a scalar without its sigil).
fn declared_names(stmt: &Stmt) -> Vec<&str> {
    match stmt {
        Stmt::VarDecl { name, .. } => vec![name.as_str()],
        crate::ast::sequence!(inner) => inner
            .iter()
            .filter_map(|s| match s {
                Stmt::VarDecl { name, .. } => Some(name.as_str()),
                _ => None,
            })
            .collect(),
        _ => Vec::new(),
    }
}

/// Every variable a subtree reads or assigns, in `VarDecl` spelling: `$x` as `x`, `@a`
/// as `@a`, `%h` as `%h`.
#[derive(Default)]
struct VarReads {
    names: std::collections::HashSet<String>,
}

impl<'ast> crate::ast_visit::Visit<'ast> for VarReads {
    fn visit_name(&mut self, name: &str, kind: crate::ast_visit::NameKind) {
        use crate::ast_visit::NameKind;
        let spelled = match kind {
            // A write names the variable as much as a read does: a phaser
            // that only assigns (`CLOSE { $done = True }`) still closes over it.
            NameKind::Var | NameKind::AssignTarget => name.to_string(),
            NameKind::ArrayVar => format!("@{name}"),
            NameKind::HashVar => format!("%{name}"),
            _ => return,
        };
        self.names.insert(spelled);
    }
}

/// True if `stmt` is the registration call a CLOSE phaser is lowered to.
fn is_close_registration(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::Expr(Expr::MethodCall { name, .. })
            if name.resolve().as_str() == "__mutsu_register_close_phaser"
    )
}
