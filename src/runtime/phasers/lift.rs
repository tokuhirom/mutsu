//! The two tree walks of the phaser reordering, on the mutable AST visitor
//! (ADR-10499):
//!
//! - [`lift_phasers`] takes the `BEGIN`/`CHECK`/`INIT` phasers out of the
//!   children of one statement list, so they run with that level's phasers;
//! - [`recurse_into_stmt`] reorders every statement list below a statement.
//!
//! Both reach every child. A `CHECK`/`INIT` runs once, at check/init time,
//! wherever it is written (rakudo runs one in a method body, a phaser body, a
//! parameter default or any operand before the mainline), so the lift
//! descends everywhere except into the bodies that are reordered as a level
//! of their own (types and packages) and into the BEGIN/CHECK/INIT phasers
//! the level itself reorders.

use super::{next_temp_name, reorder_recursive};
use crate::ast::{AssignOp, Expr, PhaserKind, Stmt};
use crate::ast_visit::{VisitMut, walk_expr_mut, walk_stmt_mut, walk_stmts_mut};

/// Lift BEGIN/INIT/CHECK phasers from the children of `stmts` (the current
/// level) into the three buckets. A statement-level BEGIN of the current
/// level, or a BEGIN that is a current-level statement's whole expression,
/// stays in source order so the compiler has already recorded preceding
/// constants; one in a child closure body is lifted.
// Cost: O(n), n = size of `stmts`' subtree.
pub(super) fn lift_phasers(
    stmts: &mut [Stmt],
    begin: &mut Vec<Stmt>,
    check: &mut Vec<Stmt>,
    init: &mut Vec<Stmt>,
) {
    let mut lifter = Lifter::new(begin, check, init);
    for stmt in stmts {
        lifter.visit_stmt_mut(stmt);
    }
}

/// Reorder every statement list below `stmt` as a level of its own.
// Cost: O(n), n = size of `stmt`'s subtree.
pub(super) fn recurse_into_stmt(stmt: &mut Stmt) {
    Reorder.visit_stmt_mut(stmt);
}

struct Reorder;

impl VisitMut for Reorder {
    fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
        reorder_recursive(body, false, false);
    }

    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        // A statement-form (`bare`) loop phaser holds the one statement it was
        // written over, which shares the enclosing block's lexical scope;
        // reordering its body as a block would flatten that statement.
        if let Stmt::Phaser {
            kind: PhaserKind::First | PhaserKind::Next | PhaserKind::Last,
            body,
            bare: true,
            ..
        } = stmt
        {
            reorder_recursive(body, false, false);
            return;
        }
        walk_stmt_mut(self, stmt);
    }
}

pub(super) struct Lifter<'a> {
    begin: &'a mut Vec<Stmt>,
    check: &'a mut Vec<Stmt>,
    init: &'a mut Vec<Stmt>,
    /// Inside a child closure body rather than at the current level.
    closure: bool,
    /// A `BEGIN` expression at this position is lifted: false only for the
    /// whole expression of a current-level statement.
    begin_ok: bool,
}

impl<'a> Lifter<'a> {
    /// A lifter at the current level, collecting into the three buckets.
    pub(super) fn new(
        begin: &'a mut Vec<Stmt>,
        check: &'a mut Vec<Stmt>,
        init: &'a mut Vec<Stmt>,
    ) -> Self {
        Self {
            begin,
            check,
            init,
            closure: false,
            begin_ok: false,
        }
    }
}

impl Lifter<'_> {
    fn in_mode(&mut self, closure: bool, f: impl FnOnce(&mut Self)) {
        let saved = (self.closure, self.begin_ok);
        self.closure = closure;
        self.begin_ok = closure;
        f(self);
        (self.closure, self.begin_ok) = saved;
    }

    /// Push the temp's declaration and the assignment of a lifted phaser's
    /// value (`kind`, `body`) to that kind's bucket.
    fn push_lifted(&mut self, temp_name: String, kind: PhaserKind, body: Vec<Stmt>) {
        let bucket = match kind {
            PhaserKind::Begin => &mut *self.begin,
            PhaserKind::Check => &mut *self.check,
            _ => &mut *self.init,
        };
        let own_scalar = ends_with_own_scalar(&body);
        push_temp_phaser(bucket, temp_name, phaser_value(body, kind), own_scalar);
    }
}

impl VisitMut for Lifter<'_> {
    /// Every statement list reached below the current level is a child
    /// closure body: its statement-level CHECK/INIT phasers are extracted.
    fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
        self.in_mode(true, |l| {
            extract_phasers_from_stmts(body, l.check, l.init);
            walk_stmts_mut(l, body);
        });
    }

    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        match stmt {
            // Type and package bodies are reordered as a level of their own
            // (`recurse_into_stmt`), which lifts their phasers there.
            Stmt::ClassDecl { .. }
            | Stmt::RoleDecl { .. }
            | Stmt::Package { .. }
            | Stmt::PackageRuntimeBody { .. }
            | Stmt::AugmentClass { .. } => {}
            // `source_regex` is a copy of the regex the body's literal value
            // carries, and the matcher runs the literal's pattern text, so a
            // phaser is lifted from the tree and the text together.
            Stmt::TokenDecl {
                body, source_regex, ..
            }
            | Stmt::RuleDecl {
                body, source_regex, ..
            } => super::decl_regex::lift_declaration_phasers(
                body,
                source_regex,
                self.check,
                self.init,
            ),
            // The level's own BEGIN/CHECK/INIT phasers are reordered by
            // `reorder_at_level`; their bodies are a level of their own.
            Stmt::Phaser {
                kind: PhaserKind::Begin | PhaserKind::Check | PhaserKind::Init,
                ..
            } => {}
            // A bare block at the current level is transparent when it
            // declares no variables: its phasers lift to this level and its
            // statements follow the current-level rules. A block that
            // declares variables is a scope of its own; it is reordered as
            // its own level.
            Stmt::Block(body) if !self.closure => {
                if !body.iter().any(super::stmt_declares_var) {
                    extract_phasers_from_stmts(body, self.check, self.init);
                    walk_stmts_mut(self, body);
                }
            }
            _ => {
                if !self.closure {
                    self.begin_ok = false;
                }
                let was_phaser = matches!(
                    stmt,
                    Stmt::VarDecl { expr: Expr::PhaserExpr { .. }, .. }
                );
                walk_stmt_mut(self, stmt);
                if was_phaser {
                    mark_bound_to_slot(stmt);
                }
            }
        }
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        if let Expr::PhaserExpr { kind, body } = expr
            && (matches!(kind, PhaserKind::Check | PhaserKind::Init)
                || (self.begin_ok && *kind == PhaserKind::Begin))
        {
            let (kind, body) = (kind.clone(), std::mem::take(body));
            let temp_name = next_temp_name();
            // The phaser's value is what its body produced, not the temp's
            // Scalar: read decontainerized, so `my @a = CHECK (1,2,3)` flattens
            // the list into the array as rakudo does (#20216).
            // A scalar the body declares is handed out as its container.
            *expr = if ends_with_own_scalar(&body) {
                Expr::Var(temp_name.clone())
            } else {
                Expr::ZenSlice(Box::new(Expr::Var(temp_name.clone())))
            };
            self.push_lifted(temp_name, kind, body);
            return;
        }
        match expr {
            // Parentheses group, so a phaser written *inside* a parenthesized
            // expression lifts just as it would unparenthesized -- that is
            // what makes `(gather for ... { INIT take ... })` run its `INIT`
            // at initialisation time rather than per-iteration. A phaser that
            // IS the parenthesized expression is left alone: `is (BEGIN A +
            // 1), 4` evaluates in place, so it still sees the `constant A`
            // declared above it.
            Expr::Grouped(inner) if matches!(inner.as_ref(), Expr::PhaserExpr { .. }) => {}
            // `target`/`rhs` are a model-layer copy of the `expanded` form the
            // compiler runs (RakuAST); lifting from both would run the phaser
            // twice.
            // (`expanded` is an assignment, never itself a phaser.)
            Expr::CompoundAssign { expanded, .. } => {
                let saved = self.begin_ok;
                self.begin_ok = true;
                walk_expr_mut(self, expanded);
                self.begin_ok = saved;
            }
            // A `do` statement (e.g. a string interpolation block) is a simple
            // expression wrapper: a BEGIN in its block is extracted too, and
            // the statement follows the current-level rules.
            Expr::DoStmt(inner) => {
                if let Stmt::Block(body) = inner.as_mut() {
                    extract_begin_from_stmts(body, self.begin);
                }
                self.in_mode(false, |l| l.visit_stmt_mut(inner));
            }
            _ => {
                let saved = self.begin_ok;
                self.begin_ok = true;
                walk_expr_mut(self, expr);
                self.begin_ok = saved;
            }
        }
    }
}

/// The value of a lifted phaser: its body as a `do` block. A CHECK's block
/// carries a sentinel label, so the compiler emits CheckPhaserStart /
/// CheckPhaserEnd and its errors are wrapped in X::Comp::BeginTime.
fn phaser_value(body: Vec<Stmt>, kind: PhaserKind) -> Expr {
    let label = (kind == PhaserKind::Check).then(|| "__mutsu_check_phaser__".to_string());
    // The phaser body's braces are real, but this node is only the vehicle of
    // the `my $tmp; $tmp = do{BODY}` hoist -- the save resolution measured
    // against Rakudo already matches without claiming block identity here
    // (GH-7635).
    Expr::DoBlock {
        body,
        label,
        origin: crate::ast::DoBlockOrigin::Desugar,
    }
}

/// Mark `my $x := <phaser>` as bound to a variable once the phaser's site reads
/// the slot that holds its scalar: the declaration binds the slot's container.
// Cost: O(1).
pub(in crate::runtime) fn mark_bound_to_slot(decl: &mut Stmt) {
    if let Stmt::VarDecl {
        expr: Expr::Var(_),
        bind: Some(crate::ast::bind_decl::BindKind::Scalar),
        marks,
        ..
    } = decl
    {
        marks.bound = true;
    }
}

/// Whether a phaser body's value is a `my` scalar the body itself declares
/// (`BEGIN { my $q = 5; $q }`): the value is that scalar's container, so
/// `my $x := BEGIN {...}` binds a writable variable (#23251).
// Cost: O(s), s = the body's statements.
pub(in crate::runtime) fn ends_with_own_scalar(body: &[Stmt]) -> bool {
    let Some(Stmt::Expr(Expr::Var(tail))) = body.last() else {
        return false;
    };
    crate::compiler::Compiler::is_plain_lexical_name(tail)
        && body.iter().any(|stmt| {
            matches!(
                stmt,
                Stmt::VarDecl {
                    name,
                    is_state: false,
                    is_our: false,
                    constant: None,
                    bind: None,
                    ..
                } if name == tail
            )
        })
}

/// Push `my $temp; $temp = VALUE` for a lifted phaser to `bucket`; a value that
/// is a scalar's container (`own_scalar`, [`ends_with_own_scalar`]) is bound.
fn push_temp_phaser(bucket: &mut Vec<Stmt>, temp_name: String, value: Expr, own_scalar: bool) {
    bucket.push(Stmt::VarDecl { marks: Default::default(),
        anonymous: false,
        name: temp_name.clone(),
        expr: Expr::Literal(crate::ast::Literal::NIL),
        type_constraint: None,
        is_state: false,
        is_our: false,
        is_dynamic: false,
        is_export: false,
        export_tags: vec![],
        custom_traits: vec![],
        has_initializer: false,
        constant: None,
        bind: None,
        where_constraint: None,
    });
    bucket.push(Stmt::Assign {
        name: temp_name,
        expr: value,
        op: if own_scalar {
            AssignOp::Bind
        } else {
            AssignOp::Assign
        },
        target_is_sigilless: false,
    });
}

/// Extract INIT/CHECK statement-level phasers from a stmt list.
/// Replaces extracted phasers with a temp variable expression so the phaser's
/// return value is available in expression context (e.g. string interpolation).
///
/// BEGIN is NOT extracted here because transparent blocks may contain local
/// sub declarations that the BEGIN body references (see begin.t test case
/// with `sub my-uc`). BEGIN is only extracted from `do` statement blocks via
/// [`extract_begin_from_stmts`] and as a phaser expression.
fn extract_phasers_from_stmts(stmts: &mut [Stmt], check: &mut Vec<Stmt>, init: &mut Vec<Stmt>) {
    for stmt in stmts.iter_mut() {
        let Stmt::Phaser {
            kind: kind @ (PhaserKind::Check | PhaserKind::Init),
            body,
            ..
        } = stmt
        else {
            continue;
        };
        let (kind, body) = (kind.clone(), std::mem::take(body));
        let temp_name = next_temp_name();
        *stmt = Stmt::Expr(Expr::Var(temp_name.clone()));
        let bucket = if kind == PhaserKind::Check {
            &mut *check
        } else {
            &mut *init
        };
        let own_scalar = ends_with_own_scalar(&body);
        push_temp_phaser(bucket, temp_name, phaser_value(body, kind), own_scalar);
    }
}

/// Extract BEGIN statement-level phasers from the block of a `do` statement.
/// This is separate from [`extract_phasers_from_stmts`] because BEGIN should
/// only be extracted from such blocks (e.g. string interpolation), not from
/// general blocks which may contain local sub declarations needed by the
/// BEGIN body.
pub(super) fn extract_begin_from_stmts(stmts: &mut [Stmt], begin: &mut Vec<Stmt>) {
    for stmt in stmts.iter_mut() {
        let Stmt::Phaser {
            kind: PhaserKind::Begin,
            body,
            ..
        } = stmt
        else {
            continue;
        };
        let body = std::mem::take(body);
        let temp_name = next_temp_name();
        *stmt = Stmt::Expr(Expr::Var(temp_name.clone()));
        let own_scalar = ends_with_own_scalar(&body);
        push_temp_phaser(begin, temp_name, Expr::desugar_block(body), own_scalar);
    }
}
