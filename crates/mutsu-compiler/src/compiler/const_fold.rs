//! Compile-time constant folding and `constant` inlining (ADR-0006 §2.1/§2.2).
//!
//! A binary/unary expression whose operands are all constant scalars is
//! evaluated at emit time and replaced by a single `LoadConst`. The evaluation
//! calls the *same* native operator implementations the VM uses
//! (`builtins::arith_*`, `Interpreter::concat_values`), so Int→BigInt
//! promotion, `Int/Int → Rat`, and Num formatting automatically agree with
//! runtime semantics — no separate "compile-time arithmetic" exists.
//!
//! An operand may also be an in-scope `constant` whose own initializer was a
//! constant scalar (§2.2): its reads compile to `LoadConst` rather than a
//! package lookup, and an `if`/`unless` whose condition becomes constant that
//! way resolves its branch at compile time (`constant DEBUG = False;
//! if DEBUG { note ... }` emits nothing). A branch proved unreachable is only
//! dropped when it declares nothing — raku installs declarations even in a
//! never-taken branch — see [`Compiler::branch_is_droppable`].
//!
//! Safety (ADR-0006 §2.1):
//!
//! - **Operator overrides.** A user `sub infix:<op>` overrides even native
//!   `Int + Int` (roast S06-operator-overloading/infix.t), and mutsu registers
//!   those in a *global* set (`user_declared_infix_ops`), so a declaration
//!   anywhere in the compilation unit can affect any expression in it. Rather
//!   than statically walking the AST for such declarations (a walker that
//!   misses one nested inside a block/sub/class body would fold *wrongly*),
//!   the compiler notices them where they are unavoidably compiled — the
//!   `SubDecl`/`ProtoDecl`/`VarDecl` arms call [`FoldCtx::note_operator_decl`]
//!   — and the unit-level [`Compiler::compile`] simply **recompiles the whole
//!   unit with folding off** if a declaration turned up after something was
//!   folded. Sound by construction, no walker to keep in sync, and the double
//!   compile is paid only by files that declare operators.
//! - **`USER_INFIX_DECLS`.** Any unit compiled *after* a user operator was
//!   registered at runtime (an `EVAL`, a `map` block, a module body) folds
//!   nothing: the process-wide counter the JIT already maintains is non-zero.
//! - **Exceptions are preserved.** An evaluation that fails (`1/0`, overflow to
//!   an error) is simply not folded, so the VM raises it at runtime as before.
//! - **Value types only.** Int/BigInt/Num/Rat/Str/Bool — immutable scalars whose
//!   identity is not observable. Containers/Instances are never folded.
//!
//! Known gap: an operator override *imported from a module* is registered when
//! the `use` executes, i.e. after the consuming unit has already been compiled,
//! so a literal-only expression there is folded against the core operator. This
//! matches what raku does for narrowly-typed multis (the core candidate wins
//! anyway); it diverges only if a module supersedes the operator for the very
//! literal types being folded.

use crate::value::LiteralValueExt;
use crate::value::RegexLitValueExt;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

use super::Compiler;
use crate::ast::{Expr, Stmt};
use crate::token_kind::TokenKind;
use crate::value::{Value, ValueView};

/// Per-compilation-unit constant-folding state, shared with every child
/// (sub/closure body) compiler of the unit.
#[derive(Debug, Default)]
pub struct FoldCtx {
    /// False during the retry pass: fold nothing.
    enabled: AtomicBool,
    /// A user operator (`infix:<+>`, `&infix:<+>`, a runtime-named sub) is
    /// declared somewhere in this unit.
    saw_operator_decl: AtomicBool,
    /// At least one expression was folded in this unit.
    folded: AtomicBool,
    /// The assignment operators (`infix:<+=>`) declared somewhere in this unit:
    /// those are not derived from the operator under the `=`.
    declared_assign_operators: std::sync::Mutex<Vec<String>>,
}

/// `MUTSU_CONST_FOLD=0` turns folding off process-wide (A/B benchmarking and
/// bisecting a suspected fold-related behavior change).
fn folding_allowed() -> bool {
    static ALLOWED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ALLOWED.get_or_init(|| std::env::var("MUTSU_CONST_FOLD").as_deref() != Ok("0"))
}

impl FoldCtx {
    pub fn enabled() -> Self {
        Self {
            enabled: AtomicBool::new(folding_allowed()),
            saw_operator_decl: AtomicBool::new(false),
            folded: AtomicBool::new(false),
            declared_assign_operators: Default::default(),
        }
    }

    /// The context of the second pass over a unit `self` folded too much of.
    pub fn for_retry(&self, refold: bool) -> Self {
        let retry = if refold {
            Self::disabled()
        } else {
            Self::enabled()
        };
        *retry.assign_operators() = std::mem::take(&mut *self.assign_operators());
        retry
    }

    fn assign_operators(&self) -> std::sync::MutexGuard<'_, Vec<String>> {
        self.declared_assign_operators
            .lock()
            .unwrap_or_else(|e| e.into_inner())
    }

    /// Whether the assignment operator `name` (`infix:<+=>`) is the one derived
    /// from `infix:<+>`. Relying on it counts as a fold: a declaration further
    /// down asks for the second pass.
    /// The same answer for a Unicode operator an assignment operator is
    /// derived from (`infix:<×>`): whether it is Rakudo's.
    // Cost: O(d), d = assignment operators declared in the unit.
    pub fn derives_assign_operator(&self, name: &str) -> bool {
        self.note_folded();
        !self
            .assign_operators()
            .iter()
            .any(|declared| declared == name)
    }

    /// Whether the unit declares an operator, as far as it is compiled.
    // Cost: O(1).
    pub fn saw_operator_decl(&self) -> bool {
        self.saw_operator_decl.load(Ordering::Relaxed)
    }

    pub fn is_enabled(&self) -> bool {
        self.enabled.load(Ordering::Relaxed)
    }

    pub fn disabled() -> Self {
        Self {
            enabled: AtomicBool::new(false),
            saw_operator_decl: AtomicBool::new(false),
            folded: AtomicBool::new(false),
            declared_assign_operators: Default::default(),
        }
    }

    /// Record a declaration that may install a user operator. Called for every
    /// sub/proto/variable declaration whose name mentions an operator category,
    /// and for runtime-named subs (`sub ::($name)`), whose name is unknowable.
    pub fn note_operator_decl(&self) {
        self.saw_operator_decl.store(true, Ordering::Relaxed);
    }

    /// Record that a fold was relied upon. Call sites that consult
    /// [`Compiler::const_operand`] outside `try_const_fold_*` (the
    /// literal-argument mask for native multi dispatch) must flag it here, or a
    /// user operator declared *after* them would not trigger the refold pass.
    pub fn note_folded(&self) {
        self.folded.store(true, Ordering::Relaxed);
    }

    /// True when something was folded *and* an operator declaration turned up:
    /// the unit must be recompiled with folding off.
    pub fn needs_refold_pass(&self) -> bool {
        self.folded.load(Ordering::Relaxed) && self.saw_operator_decl.load(Ordering::Relaxed)
    }
}

/// Name of a declaration that could install a user-defined operator.
pub fn declares_operator(name: &str) -> bool {
    name.contains("infix:") || name.contains("prefix:") || name.contains("postfix:")
}

/// How the compiler's tables of constants spell `constant $name`; a sigilless
/// `constant name` is there as `name`.
// Cost: O(|name|).
pub(super) fn scalar_constant_key(name: &str) -> String {
    format!("${name}")
}

impl Compiler {
    /// True when this unit may fold. Cheap enough to call per binary expression.
    ///
    /// Note that [`Compiler::const_operand`] itself does NOT consult this --
    /// its `try_const_fold_*` callers do -- so any other consumer must gate on
    /// this first.
    pub(super) fn const_fold_enabled(&self) -> bool {
        self.fold_ctx.enabled.load(Ordering::Relaxed)
            && !self.fold_ctx.saw_operator_decl.load(Ordering::Relaxed)
            // Any user operator registered anywhere in the process (a module
            // loaded before this EVAL/block was compiled) disables folding.
            // Recorded as a compile input: a cached compile made while no
            // operator was registered must not be reused once one is.
            && super::compile_inputs::no_user_infix_decls()
    }

    /// Fold `left op right` into a single value, or `None` to compile normally.
    pub(super) fn try_const_fold_binary(
        &mut self,
        left: &Expr,
        op: &TokenKind,
        right: &Expr,
    ) -> Option<Value> {
        if !self.const_fold_enabled() {
            return None;
        }
        let l = self.const_operand(left)?;
        let r = self.const_operand(right)?;
        let value = fold_values(op, l, r)?;
        self.fold_ctx.folded.store(true, Ordering::Relaxed);
        Some(value)
    }

    /// Fold a unary literal expression (`-1`, `-(2*3)`).
    pub(super) fn try_const_fold_unary(&mut self, op: &TokenKind, expr: &Expr) -> Option<Value> {
        if !self.const_fold_enabled() {
            return None;
        }
        let value = self.fold_unary(op, expr)?;
        self.fold_ctx.folded.store(true, Ordering::Relaxed);
        Some(value)
    }

    /// The compile-time value of an in-scope `constant` NAME, if it has one
    /// (ADR-0006 §2.2). Only constants whose initializer is itself a constant
    /// *scalar* are tracked; a container constant keeps an observable identity
    /// and is never inlined.
    pub(super) fn constant_value(&self, name: &str) -> Option<&Value> {
        if !self.const_fold_enabled() {
            return None;
        }
        self.compile_time_constant(name)
    }

    /// The compile-time value of an in-scope `constant` NAME, *without* the
    /// `const_fold_enabled` gate.
    ///
    /// Inlining a constant read is an optimization, so it is switched off with
    /// folding (`MUTSU_CONST_FOLD=0`, or a unit that declares its own
    /// operators). BEGIN-time interpolation of an adverb value into a variable
    /// *name* (`$a:foo«$c»`, `compiler::adverb_interp`) is not an optimization
    /// — it decides which variable the program is talking about — so it reads
    /// the same environment unconditionally.
    pub(super) fn compile_time_constant(&self, name: &str) -> Option<&Value> {
        // A sigil-less `constant DEBUG` lives under its term key (#9962), so a
        // `my $DEBUG` / a parameter `$DEBUG` holding the plain `DEBUG` key is a
        // different symbol and does not shadow it. What does is a term-key
        // local that is not an in-scope constant (an inner non-foldable
        // constant is forgotten by `note_constant_decl` instead) and, below, a
        // sigil-less binding of the same spelling.
        if !self.constant_vars_in_scope.contains(name)
            && self
                .local_map
                .contains_key(crate::term_names::term_key(name).as_str())
        {
            return None;
        }
        if self.sigilless_locals.contains(name) {
            return None;
        }
        if let Some(constant) = self.type_body_constant(name) {
            return constant.value.as_ref();
        }
        self.constant_values
            .get(name)
            .or_else(|| self.outer_constant_values.get(name))
    }

    /// Record `constant NAME = <expr>` when its value is a constant scalar, so
    /// later reads compile to `LoadConst` instead of a package/global lookup.
    ///
    /// Recorded even when folding is off: `compile_time_constant` (BEGIN-time
    /// adverb-value interpolation) needs the value regardless, and nothing
    /// else reads `constant_values` without going through the gated
    /// [`Compiler::constant_value`].
    pub(super) fn note_constant_decl(&mut self, name: &str, init: &Expr) {
        match self.const_operand(init) {
            Some(value) => {
                self.constant_values.insert(name.to_string(), value);
            }
            // A non-constant initializer (`constant NOW = now`) shadows any outer
            // same-named constant's value: reads of it must not inline.
            None => self.forget_constant(name),
        }
    }

    /// An ordinary declaration of `name` (a `my`/`state` variable) shadows a
    /// same-named constant — stop inlining it.
    pub(super) fn forget_constant(&mut self, name: &str) {
        self.constant_values.remove(name);
        self.outer_constant_values.remove(name);
    }

    /// Evaluate an expression to a constant scalar, resolving in-scope
    /// `constant` reads. `None` = not a compile-time constant.
    #[doc(hidden)]
    pub fn const_operand(&self, expr: &Expr) -> Option<Value> {
        self.const_operand_mode(expr, false)
    }

    /// [`Compiler::const_operand`] for a BEGIN-time context that is *not* an
    /// optimization: it ignores the folding gate and additionally resolves a
    /// sigilled `constant $c` read (`Expr::Var`). Used only to evaluate the
    /// `(...)`/`[...]` adverb value of an extended identifier, where raku
    /// likewise evaluates the expression before the name exists.
    pub(super) fn const_operand_begin_time(&self, expr: &Expr) -> Option<Value> {
        self.const_operand_mode(expr, true)
    }

    // ast-walkers: allow -- a constant evaluator: folds operands, an unknown node ends it
    fn const_operand_mode(&self, expr: &Expr, begin_time: bool) -> Option<Value> {
        match expr {
            Expr::Literal(v) | Expr::LiteralSrc(v, _) => {
                const_scalar(&(v.to_value())).then(|| v.to_value().clone())
            }
            // A value the parse computed (`constant LOW = -1`).
            Expr::Host(v) => {
                use crate::value::HostValueExt;
                const_scalar(v.value()).then(|| v.value().clone())
            }
            Expr::RegexLiteral { value, .. } => {
                let value = value.to_value();
                const_scalar(&value).then_some(value)
            }
            Expr::Grouped(inner) => self.const_operand_mode(inner, begin_time),
            Expr::Unary { op, expr, .. } => self.fold_unary_mode(op, expr, begin_time),
            Expr::Binary {
                left, op, right, ..
            } => {
                let l = self.const_operand_mode(left, begin_time)?;
                let r = self.const_operand_mode(right, begin_time)?;
                fold_values(op, l, r)
            }
            // Only sigilless constant reads (`constant DEBUG = False`) resolve
            // in the ordinary folding mode. A `constant $x` is read as
            // `Expr::Var`, which shares its `local_map` key with an ordinary
            // `my $x`, so inlining it would need shadowing rules the folder
            // does not have (ADR-0006 §2.2) — it is left alone there and only
            // resolved in the BEGIN-time mode, whose result is a *name*, not a
            // value substituted into running code.
            Expr::BareWord(name) => self.lookup_const(name, begin_time).cloned(),
            Expr::Var(name) if begin_time => self
                .compile_time_constant(&scalar_constant_key(name))
                .cloned(),
            _ => None,
        }
    }

    fn lookup_const(&self, name: &str, begin_time: bool) -> Option<&Value> {
        if begin_time {
            self.compile_time_constant(name)
        } else {
            self.constant_value(name)
        }
    }

    fn fold_unary(&self, op: &TokenKind, expr: &Expr) -> Option<Value> {
        self.fold_unary_mode(op, expr, false)
    }

    fn fold_unary_mode(&self, op: &TokenKind, expr: &Expr, begin_time: bool) -> Option<Value> {
        let value = self.const_operand_mode(expr, begin_time)?;
        match op {
            // `-"3"` goes through the VM's string→numeric coercion (which can
            // raise X::Str::Numeric), so only numeric constants fold.
            TokenKind::Minus if const_numeric(&value) => crate::compile_hooks::fold_negate(value),
            TokenKind::Bang => Some(Value::truth(!value.truthy())),
            _ => None,
        }
    }

    /// The values of the constants code nested here can see. A sigilless
    /// variable of this frame hides the constant of its name, and so does a
    /// term of the type body that is being compiled.
    // Cost: O(n), n = the constants with a known value.
    pub(super) fn visible_constant_values(&self) -> crate::value::ValueMap {
        self.outer_constant_values
            .iter()
            .chain(self.constant_values.iter())
            .filter(|(name, _)| !self.sigilless_locals.contains(name.as_str()))
            .filter(|(name, _)| !self.type_body_declares_term(name))
            .map(|(name, value)| (name.clone(), value.clone()))
            .collect()
    }

    /// Share this unit's fold state with a child (sub/closure body) compiler.
    /// The child also inherits the constants visible at its definition point, so
    /// a `constant DEBUG` read inside a sub body still inlines.
    pub(super) fn inherit_fold_ctx(&self, child: &mut Compiler) {
        child.fold_ctx = Arc::clone(&self.fold_ctx);
        child.fold_root = false;
        // The unit's `use` record travels with the fold state, and for the same
        // reason: a `use` compiled into a closure or sub body belongs to this
        // unit's BEGIN-time preload set (GH-8201).
        child.unit_use_ctx = Arc::clone(&self.unit_use_ctx);
        child.outer_constant_values = self.visible_constant_values();
        child.outer_type_aliases = self
            .outer_type_aliases
            .iter()
            .chain(self.type_aliases.iter())
            .map(|(k, v)| (k.clone(), v.clone()))
            .collect();
    }

    /// The `if`/`unless` condition's compile-time truth value, if it has one
    /// (ADR-0006 §2.2 — `constant DEBUG = False; if DEBUG {...}`).
    pub(super) fn const_condition(&self, cond: &Expr) -> Option<bool> {
        self.const_operand(cond).map(|v| v.truthy())
    }

    /// Whether a branch that a constant condition proved unreachable may simply
    /// not be emitted.
    ///
    /// Raku *compiles* declarations regardless of the branch being taken — a
    /// `sub` or `constant` inside `if False {...}` is still installed — so a
    /// branch is only dropped when it holds nothing but plain expression
    /// statements (the `if DEBUG { note ... }` logging-guard shape). Anything
    /// else (declarations, phasers, control flow, `use`) compiles normally and
    /// the runtime branch stays.
    pub(super) fn branch_is_droppable(stmts: &[Stmt]) -> bool {
        stmts.iter().all(|s| match s {
            Stmt::SetLine(..) => true,
            Stmt::Expr(e) => expr_is_droppable(e),
            Stmt::Say(es) | Stmt::Put(es) | Stmt::Print(es) | Stmt::Note(es) => {
                es.iter().all(expr_is_droppable)
            }
            Stmt::Call { args, .. } => args.iter().all(|a| match a {
                crate::ast::CallArg::Positional(e)
                | crate::ast::CallArg::Invocant(e)
                | crate::ast::CallArg::Slip(e)
                | crate::ast::CallArg::Named { value: Some(e), .. } => expr_is_droppable(e),
                crate::ast::CallArg::Named { value: None, .. } => true,
            }),
            _ => false,
        })
    }

    /// Flag a declaration whose name may install a user-defined operator
    /// (`sub infix:<+>`, `my &prefix:<!>`, ...), disabling folding for the unit.
    pub(super) fn note_operator_decl(&self, name: &str) {
        if declares_operator(name) {
            self.fold_ctx.note_operator_decl();
            if super::assign_operator_routine::replaces_assign_operator(name) {
                self.fold_ctx
                    .assign_operators()
                    .push(name.trim_start_matches('&').to_string());
            }
        }
    }
}

/// Whether an expression is free of anything Raku installs at *compile* time
/// (a declaration, an embedded block that could hold one, a phaser), so a
/// constant-false branch containing it can simply not be emitted. Deliberately
/// a small whitelist: an expression form not listed here keeps the branch.
// Cost: O(n), n = size of `expr`'s subtree.
fn expr_is_droppable(expr: &Expr) -> bool {
    struct DroppableScan {
        droppable: bool,
    }
    impl<'ast> crate::ast_visit::Visit<'ast> for DroppableScan {
        fn visit_expr(&mut self, expr: &'ast Expr) {
            if !self.droppable {
                return;
            }
            match expr {
                // Leaves: nothing below them is compiled on its own.
                Expr::Literal(_)
                | Expr::LiteralSrc(..)
                | Expr::RegexLiteral { .. }
                | Expr::Var(_)
                | Expr::ArrayVar(_)
                | Expr::HashVar(_)
                | Expr::BareWord(_) => {}
                Expr::Grouped(_)
                | Expr::StringInterpolation(_)
                | Expr::Unary { .. }
                | Expr::Binary { .. }
                | Expr::Call { .. }
                | Expr::UserRoutineCall { .. } => crate::ast_visit::walk_expr(self, expr),
                _ => self.droppable = false,
            }
        }
    }
    let mut scan = DroppableScan { droppable: true };
    crate::ast_visit::Visit::visit_expr(&mut scan, expr);
    scan.droppable
}

/// Scalar whose value is fully determined at compile time and whose identity is
/// not observable.
fn const_scalar(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Rat(..)
            | ValueView::Str(_)
            | ValueView::Bool(_)
    )
}

/// Numeric scalar: arithmetic folds only accept these, so the VM's
/// string→number / type-object coercion bridges (which can raise
/// X::Str::Numeric) are never bypassed.
fn const_numeric(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Int(_) | ValueView::BigInt(_) | ValueView::Num(_) | ValueView::Rat(..)
    )
}

/// Apply `op` to two constant scalars using the VM's own operator
/// implementations. `None` = do not fold (unsupported operator, operand type
/// outside the proven-safe set, or an evaluation that raises).
#[doc(hidden)]
pub fn fold_values(op: &TokenKind, l: Value, r: Value) -> Option<Value> {
    match op {
        // Arithmetic: numeric operands only — matches the VM arms, which for
        // Int/Num/Rat/BigInt reduce to exactly these calls (the numeric-bridge
        // coercion in between is the identity for numeric values).
        TokenKind::Plus if const_numeric(&l) && const_numeric(&r) => {
            crate::compile_hooks::fold_binary(crate::compile_hooks::FoldOp::Add, l, r)
        }
        TokenKind::Minus if const_numeric(&l) && const_numeric(&r) => {
            crate::compile_hooks::fold_binary(crate::compile_hooks::FoldOp::Sub, l, r)
        }
        TokenKind::Star if const_numeric(&l) && const_numeric(&r) => {
            crate::compile_hooks::fold_binary(crate::compile_hooks::FoldOp::Mul, l, r)
        }
        TokenKind::Slash if const_numeric(&l) && const_numeric(&r) => {
            crate::compile_hooks::fold_binary(crate::compile_hooks::FoldOp::Div, l, r)
        }
        TokenKind::Percent if const_numeric(&l) && const_numeric(&r) => {
            crate::compile_hooks::fold_binary(crate::compile_hooks::FoldOp::Mod, l, r)
        }
        TokenKind::StarStar if const_numeric(&l) && const_numeric(&r) => {
            crate::compile_hooks::fold_binary(crate::compile_hooks::FoldOp::Pow, l, r)
        }
        // Concatenation: `~` stringifies via `.Stringy`/`.Str`, which for scalar
        // values is exactly what `concat_values` does (only Instances/Packages
        // can dispatch a user method, and those never reach here).
        // A zero-denominator Rational operand dies at run time (GH #9621), so
        // `"a" ~ 1/0` must not fold to `aInf`.
        TokenKind::Tilde => {
            crate::compile_hooks::fold_binary(crate::compile_hooks::FoldOp::Concat, l, r)
        }
        // Numeric comparison: restricted to the Int/Int and Num/Num pairs the VM
        // itself fast-paths, so the folded result is the same expression the VM
        // would evaluate (no Rat/BigInt cross-type comparison logic duplicated).
        TokenKind::EqEq
        | TokenKind::BangEq
        | TokenKind::Lt
        | TokenKind::Lte
        | TokenKind::Gt
        | TokenKind::Gte => fold_compare(op, &l, &r),
        _ => None,
    }
}

fn fold_compare(op: &TokenKind, l: &Value, r: &Value) -> Option<Value> {
    let ord = match (l.view(), r.view()) {
        (ValueView::Int(a), ValueView::Int(b)) => a.cmp(&b),
        (ValueView::Num(a), ValueView::Num(b)) => {
            // NaN is unordered (`partial_cmp` → None): every comparison against
            // it is False, except `!=`, which is True (`NaN != NaN`).
            let Some(ord) = a.partial_cmp(&b) else {
                return Some(Value::truth(matches!(op, TokenKind::BangEq)));
            };
            ord
        }
        _ => return None,
    };
    let result = match op {
        TokenKind::EqEq => ord.is_eq(),
        TokenKind::BangEq => ord.is_ne(),
        TokenKind::Lt => ord.is_lt(),
        TokenKind::Lte => ord.is_le(),
        TokenKind::Gt => ord.is_gt(),
        TokenKind::Gte => ord.is_ge(),
        _ => return None,
    };
    Some(Value::truth(result))
}
