//! Fatalized call results (#18624).
//!
//! Rakudo compiles a `try` block (`set-fatalize-failures`) and a `use fatal`
//! scope so that every *call* result passes `FATALIZE`, whose
//! `Failure:D` candidate throws the Failure's exception whether or not the
//! Failure was handled. A bare variable read is not a call, so
//! `try { $handled }` keeps its Failure (#18604). The rule is syntactic, so it
//! lives here: in a fatal scope the compiler emits
//! [`OpCode::FatalizeCallResult`] after each call expression.
//!
//! Rakudo exempts the direct operand of a truth or definedness test: the
//! left side of `&&`, `||`, `//`, `and` and `or`, the condition of `if`,
//! `unless`, `while`, `until` and `?? !!`, and the operand of prefix `!`, `?`,
//! `so`, `not` and `defined`. Parenthesizing the operand (`(r()) || 5`) or
//! nesting it (`r() + 0 || 5`) fatalizes it again.
use super::*;

impl Compiler {
    /// Whether call results are fatalized at the point being compiled.
    // Cost: O(1).
    pub(super) fn fatalize_active(&self) -> bool {
        self.fatalize_calls || self.fatal_pragma_active
    }

    /// Compile in a fatal scope: a carrier recompiling a closure body that
    /// was compiled in one (`CompiledCode::fatalize_calls`).
    // Cost: O(1).
    pub(crate) fn seed_fatalize_calls(&mut self, on: bool) {
        self.fatalize_calls |= on;
    }

    /// The call-shaped expressions whose result `FATALIZE` sees: a named or
    /// value call and a method call.
    // Cost: O(1).
    pub(super) fn is_fatalizable_call(expr: &Expr) -> bool {
        matches!(
            expr,
            Expr::Call { .. }
                | Expr::UserRoutineCall { .. }
                | Expr::CallOn { .. }
                | Expr::MethodCall { .. }
                | Expr::DynamicMethodCall { .. }
        )
    }

    fn exempt_from_fatalize(&mut self, operand: &Expr) {
        self.fatalize_exempt.push(operand as *const Expr as usize);
    }

    /// Whether `expr` is an exempt operand; drains its entry.
    // Cost: O(e), e = exempt operands pending (at most a few).
    pub(super) fn take_fatalize_exempt(&mut self, expr: &Expr) -> bool {
        let addr = expr as *const Expr as usize;
        match self.fatalize_exempt.iter().rposition(|&a| a == addr) {
            Some(pos) => {
                self.fatalize_exempt.remove(pos);
                true
            }
            None => false,
        }
    }

    /// Record the direct operand an expression tests for truth or
    /// definedness, before the expression compiles it.
    // Cost: O(1).
    pub(super) fn note_fatalize_exempt_operand(&mut self, expr: &Expr) {
        match expr {
            Expr::Binary {
                left,
                op:
                    TokenKind::AndAnd
                    | TokenKind::OrOr
                    | TokenKind::SlashSlash
                    | TokenKind::AndWord
                    | TokenKind::OrWord,
                ..
            } => self.exempt_from_fatalize(left),
            Expr::Unary {
                op: TokenKind::Bang | TokenKind::Question,
                expr,
                ..
            } => self.exempt_from_fatalize(expr),
            Expr::Ternary { cond, .. } => self.exempt_from_fatalize(cond),
            Expr::Call { name, args, .. } if *name == crate::sym!("defined") && args.len() == 1 => {
                self.exempt_from_fatalize(&args[0])
            }
            _ => {}
        }
    }

    /// The statement counterpart of [`Self::note_fatalize_exempt_operand`]:
    /// the condition of `if`/`unless` (and the statement-modifier forms) and
    /// of `while`/`until`.
    // Cost: O(1).
    pub(super) fn note_fatalize_exempt_condition(&mut self, stmt: &Stmt) {
        match stmt {
            Stmt::If { cond, .. } | Stmt::While { cond, .. } => self.exempt_from_fatalize(cond),
            _ => {}
        }
    }

    /// Compile a `try` block's region: a block fatalizes its call results
    /// (rakudo's `set-fatalize-failures`); the statement form `try EXPR`
    /// does not.
    pub(super) fn with_try_fatalize(&mut self, body: &[Stmt], compile: impl FnOnce(&mut Self)) {
        let saved = self.fatalize_calls;
        if !super::require_stubs::is_prefix_try_body(body) {
            self.fatalize_calls = true;
        }
        compile(self);
        self.fatalize_calls = saved;
    }

    /// A value-position `if` (a block's tail), whose condition does not pass
    /// through `compile_stmt`: its condition is a truth test's operand.
    pub(super) fn compile_if_value(
        &mut self,
        cond: &Expr,
        then_branch: &[Stmt],
        else_branch: &[Stmt],
        binding_var: &Option<String>,
        is_statement_modifier: bool,
    ) {
        let exempt_mark = self.fatalize_exempt.len();
        if self.fatalize_active() {
            self.exempt_from_fatalize(cond);
        }
        self.compile_if_value_body(
            cond,
            then_branch,
            else_branch,
            binding_var,
            is_statement_modifier,
        );
        self.fatalize_exempt.truncate(exempt_mark);
    }
}
