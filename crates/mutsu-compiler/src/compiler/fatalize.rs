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

    /// What a scope's own `use fatal` and `no fatal` leave in force, or `None`
    /// for a scope with neither. The pragma covers
    /// its whole enclosing block, the statements before it included: rakudo
    /// fatalizes `sub s { my $f = mk(); use fatal; 7 }`'s `mk()` (#19910). The
    /// last of several `use fatal` and `no fatal` decides for the scope, and a
    /// nested block's pragma is that block's.
    // Cost: O(s), s = the scope's top-level statements.
    pub(super) fn own_fatal_pragma(stmts: &[Stmt]) -> Option<bool> {
        stmts.iter().rev().find_map(|s| match s {
            Stmt::Use { module, .. } if module == "fatal" => Some(true),
            Stmt::No { module, .. } if module == "fatal" => Some(false),
            _ => None,
        })
    }

    /// Start the body of a unit, routine, closure or package: its own
    /// `use fatal` covers all of it.
    // Cost: O(s), s = the body's top-level statements.
    pub(super) fn enter_fatal_scope(&mut self, stmts: &[Stmt]) {
        let own = Self::own_fatal_pragma(stmts);
        self.fatalize_calls |= own == Some(true);
        self.fatal_pragma_cancelled = own == Some(false);
    }

    /// Compile in a fatal scope: a carrier recompiling a closure body that
    /// was compiled in one (`CompiledCode::fatalize_calls`).
    // Cost: O(1).
    pub fn seed_fatalize_calls(&mut self, on: bool) {
        self.fatalize_calls |= on;
    }

    /// The call-shaped expressions whose result `FATALIZE` sees: a named or
    /// value call, a method call, and an operator, which rakudo compiles as a
    /// call to its `prefix:<...>`/`infix:<...>` routine (`+"a"` and
    /// `5 div 0` throw under `use fatal`, #19910). The forms rakudo compiles
    /// to dedicated ops instead are not calls: short-circuit and
    /// definedness operators, assignment and binding, the comma and pair
    /// constructors, and smartmatch.
    // Cost: O(1).
    pub(super) fn is_fatalizable_call(expr: &Expr) -> bool {
        match expr {
            Expr::Call { .. }
            | Expr::UserRoutineCall { .. }
            | Expr::CallOn { .. }
            | Expr::MethodCall { .. }
            | Expr::DynamicMethodCall { .. } => true,
            // `|@a` makes a Slip, never a Failure; its operand is checked on
            // its own.
            Expr::Unary { op, .. } => !matches!(op, TokenKind::Pipe),
            // A subscript is a call to its `postcircumfix:<...>` routine. An
            // associative one of several dimensions keeps its Failure.
            Expr::Index { target, .. } => !Self::is_desugared_list(target),
            Expr::MultiDimIndex {
                is_positional: true,
                ..
            } => true,
            // Rakudo looks a dynamic variable up through a call, whose
            // Failure for an undeclared one (`X::Dynamic::NotFound`) is
            // fatalized like any other call result.
            Expr::Var(name) | Expr::ArrayVar(name) | Expr::HashVar(name) => name.starts_with('*'),
            Expr::Binary { op, .. } => !matches!(
                op,
                TokenKind::AndAnd
                    | TokenKind::OrOr
                    | TokenKind::XorXor
                    | TokenKind::AndWord
                    | TokenKind::OrWord
                    | TokenKind::AndThen
                    | TokenKind::OrElse
                    | TokenKind::NotAndThen
                    | TokenKind::SlashSlash
                    | TokenKind::Eq
                    | TokenKind::Bind
                    | TokenKind::MatchAssign
                    | TokenKind::PlusEq
                    | TokenKind::MinusEq
                    | TokenKind::TildeEq
                    | TokenKind::StarEq
                    | TokenKind::DotEq
                    | TokenKind::Comma
                    | TokenKind::FatArrow
                    | TokenKind::SmartMatch
                    | TokenKind::BangTilde
            ),
            _ => false,
        }
    }

    /// `fail` in a routine, a closure or a `try` block of a fatal scope is
    /// `die`: rakudo renames the call while it fatalizes the others (#23524),
    /// a call of the program's own `fail` too (#23957).
    // Cost: O(1).
    pub(super) fn fatal_call_name(&self, name: Symbol) -> Symbol {
        if self.fatalize_calls && name == crate::sym!("fail") {
            crate::sym!("die")
        } else {
            name
        }
    }

    /// The call of the program's own `die` that a renamed `fail` makes, or
    /// `None` where `die` is the built-in one.
    // Cost: O(1), or O(a) for a call, a = size of the arguments.
    pub(super) fn user_die_call(&self, error: &Expr) -> Option<Expr> {
        self.has_own_die().then(|| Expr::UserRoutineCall {
            name: crate::sym!("die"),
            args: match error.peel_spelled() {
                Expr::ArrayLiteral(args) => args.clone(),
                _ => vec![error.clone()],
            },
            listop: false,
        })
    }

    /// Whether the program declares a `die` that is visible here.
    // Cost: O(1) expected.
    fn has_own_die(&self) -> bool {
        self.user_listop_shadows.contains("die") || self.amp_binding_in_active_scope("die")
    }

    /// The call [`Self::fatal_call_name`] renames, or `None` for any other
    /// expression.
    // Cost: O(1); O(a) for a renamed call, a = size of its arguments.
    pub(super) fn fatal_call(&self, expr: &Expr) -> Option<Expr> {
        let (Expr::Call { name, args, listop } | Expr::UserRoutineCall { name, args, listop }) =
            expr
        else {
            return None;
        };
        let renamed = self.fatal_call_name(*name);
        if renamed == *name {
            return None;
        }
        let (name, args, listop) = (renamed, args.clone(), *listop);
        Some(if self.has_own_die() {
            Expr::UserRoutineCall { name, args, listop }
        } else {
            Expr::Call { name, args, listop }
        })
    }

    /// Whether a subscript's target is the staging list of a destructuring
    /// (`my ($a, $b) = @s`), which rakudo assigns without a subscript call.
    // Cost: O(1).
    fn is_desugared_list(target: &Expr) -> bool {
        matches!(target, Expr::Var(name) | Expr::ArrayVar(name) | Expr::HashVar(name)
            if name.starts_with("__"))
    }

    /// The Failure check of a topic (`given @a[0]`) that is an element read
    /// into the topic without compiling its subscript as an expression.
    // Cost: O(1).
    pub(super) fn fatalize_element_topic(&mut self, topic: &Expr) {
        if !self.fatalize_active() {
            return;
        }
        if let Expr::Index {
            index,
            is_positional: true,
            ..
        } = topic
            && Self::for_index_is_slice(index)
        {
            self.emit_slice_fatalize(None);
        } else {
            self.code.emit(OpCode::FatalizeCallResult);
        }
    }

    /// Whether a loop whose body is `body` checks its elements in a fatal
    /// scope: rakudo runs a body with a FIRST, NEXT or LAST phaser another way,
    /// which does not.
    // Cost: O(s), s = the body's own statements.
    pub(super) fn loop_fatalizes_items(&self, body: &[Stmt]) -> bool {
        use crate::ast::PhaserKind;
        self.fatalize_active()
            && !body.iter().any(|stmt| {
                matches!(
                    stmt,
                    Stmt::Phaser {
                        kind: PhaserKind::First | PhaserKind::Next | PhaserKind::Last,
                        ..
                    }
                )
            })
    }

    /// Whether `expr` is a positional subscript of a fatal scope that may be a
    /// slice, whose elements are then checked too: `Some(None)` for a slice by
    /// its spelling, `Some(Some(local))` when only the index's value tells.
    // Cost: O(1).
    pub(super) fn begin_fatal_slice(&mut self, expr: &Expr) -> Option<Option<u32>> {
        // `@s[0, 1]:delete` answers the elements it removed.
        let (subscript, deletes) = match expr {
            Expr::MethodCall { target, name, .. } if *name == crate::sym!("DELETE-KEY") => {
                (&**target, true)
            }
            _ => (expr, false),
        };
        let Expr::Index {
            target,
            index,
            is_positional: true,
            ..
        } = subscript
        else {
            return None;
        };
        if !self.fatalize_active()
            || matches!(**index, Expr::Whatever)
            || Self::is_desugared_list(target)
        {
            return None;
        }
        if Self::for_index_is_slice(index) {
            return Some(None);
        }
        if deletes || matches!(**index, Expr::Literal(_) | Expr::WhateverCurry(..)) {
            return None;
        }
        let slot = self.alloc_fresh_local("__mutsu_fatal_slice");
        self.fatal_slice_indices
            .push((&raw const **index as usize, slot));
        Some(Some(slot))
    }

    /// Record whether the index just compiled selects several elements, when
    /// [`Self::begin_fatal_slice`] asked for it.
    // Cost: O(1).
    pub(super) fn note_fatal_slice_index(&mut self, index: &Expr) {
        if let Some(&(addr, slot)) = self.fatal_slice_indices.last()
            && addr == &raw const *index as usize
        {
            self.fatal_slice_indices.pop();
            self.code.emit(OpCode::NoteSliceIndex(slot));
        }
    }

    /// The check of a slice's elements after its subscript, in a fatal scope.
    // Cost: O(1).
    pub(super) fn emit_slice_fatalize(&mut self, slot: Option<u32>) {
        if self.fatalize_active() {
            self.code.emit(OpCode::FatalizeSlice(slot));
        }
    }

    /// The index of the last emitted op that is not a fatal scope's check of
    /// the value it left.
    // Cost: O(1).
    pub(super) fn last_value_op(&self) -> Option<usize> {
        self.code
            .ops
            .iter()
            .rposition(|op| !matches!(op, OpCode::FatalizeCallResult | OpCode::FatalizeSlice(_)))
    }

    fn exempt_from_fatalize(&mut self, operand: &Expr) {
        self.fatalize_exempt.push(operand as *const Expr as usize);
    }

    /// Exempt the condition a statement is about to test, however the
    /// statement reached its compile (`if f() -> $x`, `repeat { } while f()`).
    // Cost: O(1).
    pub(super) fn exempt_condition(&mut self, cond: &Expr) {
        if self.fatalize_active() {
            self.exempt_from_fatalize(cond);
        }
    }

    /// The condition of a loop used as a value (`do while f() { }`), which
    /// rakudo calls from the loop's iterator: no truth test sees the call
    /// itself, so its Failure is thrown.
    // Cost: O(1); O(n) for a call in a fatal scope, n = nodes of `cond`.
    pub(super) fn value_loop_condition(&self, cond: &Expr) -> Expr {
        if self.fatalize_active() && Self::is_fatalizable_call(cond) {
            Expr::Grouped(Box::new(cond.clone()))
        } else {
            cond.clone()
        }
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
            // `while f() -> $x { }`, parsed as `my $x; while $x = f() { }`.
            Stmt::Block(stmts) => {
                if let [
                    ..,
                    Stmt::VarDecl { name, marks, .. },
                    Stmt::While { cond, .. },
                ] = &stmts[..]
                    && marks.pointy_readonly
                    && let Expr::AssignExpr {
                        name: target, expr, ..
                    } = Self::unnegated(cond)
                    && target == name
                {
                    self.exempt_from_fatalize(expr);
                }
            }
            _ => {}
        }
    }

    /// The condition `until` negates.
    // Cost: O(1).
    fn unnegated(cond: &Expr) -> &Expr {
        match cond {
            Expr::Unary {
                op: TokenKind::Bang,
                expr,
                ..
            } => expr,
            cond => cond,
        }
    }

    /// Compile a `try` block's region: a block fatalizes its call results
    /// (rakudo's `set-fatalize-failures`); the statement form `try EXPR`
    /// does not, and neither does a block with a `no fatal` of its own (#24636).
    // Cost: O(s) over `compile`, s = the body's top-level statements.
    pub(super) fn with_try_fatalize(&mut self, body: &[Stmt], compile: impl FnOnce(&mut Self)) {
        let saved = self.fatalize_calls;
        if !super::require_stubs::is_prefix_try_body(body) {
            self.fatalize_calls |= Self::own_fatal_pragma(body) != Some(false);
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
        // A tail `if` reaches here without `compile_stmt`: its blocks are the
        // routine's inner blocks all the same (#20539).
        let top = self.enter_inner_block_if(!is_statement_modifier);
        self.compile_if_value_body(
            cond,
            then_branch,
            else_branch,
            binding_var,
            is_statement_modifier,
        );
        self.routine_top_stmt = top;
        self.fatalize_exempt.truncate(exempt_mark);
    }
}

/// The call of the built-in `name` (`die`, `fail`) that a statement with more
/// than one argument, or a named one, makes. `None` for the usual form, which
/// has an opcode.
// Cost: O(a), a = size of the arguments.
pub(super) fn call_of_several_args(name: &str, error: &Expr) -> Option<Expr> {
    let is_named = |arg: &Expr| {
        matches!(
            arg.peel_spelled(),
            Expr::Binary {
                op: crate::token_kind::TokenKind::FatArrow,
                ..
            }
        )
    };
    let args = match error.peel_spelled() {
        Expr::ArrayLiteral(args) if args.len() > 1 || args.iter().any(is_named) => args.clone(),
        one if is_named(one) => vec![error.clone()],
        _ => return None,
    };
    Some(Expr::Call {
        name: Symbol::intern(name),
        args,
        listop: true,
    })
}
