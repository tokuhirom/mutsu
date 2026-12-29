//! `|EXPR` in an argument or list, flattened when the capture or list is
//! built (#19135).
//!
//! Rakudo flattens a slip when it assembles the capture, after every argument
//! has been evaluated: `f(|@p, :t(@p.pop))` binds `[1 2]` and `3` for
//! `@p = 1, 2, 3`, and `(|@p, @p.shift)` is `(2 3 1)`. Emitting `MakeSlip`
//! where the slip is written copied the elements before the later arguments
//! ran. When a later argument can have an effect, the slip's operand is
//! compiled alone -- the argument stack then holds the container itself, which
//! shares its storage with the variable -- and `MakeSlipAt` turns it into the
//! slip in place once the last argument is on the stack.

use super::Compiler;
use crate::ast::Expr;
use crate::opcode::{OpCode, RwArgCallee};
use crate::token_kind::TokenKind;

impl Compiler {
    /// A comma list owns its slips until it can build a concatenation.
    // Cost: O(n), n = items.
    pub(super) fn list_slips(items: &[Expr]) -> Vec<bool> {
        if !items.iter().any(|e| slip_operand(e).is_some()) {
            return Vec::new();
        }
        items.iter().map(|e| slip_operand(e).is_some()).collect()
    }

    // Cost: O(n), n = items.
    pub(super) fn emit_comma_list(&mut self, count: u32, slips: &[bool], arguments: bool) {
        if arguments {
            self.emit_deferred_slips(slips);
        } else if !slips.is_empty() {
            let slots = slips
                .iter()
                .enumerate()
                .filter_map(|(i, &slip)| slip.then_some(i as u32))
                .collect();
            self.code.emit(OpCode::MakeSplicedList { count, slots });
            return;
        }
        self.code.emit(OpCode::MakeArray(count));
    }

    /// Compile a `|EXPR` operand before `MakeSlip` (or `MakeSlipAt`). A finite
    /// subscript slice must carry its elements' cells into the Slip so an
    /// `is rw` parameter can bind them after the argument list is spread.
    pub(super) fn compile_slip_operand(&mut self, operand: &Expr) {
        let cells = self.core_list_cells(operand, super::list_item_cells::kept_source);
        let operand = cells.as_ref().unwrap_or(operand);
        self.compile_expr(operand);
        self.mark_trailing_index_as_invocant_ref(operand, false, true, false);
    }

    /// For each of `args`, whether it is a `|EXPR` slip to flatten after the
    /// arguments that follow it: some later argument is not a plain variable,
    /// literal or word, whose evaluation changes nothing. Empty when none is.
    // Cost: O(a), a = arguments.
    pub(super) fn deferred_slips(args: &[Expr]) -> Vec<bool> {
        let mut deferred = vec![false; args.len()];
        let mut effect_after = false;
        for (i, arg) in args.iter().enumerate().rev() {
            if effect_after && slip_operand(arg).is_some() {
                deferred[i] = true;
            }
            effect_after |= !Self::effect_free_arg(arg);
        }
        if deferred.contains(&true) {
            deferred
        } else {
            Vec::new()
        }
    }

    /// Whether evaluating `arg` changes nothing: a plain term, a pair of
    /// plain terms, or the slip of one.
    // Cost: O(1).
    fn effect_free_arg(arg: &Expr) -> bool {
        match arg {
            Expr::Binary {
                op: TokenKind::FatArrow,
                left,
                right,
                ..
            } => plain_term(left) && plain_term(right),
            Expr::Unary {
                op: TokenKind::Pipe,
                expr,
                ..
            } => plain_term(expr),
            _ => plain_term(arg),
        }
    }

    /// Whether evaluating `expr` changes nothing: a plain term, or an element
    /// of one at a plain subscript.
    // Cost: O(d), d = nested subscripts.
    // ast-walkers: allow -- a spine: follows the subscript chain only
    pub(super) fn effect_free_read(expr: &Expr) -> bool {
        match expr.peel_parens() {
            Expr::Index { target, index, .. } => {
                Self::effect_free_read(target) && plain_term(index.peel_parens())
            }
            term => plain_term(term),
        }
    }

    /// Compile the argument `deferred` marks as a slip flattened later: only
    /// its operand. `false` when it is not one (the caller compiles it as
    /// usual).
    // Cost: O(1) plus compiling the operand.
    pub(super) fn compile_deferred_slip(
        &mut self,
        deferred: &[bool],
        i: usize,
        arg: &Expr,
    ) -> bool {
        let Some(operand) = deferred
            .get(i)
            .copied()
            .unwrap_or(false)
            .then(|| slip_operand(arg))
            .flatten()
        else {
            return false;
        };
        self.compile_slip_operand(operand);
        true
    }

    /// After the last of the arguments is on the stack, flatten each deferred
    /// slip in its place.
    // Cost: O(a), a = arguments.
    pub(super) fn emit_deferred_slips(&mut self, deferred: &[bool]) {
        let last = deferred.len().saturating_sub(1);
        for (i, _) in deferred.iter().enumerate().filter(|(_, d)| **d) {
            self.code.emit(OpCode::MakeSlipAt((last - i) as u32));
        }
    }

    /// `emit_deferred_slips` for the arguments `args` of a call of `callee`: a
    /// slipped Array hands its elements' containers to a callee that binds
    /// them (`OpCode::SlipArgCells`).
    // Cost: O(a), a = arguments.
    pub(super) fn emit_deferred_slip_args(
        &mut self,
        deferred: &[bool],
        args: &[Expr],
        callee: impl Fn(&mut Self) -> RwArgCallee,
    ) {
        let last = deferred.len().saturating_sub(1);
        for (i, _) in deferred.iter().enumerate().filter(|(_, d)| **d) {
            if slip_operand(&args[i]).is_some_and(may_hold_elements) {
                let callee = callee(self);
                self.emit_slip_arg_cells(callee, last as u32, (last - i) as u32);
            }
        }
        self.emit_deferred_slips(deferred);
    }

    /// The `i`th argument `arg` of a call of `callee` was just compiled: when it
    /// is a `|EXPR`, let it hand over its elements' containers
    /// (`OpCode::SlipArgCells`).
    // Cost: O(1).
    pub(super) fn mark_slip_arg(
        &mut self,
        arg: &Expr,
        i: usize,
        callee: impl FnOnce(&mut Self) -> RwArgCallee,
    ) {
        if !slip_operand(arg).is_some_and(may_hold_elements) {
            return;
        }
        let tail = match self.code.ops.as_slice() {
            [.., OpCode::MakeSlip] => 1,
            [.., OpCode::MakeSlip, OpCode::ContainerizePair] => 2,
            _ => return,
        };
        let callee = callee(self);
        // `op_lines` runs parallel to `ops`.
        for _ in 0..tail {
            self.code.ops.pop();
            self.code.op_lines.pop();
        }
        self.emit_slip_arg_cells(callee, i as u32, 0);
        self.code.emit(OpCode::MakeSlip);
        if tail == 2 {
            self.code.emit(OpCode::ContainerizePair);
        }
    }

    // Cost: O(1).
    fn emit_slip_arg_cells(&mut self, callee: RwArgCallee, stack_offset: u32, depth: u32) {
        self.code
            .emit(OpCode::SlipArgCells(Box::new(crate::opcode::SlipArgMark {
                mark: crate::opcode::RwArgCalleeMark {
                    positional: crate::opcode::RWARG_POSITIONAL_UNKNOWN,
                    stack_offset,
                    callee,
                },
                depth,
            })));
    }

    /// `emit_deferred_slips` for the items of a list.
    // Cost: O(a), a = items.
    pub(super) fn emit_deferred_list_slips(&mut self, deferred: &[bool]) {
        let last = deferred.len().saturating_sub(1);
        for (i, _) in deferred.iter().enumerate().filter(|(_, d)| **d) {
            self.code.emit(OpCode::MakeListSlip((last - i) as u32));
        }
    }

    /// `arg` is about to be compiled as an argument of its own.
    // Cost: O(1).
    pub(super) fn note_slip_argument(&mut self, arg: &Expr) {
        self.slip_is_argument = slip_operand(arg).is_some();
    }

    /// `emit_deferred_slips` for a list whose slipped Arrays hand over their
    /// elements' containers.
    // Cost: O(a), a = elements of the list literal.
    pub(super) fn emit_deferred_slip_cells(&mut self, deferred: &[bool]) {
        let last = deferred.len().saturating_sub(1);
        for (i, _) in deferred.iter().enumerate().filter(|(_, d)| **d) {
            self.code.emit(OpCode::ArrayElementCells((last - i) as u32));
        }
    }

    /// `source` was just compiled: when it is a `|EXPR`, make it slip an
    /// Array's element containers instead of copies (#23155).
    // Cost: O(1).
    pub(super) fn mark_trailing_slip_as_cells(&mut self, source: &Expr) {
        if slip_operand(source.peel_parens()).is_some()
            && let [.., before, OpCode::MakeListSlip(0)] = self.code.ops.as_slice()
            // Parentheses already did it for `(|@a)`.
            && !matches!(before, OpCode::ArrayElementCells(0))
        {
            // `op_lines` runs parallel to `ops`.
            self.code.ops.pop();
            self.code.op_lines.pop();
            self.code.emit(OpCode::ArrayElementCells(0));
            self.code.emit(OpCode::MakeListSlip(0));
        }
    }

    /// The item `item` of a capture literal was just compiled: a `|EXPR` hands
    /// over its elements' containers.
    // Cost: O(1).
    pub(super) fn mark_capture_slip(&mut self, item: &Expr) {
        if slip_operand(item).is_some()
            && let [.., OpCode::MakeSlip] = self.code.ops.as_slice()
        {
            // `op_lines` runs parallel to `ops`.
            self.code.ops.pop();
            self.code.op_lines.pop();
            self.code.emit(OpCode::CaptureSlipCells);
        }
    }

    /// `rhs` is about to be compiled as the value the variable `name` takes: an
    /// `@`/`%` variable copies its elements, and the list `$x = flat($x, 4)`
    /// makes must not hold `$x` itself, or it would be its own element.
    // Cost: O(a), a = arguments of a `flat` call; else O(1).
    pub(super) fn note_copied_list(&mut self, name: &str, is_bind: bool, rhs: &Expr) {
        self.slip_elements_copied = !is_bind
            && (name.starts_with('@') || name.starts_with('%'))
            && matches!(rhs.peel_parens(), Expr::ArrayLiteral(_));
        self.flat_into_own_argument = match rhs.peel_parens() {
            Expr::Call {
                name: call, args, ..
            } if !is_bind
                && *call == crate::sym!("flat")
                && args
                    .iter()
                    .any(|arg| matches!(arg.peel_parens(), Expr::Var(var) if var == name)) =>
            {
                args.as_ptr() as usize
            }
            _ => 0,
        };
    }
}

/// A variable, literal or word: reading it changes nothing.
// Cost: O(1).
fn plain_term(expr: &Expr) -> bool {
    matches!(
        expr,
        Expr::Literal(_)
            | Expr::Var(_)
            | Expr::ArrayVar(_)
            | Expr::HashVar(_)
            | Expr::CodeVar(_)
            | Expr::BareWord(_)
    )
}

/// Whether the operand of a `|EXPR` argument may hold elements whose containers
/// nothing else hands over: a `%h` is found by its name (`vm_slip_hash_sources`),
/// and a word (`|c`, a capture's name) holds its containers already.
// Cost: O(1).
fn may_hold_elements(operand: &Expr) -> bool {
    match operand.peel_parens() {
        // The hash of an attribute or a dynamic variable has no slot in the frame.
        Expr::HashVar(name) => name.starts_with(['!', '.', '*']),
        Expr::BareWord(_) | Expr::Literal(_) => false,
        _ => true,
    }
}

/// The operand of a `|EXPR` argument.
// Cost: O(1).
pub(super) fn slip_operand(arg: &Expr) -> Option<&Expr> {
    match arg {
        Expr::Unary {
            op: TokenKind::Pipe,
            expr,
            ..
        } => Some(expr),
        _ => None,
    }
}
