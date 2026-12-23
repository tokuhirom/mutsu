//! Operands a later operand of the same call or operator writes (#23322).
//!
//! rakudo passes a variable operand as its container, so `f($n, g())` hands
//! `f` the value `$n` holds once `g` ran. mutsu pushes the value when the
//! operand is reached. Where a later operand can write the variable, the
//! compiler reads the operand again after the last one and puts it in the
//! earlier one's place on the stack ([`OpCode::ReplaceBelow`]); every other
//! operand list compiles as it did.
//!
//! A later operand can write a variable in its own text (`$n, ++$n`), or by
//! running code that captured the variable. For the second the compiler scans
//! the unit once for the variables its routines and closures write.

use crate::ast::{Expr, ParamDef, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_param, walk_stmt};
use crate::opcode::OpCode;
use crate::token_kind::TokenKind;
use std::collections::HashSet;

use super::Compiler;

/// The variables a tree writes, by the key [`operand_key`] gives a read.
#[derive(Default)]
struct WriteScan {
    written: HashSet<String>,
    declared: HashSet<String>,
    /// Collects what the callables of the tree write to variables of their
    /// surroundings, not what the tree itself writes.
    captured_only: bool,
}

impl WriteScan {
    /// Record what `walk` finds inside a callable: the writes to a name the
    /// callable declares itself stay inside it.
    fn callable(&mut self, walk: impl FnOnce(&mut Self)) {
        let mut inner = Self::default();
        walk(&mut inner);
        let Self {
            written, declared, ..
        } = inner;
        self.written
            .extend(written.into_iter().filter(|name| !declared.contains(name)));
    }

    fn write(&mut self, target: &Expr) {
        if self.captured_only {
            return;
        }
        let mut target = target.peel_parens();
        while let Expr::Index { target: base, .. } = target {
            target = base.peel_parens();
        }
        if let Some(key) = operand_key(target) {
            self.written.insert(key);
        }
    }
}

/// The key of a variable: its bare name for a scalar, with the sigil for an
/// array or a hash.
// Cost: O(|name|).
fn operand_key(expr: &Expr) -> Option<String> {
    let read = match expr {
        // The read half of `$x += v`.
        Expr::Unary {
            op: TokenKind::MetaAssignIdentity(_),
            expr,
            ..
        } => expr.as_ref(),
        _ => expr,
    };
    match read {
        Expr::Var(name) => Some(name.clone()),
        Expr::ArrayVar(name) => Some(format!("@{name}")),
        Expr::HashVar(name) => Some(format!("%{name}")),
        _ => None,
    }
}

impl<'ast> Visit<'ast> for WriteScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::SubDecl { .. } | Stmt::MethodDecl { .. } => {
                self.callable(|inner| walk_stmt(inner, stmt));
            }
            _ => walk_stmt(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::Block(_)
            | Expr::AnonSub { .. }
            | Expr::AnonSubParams { .. }
            | Expr::Lambda { .. }
            | Expr::Gather(_) => {
                self.callable(|inner| walk_expr(inner, expr));
                return;
            }
            Expr::IndexAssign { target, .. }
            | Expr::CompoundAssign { target, .. }
            | Expr::PostfixOp {
                op: TokenKind::PlusPlus | TokenKind::MinusMinus,
                expr: target,
            }
            | Expr::Unary {
                op: TokenKind::PlusPlus | TokenKind::MinusMinus,
                expr: target,
                ..
            } => self.write(target),
            _ => {}
        }
        walk_expr(self, expr);
    }

    fn visit_param(&mut self, param: &'ast ParamDef) {
        self.declared.insert(param.name.clone());
        walk_param(self, param);
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        match kind {
            NameKind::AssignTarget if !self.captured_only => {
                self.written.insert(name.to_string());
            }
            NameKind::VarDecl | NameKind::Param | NameKind::BlockParam => {
                self.declared.insert(name.to_string());
            }
            _ => {}
        }
    }
}

/// Whether `expr` is `Type.new(...)` over plain variables other than `self`: a
/// constructor of another object, which has no way to write an attribute of
/// this one.
// Cost: O(a), a = arguments.
fn constructs_from_variables(expr: &Expr) -> bool {
    matches!(expr, Expr::MethodCall { target, name, args, .. }
        if *name == crate::sym!("new")
            && matches!(target.as_ref(), Expr::BareWord(class) if class != "self")
            && args.iter().all(Compiler::cannot_write_variables))
}

/// Whether the text of one of `exprs` writes the variable `key`.
// Cost: O(n), n = size of `exprs`.
fn writes_directly(key: &str, exprs: &[&Expr]) -> bool {
    let mut scan = WriteScan::default();
    for expr in exprs {
        if !Compiler::cannot_write_variables(expr) {
            scan.visit_expr(expr);
        }
    }
    scan.written.contains(key)
}

/// Whether an operand of `operands` reads a scalar that the text of a later
/// one writes. TRIR reads each operand where it stands, so it leaves such a
/// body to the bytecode compiler.
// Cost: O(1) when only the first operand can write a variable, else O(o * n),
// o = operands, n = size of their trees.
pub(crate) fn has_late_write(operands: &[&Expr]) -> bool {
    let Some(last_writer) = operands
        .iter()
        .rposition(|operand| !Compiler::cannot_write_variables(operand))
    else {
        return false;
    };
    (0..last_writer).any(|i| {
        operand_key(operands[i].peel_parens())
            .is_some_and(|key| writes_directly(&key, &operands[i + 1..=last_writer]))
    })
}

/// The variables the routines and closures of `body` write without declaring
/// them.
// Cost: O(n * d), n = size of the tree, d = nesting depth of its callables.
pub(super) fn captured_writes(body: &[Stmt]) -> HashSet<String> {
    let mut scan = WriteScan {
        captured_only: true,
        ..Default::default()
    };
    for stmt in body {
        scan.visit_stmt(stmt);
    }
    scan.written
}

impl Compiler {
    /// After every operand of a call or operator was compiled, one stack entry
    /// each: read again the ones a later operand can write. `compile` emits
    /// operand `i` the way the operand loop did.
    // Cost: O(1) when no operand after the first can write a variable, else
    // O(o * n), o = operands, n = size of their trees.
    pub(super) fn reread_late_written_operands(
        &mut self,
        operands: &[&Expr],
        mut compile: impl FnMut(&mut Self, usize),
    ) {
        let Some(last_writer) = operands
            .iter()
            .rposition(|operand| !Self::cannot_write_variables(operand))
        else {
            return;
        };
        for i in 0..last_writer {
            if self.is_late_written(operands[i], &operands[i + 1..=last_writer]) {
                compile(self, i);
                self.code
                    .emit(OpCode::ReplaceBelow((operands.len() - i) as u32));
            }
        }
    }

    /// [`Self::reread_late_written_operands`] for a method's arguments, and
    /// for its invocant when that is on the stack right below them. A deferred
    /// slip leaves the arguments out of stack order.
    // Cost: as there.
    pub(super) fn reread_late_written_args(
        &mut self,
        invocant: Option<&Expr>,
        args: &[Expr],
        deferred_slips: &[bool],
    ) {
        if !deferred_slips.is_empty() {
            return;
        }
        let before = usize::from(invocant.is_some());
        let operands: Vec<&Expr> = invocant.into_iter().chain(args).collect();
        self.reread_late_written_operands(&operands, |c, i| {
            if i < before {
                c.compile_expr(operands[i]);
            } else {
                c.compile_method_arg(operands[i]);
            }
        });
    }

    /// [`Self::reread_late_written_operands`] for `left OP right`.
    // Cost: as there.
    pub(super) fn reread_late_written_left(&mut self, left: &Expr, right: &Expr) {
        self.reread_late_written_operands(&[left, right], |c, _| c.compile_expr(left));
    }

    /// Whether evaluating `later` can change what the operand `operand` reads,
    /// so that reading it again answers what its container holds.
    // Cost: O(n), n = size of `later`, for a variable or an element with a
    // plain subscript; O(1) for anything else.
    pub(super) fn is_late_written(&self, operand: &Expr, later: &[&Expr]) -> bool {
        let operand = operand.peel_parens();
        let variable = match operand {
            // The element is the one the subscript named when it was reached.
            Expr::Index { target, index, .. }
                if Self::cannot_write_variables(index)
                    && !operand_key(index).is_some_and(|key| self.can_write(&key, later)) =>
            {
                target
            }
            // A bare array or hash is passed as itself.
            Expr::ArrayVar(_) | Expr::HashVar(_) => return false,
            _ => operand,
        };
        !self.is_readonly_param_operand(operand)
            && operand_key(variable).is_some_and(|key| self.can_write(&key, later))
    }

    /// Whether evaluating `later` can write the variable `key`.
    // Cost: O(n), n = size of `later`.
    fn can_write(&self, key: &str, later: &[&Expr]) -> bool {
        // What a closure writes to its own topic says nothing about this one.
        writes_directly(key, later)
            || (key != "_"
                && self.captured_writes.contains(key)
                && later.iter().any(|operand| {
                    !Self::cannot_write_variables(operand)
                        && !(key.starts_with(['!', '.']) && constructs_from_variables(operand))
                }))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn captured(src: &str) -> Vec<String> {
        let (stmts, _) = crate::parse_dispatch::parse_source(src).expect("parses");
        let mut names: Vec<_> = captured_writes(&stmts).into_iter().collect();
        names.sort();
        names
    }

    #[test]
    fn a_routine_that_writes_an_outer_variable_counts() {
        assert_eq!(captured("my $n; sub f { $n = 5 }"), ["n"]);
        assert_eq!(captured("my $n; my &c = { $n++ }"), ["n"]);
        assert_eq!(captured("my $n; my &c = { $n += 2 }"), ["n"]);
        assert_eq!(captured("my $n; sub f($m) { $n += $m }"), ["n"]);
        assert_eq!(captured("my @a; sub f { @a[0] = 5 }"), ["@a"]);
        assert_eq!(
            captured("class C { has $!v; method m { $!v = 1 } }"),
            ["!v"]
        );
    }

    #[test]
    fn a_write_outside_a_callable_or_to_its_own_variable_does_not() {
        assert!(captured("my $n; $n = 5; $n++").is_empty());
        assert!(captured("sub f { my $n; $n = 5; $n++ }").is_empty());
        assert!(captured("sub f($n is copy) { $n++ }").is_empty());
    }
}
