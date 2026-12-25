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

use crate::ast::{AssignOp, Expr, ParamDef, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_param, walk_stmt};
use crate::opcode::OpCode;
use crate::token_kind::TokenKind;
use std::borrow::Cow;
use std::collections::HashSet;

use super::Compiler;

/// The variables a tree writes, by the key [`operand_key`] gives a read.
#[derive(Default)]
struct WriteScan {
    written: HashSet<String>,
    declared: HashSet<String>,
    /// The scalars one of which is bound to the other (`$y := $x`), callables
    /// included: a write to either changes both.
    aliased: HashSet<String>,
    /// Every scalar declared with a `:=`, whatever it is bound to.
    bound: HashSet<String>,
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
            written,
            declared,
            aliased,
            bound,
            ..
        } = inner;
        self.aliased.extend(aliased);
        self.bound.extend(bound);
        self.written
            .extend(written.into_iter().filter(|name| !declared.contains(name)));
    }

    /// Record `name := source`.
    // Cost: O(|name|).
    fn alias(&mut self, name: &str, source: &Expr) {
        let mut source = source.peel_parens();
        while let Expr::Index { target, .. } = source {
            source = target.peel_parens();
        }
        if let Some(key) = operand_key(source) {
            self.aliased.insert(name.to_string());
            self.aliased.insert(key);
        }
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
            _ => {
                match stmt {
                    Stmt::VarDecl {
                        name,
                        expr,
                        marks,
                        bind,
                        ..
                    } if marks.bound || bind.is_some() => {
                        if !name.starts_with(['@', '%', '&', '\\']) {
                            self.bound.insert(name.clone());
                        }
                        self.alias(name, expr);
                    }
                    Stmt::Assign {
                        name,
                        expr,
                        op: AssignOp::Bind,
                        ..
                    } => self.alias(name, expr),
                    _ => {}
                }
                walk_stmt(self, stmt);
            }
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
            Expr::AssignExpr {
                name,
                expr,
                is_bind: true,
            } => self.alias(name, expr),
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

/// What the compiler asks about the scalars of a unit.
#[derive(Default)]
pub(super) struct UnitWrites {
    /// The variables the routines and closures write without declaring them,
    /// and those that share a container with another variable.
    pub(super) captured: HashSet<String>,
    /// The scalars declared with a `:=`: one may stand for an Array or a Hash.
    pub(super) bound: HashSet<String>,
}

/// The [`UnitWrites`] of `body`.
// Cost: O(n * d), n = size of the tree, d = nesting depth of its callables.
pub(super) fn unit_writes(body: &[Stmt]) -> UnitWrites {
    let mut scan = WriteScan {
        captured_only: true,
        ..Default::default()
    };
    for stmt in body {
        scan.visit_stmt(stmt);
    }
    scan.written.extend(scan.aliased);
    UnitWrites {
        captured: scan.written,
        bound: scan.bound,
    }
}

impl Compiler {
    /// After every operand of a call or operator was compiled, one stack entry
    /// each: read again the ones a later operand can write. `compile` gets the
    /// expression to read in place of operand `i` and emits it the way the
    /// operand loop emitted that operand.
    // Cost: O(1) when no operand after the first can write a variable, else
    // O(o * n), o = operands, n = size of their trees.
    pub(super) fn reread_late_written_operands(
        &mut self,
        operands: &[&Expr],
        mut compile: impl FnMut(&mut Self, &Expr, usize),
    ) {
        let Some(last_writer) = operands
            .iter()
            .rposition(|operand| !Self::cannot_write_variables(operand))
        else {
            return;
        };
        for i in 0..last_writer {
            if let Some(read) = self.late_read(operands[i], &operands[i + 1..=last_writer]) {
                compile(self, &read, i);
                self.code
                    .emit(OpCode::ReplaceBelow((operands.len() - i) as u32));
            }
        }
    }

    /// [`Self::reread_late_written_operands`] for a method's arguments, and
    /// for its invocant when that is on the stack right below them. A deferred
    /// slip leaves the arguments out of stack order. `invocant` comes with the
    /// name of the method it is compiled for.
    // Cost: as there.
    pub(super) fn reread_late_written_args(
        &mut self,
        invocant: Option<(&Expr, &str)>,
        args: &[Expr],
        deferred_slips: &[bool],
    ) {
        if !deferred_slips.is_empty() {
            return;
        }
        // `@a[0, 1].map({ $_ = 6 })`: the stack holds the elements' containers,
        // which see every later write and must reach the method as they are.
        let invocant = invocant.filter(|(target, method)| {
            !(matches!(target.peel_parens(), Expr::Index { .. })
                && Self::method_iterates_receiver_elements(method))
        });
        let operands: Vec<&Expr> = invocant
            .iter()
            .map(|(target, _)| *target)
            .chain(args)
            .collect();
        self.reread_late_written_operands(&operands, |c, operand, i| {
            if let Some((_, method)) = invocant
                && i == 0
            {
                c.compile_expr(operand);
                c.mark_trailing_index_as_invocant_ref(
                    operand,
                    crate::compile_shared::vivifies_undefined_receiver(method),
                    false,
                    crate::compile_shared::writes_receiver_value(method),
                );
            } else {
                c.compile_method_arg(operand);
            }
        });
    }

    /// [`Self::reread_late_written_operands`] for `left OP right`.
    // Cost: as there.
    pub(super) fn reread_late_written_left(&mut self, left: &Expr, right: &Expr) {
        self.reread_late_written_operands(&[left, right], |c, left, _| c.compile_expr(left));
    }

    /// What to read once `later` ran to get the value `operand` holds then, or
    /// `None` when no operand of `later` can change it. Reading it has no side
    /// effect: an assignment is answered by its variable.
    // Cost: O(n), n = size of `later`; O(1) for an operand that has no
    // container the compiler knows.
    fn late_read<'e>(&self, operand: &'e Expr, later: &[&Expr]) -> Option<Cow<'e, Expr>> {
        let operand = operand.peel_parens();
        match operand {
            Expr::AssignExpr { name, .. } if !name.starts_with(['@', '%', '&', '\\']) => self
                .can_write(name, later)
                .then(|| Cow::Owned(Expr::Var(name.clone()))),
            Expr::CompoundAssign { target, .. } => {
                let target = target.peel_parens();
                (matches!(target, Expr::Var(_)) && self.is_late_written(target, later))
                    .then_some(Cow::Borrowed(target))
            }
            Expr::Itemize(item)
            | Expr::Contextualizer {
                kind: crate::ast::ContextKind::Item,
                inner: item,
            } => (matches!(item.peel_parens(), Expr::Var(_)) && self.is_late_written(item, later))
                .then_some(Cow::Borrowed(operand)),
            Expr::MethodCall {
                target, name, args, ..
            } if *name == crate::sym!("item") && args.is_empty() => {
                (matches!(target.peel_parens(), Expr::Var(_))
                    && self.is_late_written(target, later))
                .then_some(Cow::Borrowed(operand))
            }
            // The same branch is taken again: nothing writes the condition.
            Expr::Ternary {
                cond,
                then_expr,
                else_expr,
            } => {
                let arms = [then_expr.as_ref(), else_expr.as_ref()];
                (Self::cannot_write_variables(cond)
                    && !self.is_late_written(cond, later)
                    && arms.iter().all(|arm| Self::cannot_write_variables(arm))
                    && arms.iter().any(|arm| self.is_late_written(arm, later)))
                .then_some(Cow::Borrowed(operand))
            }
            _ => self
                .is_late_written(operand, later)
                .then_some(Cow::Borrowed(operand)),
        }
    }

    /// Whether evaluating `later` can change what the operand `operand` reads,
    /// so that reading it again answers what its container holds.
    // Cost: O(n), n = size of `later`, for a variable or an element with a
    // plain subscript; O(1) for anything else.
    fn is_late_written(&self, operand: &Expr, later: &[&Expr]) -> bool {
        let operand = operand.peel_parens();
        // A bare array or hash is passed as itself.
        if matches!(operand, Expr::ArrayVar(_) | Expr::HashVar(_)) {
            return false;
        }
        // `@a[0] += v` reads the element.
        let mut variable = Self::peel_assign_identity(operand);
        while let Expr::Index { target, index, .. } = variable {
            // The element is the one the subscripts named when it was reached.
            if !self.subscript_stays(index, later) {
                return false;
            }
            variable = target.peel_parens();
        }
        // The container a call returned: any code may write it.
        if let Expr::Var(name) = Self::peel_assign_identity(variable)
            && crate::ast::call_result::is_call_result_name(name)
        {
            return later.iter().any(|expr| !Self::cannot_write_variables(expr));
        }
        !self.is_readonly_param_operand(operand)
            && operand_key(variable).is_some_and(|key| self.can_write(&key, later))
    }

    /// The variable read by the left side of `$x OP= v`.
    // Cost: O(1).
    fn peel_assign_identity(expr: &Expr) -> &Expr {
        match expr {
            Expr::Unary {
                op: TokenKind::MetaAssignIdentity(_),
                expr,
                ..
            } => expr.as_ref(),
            _ => expr,
        }
    }

    /// Whether the subscript `index` can be evaluated again after `later` to
    /// the same keys: plain values, a list of them, or an operator over two.
    // Cost: O(k * n), k = parts of the subscript, n = size of `later`.
    fn subscript_stays(&self, index: &Expr, later: &[&Expr]) -> bool {
        let stays = |part: &Expr| {
            Self::cannot_write_variables(part)
                && !operand_key(part).is_some_and(|key| self.can_write(&key, later))
        };
        match index.peel_parens() {
            Expr::ArrayLiteral(parts) => parts.iter().all(stays),
            Expr::Binary { left, right, .. } => stays(left) && stays(right),
            part => stays(part),
        }
    }

    /// Whether evaluating `later` can write the variable `key`.
    // Cost: O(n), n = size of `later`.
    fn can_write(&self, key: &str, later: &[&Expr]) -> bool {
        // What a closure writes to its own topic says nothing about this one.
        writes_directly(key, later)
            || (key != "_"
                && self.unit_writes.captured.contains(key)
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
        let mut names: Vec<_> = unit_writes(&stmts).captured.into_iter().collect();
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
    fn a_shared_container_counts() {
        assert_eq!(captured("my $x; my $y := $x;"), ["x", "y"]);
        assert_eq!(captured("sub f { my $x; my $y; $y := $x }"), ["x", "y"]);
        assert!(captured("my $y := 5;").is_empty());
    }

    #[test]
    fn a_write_outside_a_callable_or_to_its_own_variable_does_not() {
        assert!(captured("my $n; $n = 5; $n++").is_empty());
        assert!(captured("sub f { my $n; $n = 5; $n++ }").is_empty());
        assert!(captured("sub f($n is copy) { $n++ }").is_empty());
    }
}
