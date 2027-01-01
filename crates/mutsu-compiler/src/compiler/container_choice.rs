//! A conditional, or a symbolic name, where the program wants a container:
//! `f($c ?? $a !! $b)`, `my $r := $::($name)`, `($c ?? $a !! 3, 4)` (#23488).
//!
//! `?? !!` yields the container of the arm it selects, so an argument, a bind
//! source or a list element that is a conditional is the same thing written in
//! each arm. A symbolic name (`$::($name)`, `MY::{$key}`) is a conditional too:
//! the scopes and their variables are known, and the name picks one of them.

use super::Compiler;
use super::dynamic_key_choice::{plain_names_are_lexical, spells_dynamic};
use super::runtime_key_store::KEY_SLOT;
use super::symbolic_name_store::{SymbolicName, symbolic_name};
use crate::ast::{BinaryForm, Expr, IndexSpelling, Literal};
use crate::opcode::{OpCode, RwArgCallee, RwArgCalleeMark};
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

/// The variable or subscript that reads `key` (`$x`, `@y`) of `stash`.
// Cost: O(l), l = the length of the key.
fn entry(stash: &str, key: &str) -> Expr {
    if matches!(stash, "LEXICAL::" | "::" | "MY::")
        && let Some(name) = key.strip_prefix('$').filter(|name| !name.starts_with('*'))
    {
        return Expr::Var(name.to_string());
    }
    stash_entry(stash, Expr::Literal(Literal::str(key.to_string())))
}

/// `stash{key}`.
// Cost: O(1).
fn stash_entry(stash: &str, key: Expr) -> Expr {
    Expr::Index {
        target: Box::new(Expr::PseudoStash(stash.to_string())),
        index: Box::new(key),
        is_positional: false,
        spelling: IndexSpelling::Angle,
    }
}

/// The container `DYNAMIC::{key}` finds for a key that is no `$*x`.
// Cost: O(1).
fn dynamic_entry(key: Expr) -> Expr {
    Expr::Call {
        name: Symbol::intern("__mutsu_dynamic_entry"),
        listop: false,
        args: vec![key],
    }
}

/// Whether `key` is read back from [`Compiler::hold_stash_key`]: the choice was
/// made, and the lookup by name is what is left.
// Cost: O(1).
fn is_held(key: &Expr) -> bool {
    matches!(key, Expr::Var(held) if held.starts_with(KEY_SLOT))
}

/// Whether `expr` is one element of a `@` or `%` variable (`%h<a>`, `@a[$i]`),
/// whose container can be asked for without making the element.
// Cost: O(d), d = the parentheses around `expr`.
fn is_variable_element(expr: &Expr) -> bool {
    matches!(expr.peel_parens(), Expr::Index { target, index, .. }
        if is_aggregate_var(target) && !Compiler::index_expr_is_slice(index))
}

// Cost: O(1).
fn is_aggregate_var(expr: &Expr) -> bool {
    matches!(expr, Expr::ArrayVar(_) | Expr::HashVar(_))
}

/// When the left operand of a short-circuit operator is the result.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum LeftTest {
    /// `//`
    Defined,
    /// `||`, `or`
    True,
    /// `&&`, `and`
    False,
}

/// An expression whose value is one of its operands, container and all.
pub(super) enum Choice<'a> {
    Ternary {
        cond: &'a Expr,
        then_expr: &'a Expr,
        else_expr: &'a Expr,
    },
    ShortCircuit {
        test: LeftTest,
        left: &'a Expr,
        right: &'a Expr,
    },
}

impl<'a> Choice<'a> {
    // Cost: O(d), d = the parentheses around `expr`.
    pub(super) fn of(expr: &'a Expr) -> Option<Self> {
        match expr.peel_parens() {
            Expr::Ternary {
                cond,
                then_expr,
                else_expr,
            } => Some(Self::Ternary {
                cond,
                then_expr,
                else_expr,
            }),
            Expr::Binary {
                left, op, right, ..
            } => {
                let test = match op {
                    TokenKind::SlashSlash => LeftTest::Defined,
                    TokenKind::OrOr | TokenKind::OrWord => LeftTest::True,
                    TokenKind::AndAnd | TokenKind::AndWord => LeftTest::False,
                    _ => return None,
                };
                Some(Self::ShortCircuit { test, left, right })
            }
            _ => None,
        }
    }

    /// The operands the expression may answer.
    // Cost: O(1).
    pub(super) fn arms(&self) -> [&'a Expr; 2] {
        match self {
            Self::Ternary {
                then_expr,
                else_expr,
                ..
            } => [then_expr, else_expr],
            Self::ShortCircuit { left, right, .. } => [left, right],
        }
    }
}

/// What the arms of a conditional leave on the stack.
#[derive(Clone, Copy, PartialEq, Eq)]
enum ArmKind {
    /// The operand itself: an accessor on the left is called once, by the arm,
    /// and its container tested.
    Operand,
    /// The container the operand names: an element of a variable on the left is
    /// read once, by the arm, and its container tested.
    Container,
    /// The marker of an element bind.
    ElementBind,
    Other,
}

// Cost: O(1).
fn is_element(expr: &Expr) -> bool {
    matches!(expr, Expr::Index { .. })
}

/// `a ^^ b ^^ c` as the conditional that names the operand it answers, or
/// `None` for another expression, or one whose operands cannot be read twice.
/// The answer is the one true operand, `Nil` when there are two, and the last
/// operand when there is none.
// Cost: O(n * a), n = size of the operands, a = operands (at most 4).
pub(super) fn xor_as_conditional(expr: &Expr) -> Option<Expr> {
    let expr = expr.peel_parens();
    if !matches!(
        expr,
        Expr::Binary {
            op: TokenKind::XorXor,
            ..
        }
    ) {
        return None;
    }
    let row = expr.flatten_binary_chain(&TokenKind::XorXor);
    if row.len() > 4
        || !row
            .iter()
            .all(|operand| Compiler::choice_reads_twice(operand))
    {
        return None;
    }
    let when = |test: &Expr, then_expr: Expr, else_expr: Expr| Expr::Ternary {
        cond: Box::new(test.clone()),
        then_expr: Box::new(then_expr),
        else_expr: Box::new(else_expr),
    };
    let (last, before) = row.split_last()?;
    let mut answer = (*last).clone();
    for (i, test) in before.iter().enumerate().rev() {
        let alone = row[i + 1..]
            .iter()
            .rev()
            .fold((*test).clone(), |alone, other| {
                when(other, Expr::Literal(Literal::NIL), alone)
            });
        answer = when(test, alone, answer);
    }
    Some(answer)
}

/// The element `target` of `@a[f()] += v`, named through the temporaries in
/// which `expanded` keeps its subscripts.
// Cost: O(n), n = nodes of `target`.
fn element_of_held_subscript(target: &Expr, expanded: &Expr) -> Option<Expr> {
    let Expr::Index { spelling, .. } = target.peel_parens() else {
        return None;
    };
    let Expr::DoBlock { body, .. } = expanded else {
        return None;
    };
    let [
        crate::ast::Stmt::VarDecl { name, .. },
        ..,
        crate::ast::Stmt::Expr(tail),
    ] = body.as_slice()
    else {
        return None;
    };
    // `//=` stores in one arm of a conditional.
    let store = match tail {
        Expr::Ternary {
            then_expr,
            else_expr,
            ..
        } => [then_expr, else_expr]
            .into_iter()
            .find(|arm| matches!(arm.as_ref(), Expr::IndexAssign { .. }))?,
        store => store,
    };
    let Expr::IndexAssign {
        target,
        index,
        is_positional,
        ..
    } = store
    else {
        return None;
    };
    (name.starts_with("__mutsu_idx_")
        && (is_aggregate_var(target) || Compiler::choice_reads_twice(target)))
    .then(|| Expr::Index {
        target: target.clone(),
        index: index.clone(),
        is_positional: *is_positional,
        spelling: *spelling,
    })
}

impl Compiler {
    /// Run `compile` as an expression of its own: what is asked of the bind
    /// source or the argument around it is not asked of `compile`'s operands.
    // Cost: O(1), plus `compile`.
    pub(super) fn outside_container_position<R>(
        &mut self,
        compile: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let saved = (
            std::mem::take(&mut self.scalar_bind_autovivify),
            std::mem::take(&mut self.bind_terminal),
            std::mem::take(&mut self.raw_list_elem_terminal),
            std::mem::take(&mut self.bind_target_direct),
            std::mem::take(&mut self.call_arg_direct),
            std::mem::take(&mut self.suppress_multidim_bind_ref_arg),
        );
        let result = compile(self);
        (
            self.scalar_bind_autovivify,
            self.bind_terminal,
            self.raw_list_elem_terminal,
            self.bind_target_direct,
            self.call_arg_direct,
            self.suppress_multidim_bind_ref_arg,
        ) = saved;
        result
    }

    /// Whether `expr` is a conditional (`?? !!`, `//`, `||`, `&&`) with an arm
    /// that names a container: a scalar variable, an element, an attribute or a
    /// symbolic name.
    // Cost: O(a), a = arms of the conditional.
    pub(super) fn is_container_choice(&self, expr: &Expr) -> bool {
        if let Some(conditional) = xor_as_conditional(expr) {
            return self.is_container_choice(&conditional);
        }
        let Some(choice) = Choice::of(expr) else {
            return false;
        };
        let mut arms = choice.arms().to_vec();
        while let Some(arm) = arms.pop() {
            match Choice::of(arm) {
                Some(choice) => arms.extend(choice.arms()),
                None if self.names_container(arm) => return true,
                None => {}
            }
        }
        false
    }

    /// Whether `expr` chooses between operands of which one is `$_`.
    // Cost: O(a), a = arms of the conditional.
    pub(super) fn chooses_topic(expr: &Expr) -> bool {
        let mut arms = match Choice::of(expr) {
            Some(choice) => choice.arms().to_vec(),
            None => return false,
        };
        while let Some(arm) = arms.pop() {
            match Choice::of(arm) {
                Some(choice) => arms.extend(choice.arms()),
                None if matches!(arm.peel_parens(), Expr::Var(name) if name == "_") => return true,
                None => {}
            }
        }
        false
    }

    /// Whether `arm`, no conditional itself, names a container.
    // Cost: O(1).
    fn names_container(&self, arm: &Expr) -> bool {
        match arm.peel_parens() {
            Expr::Var(name) if !self.is_readonly_scalar_param(name) => true,
            Expr::Index { .. } | Expr::MultiDimIndex { .. } => true,
            Expr::SymbolicDeref { sigil, .. } if sigil == "$" => true,
            source if Self::is_accessor_shaped_arg(source) => true,
            source if self.sigilless_local_container_name(source).is_some() => true,
            Expr::AssignExpr {
                name,
                is_bind: false,
                ..
            } => !name.starts_with(['@', '%', '&']),
            _ => false,
        }
    }

    /// Compile a conditional that chooses between containers, each arm by
    /// `arm`. `false`, with nothing emitted, for any other expression.
    ///
    /// The left operand of `//`, `||` and `&&` is its own test. When it is the
    /// one chosen it is compiled again as an arm, which is why it is first
    /// brought into a form that reads the same twice; one that has none keeps
    /// the value the test read.
    // Cost: O(a), a = arms of the conditional, plus compiling them.
    pub(super) fn compile_container_choice(
        &mut self,
        expr: &Expr,
        arm: impl FnMut(&mut Self, &Expr),
    ) -> bool {
        self.is_container_choice(expr) && self.compile_choice(expr, ArmKind::Operand, arm)
    }

    /// [`Self::compile_container_choice`] for an `arm` that compiles an element
    /// as its container, or as the token of a missing one.
    // Cost: as `compile_container_choice`.
    pub(super) fn compile_chosen_container(
        &mut self,
        expr: &Expr,
        arm: impl FnMut(&mut Self, &Expr),
    ) -> bool {
        self.is_container_choice(expr) && self.compile_choice(expr, ArmKind::Container, arm)
    }

    /// Compile a conditional that an element is bound to (`%h<k> := Any // $y`,
    /// `%h<k> := $c ?? my $ !! []`): each arm is the bound thing and leaves a
    /// bind marker of its own. `false`, with nothing emitted, for any other
    /// expression.
    // Cost: as `compile_container_choice`.
    pub(super) fn compile_element_bind_choice(&mut self, rhs: &Expr) -> bool {
        self.compile_choice(rhs, ArmKind::ElementBind, |c, arm| {
            c.compile_expr(&Expr::IndexBindValue(Box::new(arm.clone())));
        })
    }

    /// [`Self::compile_container_choice`] for an `arm` that leaves `kind` on
    /// the stack.
    // Cost: as `compile_container_choice`.
    fn compile_choice(
        &mut self,
        expr: &Expr,
        kind: ArmKind,
        mut arm: impl FnMut(&mut Self, &Expr),
    ) -> bool {
        let conditional = xor_as_conditional(expr);
        match Choice::of(conditional.as_ref().unwrap_or(expr)) {
            Some(Choice::Ternary {
                cond,
                then_expr,
                else_expr,
            }) => {
                self.outside_container_position(|c| {
                    c.exempt_condition(cond);
                    c.compile_expr(cond)
                });
                let jump_else = self.code.emit(OpCode::JumpIfFalse(0));
                arm(self, then_expr);
                let jump_end = self.code.emit(OpCode::Jump(0));
                self.code.patch_jump(jump_else);
                arm(self, else_expr);
                self.code.patch_jump(jump_end);
            }
            Some(Choice::ShortCircuit { test, left, right }) => {
                // `a // b // c` is one row of operands, each its own test.
                let mut row = vec![right];
                let mut rest = left;
                while let Some(Choice::ShortCircuit {
                    test: inner,
                    left,
                    right,
                }) = Choice::of(rest)
                    && inner == test
                {
                    row.push(right);
                    rest = left;
                }
                let mut chosen = Vec::with_capacity(row.len());
                for operand in std::iter::once(rest).chain(row.drain(1..).rev()) {
                    let tests_container = matches!(kind, ArmKind::Operand | ArmKind::Container)
                        && matches!(operand.peel_parens(), Expr::MethodCall { .. })
                        && Self::is_accessor_shaped_arg(operand)
                        || kind == ArmKind::Container && is_variable_element(operand);
                    let held = if tests_container {
                        arm(self, operand);
                        None
                    } else {
                        self.outside_container_position(|c| {
                            let held = c.hold_operand(operand);
                            let operand = held.as_ref().unwrap_or(operand);
                            c.exempt_condition(operand);
                            c.compile_expr(operand);
                            held
                        })
                    };
                    // `JumpIfNotNil` and `JumpIfTrue` leave the operand in place.
                    let jump = match test {
                        LeftTest::Defined => OpCode::JumpIfNotNil(0),
                        LeftTest::True => OpCode::JumpIfTrue(0),
                        LeftTest::False => {
                            self.code.emit(OpCode::Dup);
                            OpCode::JumpIfFalse(0)
                        }
                    };
                    chosen.push((self.code.emit(jump), held));
                    self.code.emit(OpCode::Pop);
                }
                arm(self, right);
                let mut to_end = vec![self.code.emit(OpCode::Jump(0))];
                for (jump, held) in chosen {
                    self.code.patch_jump(jump);
                    if let Some(held) = held {
                        self.code.emit(OpCode::Pop);
                        arm(self, &held);
                    } else {
                        self.code.emit(OpCode::ContainerizePair);
                        if kind == ArmKind::ElementBind {
                            self.emit_index_bind_sources(&Expr::Literal(Literal::NIL));
                            self.code.emit(OpCode::IndexBindValue);
                        }
                    }
                    to_end.push(self.code.emit(OpCode::Jump(0)));
                }
                for jump in to_end {
                    self.code.patch_jump(jump);
                }
            }
            None => return false,
        }
        true
    }

    /// `operand` in a form that names its container and reads the same twice:
    /// the subscript of an element is evaluated here, once. `None`, with
    /// nothing emitted, for an operand that has no such form.
    // Cost: O(n), n = size of `operand` (it is copied).
    pub(super) fn hold_operand(&mut self, operand: &Expr) -> Option<Expr> {
        let operand = operand.peel_parens();
        if self.sigilless_local_container_name(operand).is_some() {
            return Some(operand.clone());
        }
        if Self::choice_reads_twice(operand) {
            // A conditional is compiled twice, so one of conditionals is not,
            // or the code would double with each level.
            let shallow = Choice::of(operand)
                .is_none_or(|choice| choice.arms().iter().all(|arm| Choice::of(arm).is_none()));
            return (shallow
                && (self.names_container(operand) || self.is_container_choice(operand)))
            .then(|| operand.clone());
        }
        // `@a[f()][g()]`: each subscript of the chain is evaluated once, the
        // innermost first.
        let mut levels = Vec::new();
        let mut base = operand;
        while let Expr::Index {
            target,
            index,
            is_positional,
            spelling,
        } = base
        {
            levels.push((index, *is_positional, *spelling));
            base = target;
            if Self::choice_reads_twice(base) || is_aggregate_var(base) {
                break;
            }
        }
        if levels.is_empty() || !(Self::choice_reads_twice(base) || is_aggregate_var(base)) {
            return None;
        }
        let mut held = base.clone();
        for (index, is_positional, spelling) in levels.into_iter().rev() {
            let (_, index) = self.hold_stash_key(index);
            held = Expr::Index {
                target: Box::new(held),
                index: Box::new(index),
                is_positional,
                spelling,
            };
        }
        Some(held)
    }

    /// Whether evaluating `expr` twice has no effect and names the same
    /// container both times: variables, literals, elements under such
    /// subscripts, and conditionals over those.
    // Cost: O(n), n = nodes of `expr`.
    pub(super) fn choice_reads_twice(expr: &Expr) -> bool {
        let mut pending = vec![expr];
        while let Some(expr) = pending.pop() {
            let expr = expr.peel_parens();
            if let Some(choice) = Choice::of(expr) {
                pending.extend(choice.arms());
                if let Choice::Ternary { cond, .. } = choice {
                    pending.push(cond);
                }
                continue;
            }
            match expr {
                Expr::Var(_) | Expr::Literal(_) => {}
                Expr::Index { target, index, .. } => {
                    pending.push(index);
                    if !is_aggregate_var(target) {
                        pending.push(target);
                    }
                }
                _ => return false,
            }
        }
        true
    }

    /// The expression that names the container of a symbolic name (`$::($n)`),
    /// of a compound assignment (`$k //= 3`, which is run here) or of a pseudo-package's entry under a run-time key (`OUTER::{$n}`): a
    /// variable, or a conditional over the variables the name may be. The name
    /// is evaluated here, once. `None`, with nothing emitted, for any other
    /// expression.
    // Cost: O(n), n = variables in the scopes named, plus compiling the name.
    pub(super) fn symbolic_container_source(&mut self, expr: &Expr) -> Option<Expr> {
        match expr.peel_parens() {
            Expr::SymbolicDerefAssign { sigil, expr, value } if !is_held(expr) => {
                let target = self.symbolic_variable_source(&Expr::SymbolicDeref {
                    sigil: sigil.clone(),
                    expr: expr.clone(),
                })?;
                self.assigned_choice(&target, value)
            }
            // `$o.a = v`
            assign if Self::assigns_through_accessor(assign) => {
                self.assigned_accessor_source(assign)
            }
            // `($c ?? $a !! $b) = v`, `($k //= 3) = v`
            Expr::LvalueCall { form, args } => {
                let Some(crate::lvalue_call::LvalueCall::AssignCallable(call)) =
                    crate::lvalue_call::classify(form.name(), args)
                else {
                    return None;
                };
                let target = call.callable.peel_parens();
                // `((@a[0] = 5) = 6) = 7`: the inner assignments run first.
                if let Some(source) = self.run_assign_to_assigned(target) {
                    return Some(crate::rakuast::lower_expression_assign(
                        crate::ast::parsed::Assign::written(source, args.get(2)?.clone()),
                    ));
                }
                if matches!(target, Expr::CompoundAssign { .. })
                    || Self::assigns_to_element(target)
                    || Self::assigns_through_accessor(target)
                {
                    let source = match target {
                        Expr::CompoundAssign { .. } => self.compound_assigned_source(target)?,
                        _ => self.run_element_assign(target)?,
                    };
                    return Some(crate::rakuast::lower_expression_assign(
                        crate::ast::parsed::Assign::written(source, args.get(2)?.clone()),
                    ));
                }
                if !matches!(target, Expr::Ternary { .. }) || !self.is_container_choice(target) {
                    return None;
                }
                self.assigned_choice(target, args.get(2)?)
            }
            compound @ Expr::CompoundAssign { .. } => self.compound_assigned_source(compound),
            // `(my $x += 1)`: the variable it declared and assigned.
            Expr::DoStmt(stmt)
                if let Some(crate::ast::Stmt::VarDecl { name, .. }) =
                    crate::ast::decl_compound_assign::declared(stmt) =>
            {
                self.compile_stmt(stmt);
                Some(crate::ast::temporize::variable_expr(name))
            }
            chain @ (Expr::Index { .. } | Expr::MultiDimIndex { .. })
                if let Some(held) = self.hold_choice_root(chain) =>
            {
                Some(held)
            }
            expr => self.symbolic_variable_source(expr),
        }
    }

    /// Run the compound assignment `expr` (`$k //= 3`, `l() += 3`), whose
    /// result is the container it assigned to: the expression that names that
    /// one. `None`,
    /// with nothing emitted, for any other expression.
    // Cost: O(n), n = nodes of `expr`.
    fn compound_assigned_source(&mut self, expr: &Expr) -> Option<Expr> {
        let Expr::CompoundAssign {
            target,
            rhs,
            expanded,
            ..
        } = expr
        else {
            return None;
        };
        // `l() += 3`: the temporary bound to what the call returned.
        if let Some(result) = crate::ast::call_result::bound_temporary(expanded) {
            self.outside_container_position(|c| c.compile_expr(expr));
            self.finish_call_result_store(&result);
            return Some(result);
        }
        if let Some(element) = element_of_held_subscript(target, expanded) {
            self.outside_container_position(|c| c.compile_expr(expr));
            self.code.emit(OpCode::Pop);
            return Some(element);
        }
        // `(a += 1)`, `\a` a sigilless variable: what it is bound to.
        let sigilless = self
            .sigilless_local_container_name(target.peel_parens())
            .is_some();
        if !sigilless && !Self::reads_back(target, rhs) {
            return self.run_compound_on_element(expr);
        }
        self.outside_container_position(|c| c.compile_expr(expr));
        self.code.emit(OpCode::Pop);
        Some(target.peel_parens().clone())
    }

    /// Whether `target`, assigned `target OP= rhs`, still names the same
    /// container afterwards: a scalar variable, an accessor of one, or an
    /// element whose subscript `rhs` cannot have changed.
    // Cost: O(n), n = nodes of `target` and `rhs`.
    fn reads_back(target: &Expr, rhs: &Expr) -> bool {
        match target.peel_parens() {
            Expr::Var(_) => true,
            accessor @ Expr::MethodCall { target, .. } => {
                Self::is_accessor_shaped_source(accessor) && matches!(target.as_ref(), Expr::Var(_))
            }
            element @ Expr::Index { index, .. } => {
                Self::choice_reads_twice(element)
                    && (matches!(index.as_ref(), Expr::Literal(_)) || Self::choice_reads_twice(rhs))
            }
            Expr::MultiDimIndex {
                target, dimensions, ..
            } => {
                (is_aggregate_var(target) || Self::choice_reads_twice(target))
                    && dimensions.iter().all(Self::choice_reads_twice)
                    && (dimensions.iter().all(|d| matches!(d, Expr::Literal(_)))
                        || Self::choice_reads_twice(rhs))
            }
            _ => false,
        }
    }

    /// The variable `DYNAMIC::{key}` names: `$*x` under a literal `$*x`,
    /// `$::(...)` under any other key that spells a dynamic, and what the
    /// dynamic scope finds under a plain one.
    // Cost: O(n), n = size of `key`.
    fn dynamic_variable_source(&mut self, key: &Expr) -> Expr {
        if let Expr::Literal(lit) = key
            && let Some(name) = lit.as_str().and_then(|key| key.strip_prefix('$'))
        {
            if name.starts_with('*') && self.local_map.contains_key(name) {
                return Expr::Var(name.to_string());
            }
            return dynamic_entry(key.clone());
        }
        let (_, held) = self.outside_container_position(|c| c.hold_stash_key(key));
        let method = |name: &str, arg: Literal| {
            Box::new(Expr::MethodCall {
                target: Box::new(held.clone()),
                name: Symbol::intern(name),
                args: vec![Expr::Literal(arg)],
                modifier: None,
                quoted: false,
                sugar: false,
            })
        };
        Expr::Ternary {
            cond: method("starts-with", Literal::str("$*".to_string())),
            then_expr: Box::new(Expr::SymbolicDeref {
                sigil: "$".to_string(),
                expr: method("substr", Literal::int(1)),
            }),
            else_expr: Box::new(dynamic_entry(held.clone())),
        }
    }

    /// [`Self::symbolic_container_source`] of a name that is only read.
    // Cost: as `symbolic_container_source`.
    fn symbolic_variable_source(&mut self, expr: &Expr) -> Option<Expr> {
        if let Some(variable) = self.declared_lexical_variable(expr) {
            return Some(variable);
        }
        let (mut stash, key, sigil) = match expr.peel_parens() {
            Expr::SymbolicDeref { sigil, expr } if sigil == "$" && !is_held(expr) => {
                match symbolic_name(sigil, expr)? {
                    SymbolicName::Entry { stash, key } => (stash, key, ""),
                    SymbolicName::AnyLexical => {
                        ("LEXICAL::".to_string(), expr.as_ref().clone(), "$")
                    }
                }
            }
            Expr::Index {
                target,
                index,
                is_positional: false,
                ..
            } if !is_held(index) => {
                let Expr::PseudoStash(stash) = target.as_ref() else {
                    return None;
                };
                if stash != "DYNAMIC::" && matches!(index.as_ref(), Expr::Literal(_)) {
                    return None;
                }
                (stash.clone(), index.as_ref().clone(), "")
            }
            _ => return None,
        };
        let mut may_be_dynamic = false;
        if stash == "DYNAMIC::" {
            // Up to 6.d a key that spells no dynamic names a lexical.
            may_be_dynamic = !matches!(key, Expr::Literal(_)) && plain_names_are_lexical();
            if !may_be_dynamic {
                return Some(self.dynamic_variable_source(&key));
            }
            stash = "LEXICAL::".to_string();
        }
        if let Expr::Literal(lit) = &key {
            let key = lit.as_str()?;
            if stash == "LEXICAL::" && !self.lexical_key_is_declared(key) {
                return None;
            }
            return Some(entry(&stash, key));
        }
        // A caller's variables are known when it calls.
        let callers = stash.replace("CALLERS::", "").replace("CALLER::", "");
        if sigil.is_empty() && callers.is_empty() && !self.in_immediate_block() {
            let (_, held) = self.outside_container_position(|c| c.hold_stash_key(&key));
            return Some(Expr::Call {
                name: Symbol::intern("__mutsu_caller_entry"),
                listop: false,
                args: vec![Expr::Literal(Literal::str(stash)), held],
            });
        }
        let keys = self.stash_variable_keys(&stash)?;
        let (_, held) = self.outside_container_position(|c| c.hold_stash_key(&key));
        // What no variable here is called is looked up by name.
        let otherwise = if sigil.is_empty() {
            stash_entry(&stash, held.clone())
        } else {
            Expr::SymbolicDeref {
                sigil: sigil.to_string(),
                expr: Box::new(held.clone()),
            }
        };
        let choice = keys.iter().rev().fold(otherwise, |rest, key| {
            let Some(name) = key.strip_prefix(sigil) else {
                return rest;
            };
            if !sigil.is_empty() && name.starts_with('*') {
                return rest;
            }
            Expr::Ternary {
                cond: Box::new(Expr::Binary {
                    left: Box::new(held.clone()),
                    op: TokenKind::Ident("eq".to_string()),
                    right: Box::new(Expr::Literal(Literal::str(name.to_string()))),
                    form: BinaryForm::Infix,
                }),
                then_expr: Box::new(entry(&stash, key)),
                else_expr: Box::new(rest),
            }
        });
        if may_be_dynamic {
            let dynamic = self.dynamic_variable_source(&held);
            return Some(Expr::Ternary {
                cond: Box::new(spells_dynamic(&held)),
                then_expr: Box::new(dynamic),
                else_expr: Box::new(choice),
            });
        }
        Some(choice)
    }

    /// Compile an argument that is a conditional or a symbolic name, so that a
    /// parameter which binds its container gets it; `compile` compiles one arm.
    /// `false`, with nothing emitted, for any other argument.
    // Cost: O(a), a = arms of the conditional, plus compiling them.
    pub(super) fn compile_choice_arg(
        &mut self,
        callee: &RwArgCallee,
        positional: Option<u32>,
        below: u32,
        arg: &Expr,
        compile: &dyn Fn(&mut Self, &Expr),
    ) -> bool {
        if let Some(first) = self.begin_late_hoist(arg) {
            if !self.compile_choice_arg(callee, positional, below, &first, compile) {
                compile(self, &first);
            }
            return true;
        }
        if self.compile_late_cell(arg) {
            return true;
        }
        // `item($y)` answers the variable's container, as `$y.item` does.
        if let Some(source) = Self::item_call_argument(arg) {
            self.compile_choice_arg_arm(callee, positional, below, &source, compile);
            return true;
        }
        if let Some(source) = self.symbolic_container_source(arg) {
            self.compile_choice_arg_arm(callee, positional, below, &source, compile);
            return true;
        }
        if Self::is_outer_entry(arg) {
            compile(self, arg);
            self.emit_gated_arg_ref(callee.clone(), positional, below, arg);
            return true;
        }
        self.compile_container_choice(arg, |c, arm| {
            c.compile_choice_arg_arm(callee, positional, below, arm, compile);
        })
    }

    // Cost: O(n), n = nodes of `arm`.
    fn compile_choice_arg_arm(
        &mut self,
        callee: &RwArgCallee,
        positional: Option<u32>,
        below: u32,
        arm: &Expr,
        compile: &dyn Fn(&mut Self, &Expr),
    ) {
        let arm = &*Self::positional_arm(arm);
        if self.compile_choice_arg(callee, positional, below, arm, compile) {
            return;
        }
        compile(self, arm);
        let arm = arm.peel_parens();
        if Self::is_outer_entry(arm) {
            self.emit_gated_arg_ref(callee.clone(), positional, below, arm);
        } else if Self::is_accessor_shaped_arg(arm) || is_element(arm) {
            self.mark_call_on_arg(callee.clone(), positional, below, arm);
        } else {
            self.emit_gated_arg_ref(callee.clone(), positional, below, arm);
        }
    }

    /// The arm of a conditional written as an argument, as an argument of its
    /// own: a pair there is a value (`f($a // :$b)` passes no name). So is the
    /// default of an attribute (`has $.p = k => 3`).
    // Cost: O(n) for a pair, n = its size (it is copied), else O(1).
    pub(super) fn positional_arm(arm: &Expr) -> std::borrow::Cow<'_, Expr> {
        match arm {
            Expr::Binary { op, .. } if *op == crate::token_kind::TokenKind::FatArrow => {
                std::borrow::Cow::Owned(Expr::PositionalPair(Box::new(arm.clone())))
            }
            _ => std::borrow::Cow::Borrowed(arm),
        }
    }

    /// [`Self::compile_choice_arg`] for a method call.
    // Cost: as `compile_choice_arg`.
    pub(super) fn compile_method_choice_arg(
        &mut self,
        method: &str,
        positional: Option<u32>,
        below: u32,
        arg: &Expr,
    ) -> bool {
        if Self::assigns_to_element(arg) {
            self.compile_assigned_method_arg(method, positional, below, arg);
            return true;
        }
        if !self.may_choose_container(arg) {
            return false;
        }
        let name_idx = self
            .code
            .add_constant(crate::value::Value::str(method.to_string()));
        self.compile_choice_arg(
            &RwArgCallee::Method { name_idx },
            positional,
            below,
            arg,
            &|c, arm| c.compile_method_arg_with_escape(arm, Self::is_closure_literal_arg(arm)),
        )
    }

    /// Whether `expr` may be a conditional over containers or a symbolic name:
    /// a cheap test by shape.
    // Cost: O(d), d = the parentheses around `expr`.
    pub(super) fn may_choose_container(&self, expr: &Expr) -> bool {
        matches!(
            expr.peel_parens(),
            Expr::SymbolicDeref { .. }
                | Expr::SymbolicDerefAssign { .. }
                | Expr::LvalueCall { .. }
                | Expr::CompoundAssign { .. }
        ) || Self::assigns_through_accessor(expr)
            || Choice::of(expr).is_some()
            || matches!(expr.peel_parens(), Expr::Index { target, .. }
            if matches!(target.as_ref(), Expr::PseudoStash(_)))
            || Self::is_outer_entry(expr)
            || matches!(expr.peel_parens(), Expr::Call { .. })
                && Self::container_behind_item(expr).is_some()
    }

    /// The argument `item($y)` as `$y.item`, and `item(@a[0])` as the element:
    /// the forms whose container an argument hands over. `None` for any other
    /// expression.
    // Cost: O(n), n = nodes of the variable or element, which is copied.
    pub(super) fn item_call_argument(expr: &Expr) -> Option<Expr> {
        if !matches!(expr.peel_parens(), Expr::Call { .. }) {
            return None;
        }
        let source = Self::container_behind_item(expr)?.clone();
        if !matches!(source, Expr::Var(_)) {
            return Some(source);
        }
        Some(Expr::MethodCall {
            target: Box::new(source),
            name: crate::sym!("item"),
            args: Vec::new(),
            modifier: None,
            quoted: false,
            sugar: false,
        })
    }

    /// `target = value`, written in each arm of `target`; `value` is evaluated
    /// here, once. `None`, with nothing emitted, when an arm is no variable,
    /// element, bare word or `Nil`.
    // Cost: O(a), a = arms of `target`, plus compiling `value`.
    fn assigned_choice(&mut self, target: &Expr, value: &Expr) -> Option<Expr> {
        // The arms from left to right, each with the conditions it follows.
        let mut arms = vec![target];
        let mut leaves = Vec::new();
        while let Some(arm) = arms.pop() {
            match arm.peel_parens() {
                Expr::Ternary {
                    then_expr,
                    else_expr,
                    ..
                } => arms.extend([else_expr.as_ref(), then_expr.as_ref()]),
                leaf => leaves.push(leaf),
            }
        }
        let assignable = |leaf: &&Expr| {
            matches!(
                leaf,
                Expr::Var(_) | Expr::Index { .. } | Expr::SymbolicDeref { .. } | Expr::BareWord(_)
            ) || matches!(leaf, Expr::Literal(lit) if lit.is_nil())
        };
        if !leaves.iter().all(assignable) {
            return None;
        }
        let value = if matches!(value, Expr::Literal(_) | Expr::Var(_)) {
            value.clone()
        } else {
            self.outside_container_position(|c| c.hold_stash_key(value).1)
        };
        let mut assigned = target.clone();
        let mut pending = vec![&mut assigned];
        while let Some(arm) = pending.pop() {
            while let Expr::Grouped(inner) = arm {
                *arm = std::mem::replace(inner.as_mut(), Expr::Whatever);
            }
            match arm {
                Expr::Ternary {
                    then_expr,
                    else_expr,
                    ..
                } => pending.extend([then_expr.as_mut(), else_expr.as_mut()]),
                Expr::Var(name) | Expr::BareWord(name) => {
                    *arm = Expr::AssignExpr {
                        name: std::mem::take(name),
                        expr: Box::new(value.clone()),
                        is_bind: false,
                    };
                }
                Expr::Literal(_) => {
                    *arm = Expr::AssignExpr {
                        name: "Nil".to_string(),
                        expr: Box::new(value.clone()),
                        is_bind: false,
                    };
                }
                leaf => {
                    let entry = std::mem::replace(leaf, Expr::Whatever);
                    *leaf = super::symbolic_name_store::assign_to(entry, &value);
                }
            }
        }
        Some(assigned)
    }

    /// Whether `expr` is the entry of an enclosing scope or a caller's frame
    /// under a literal key, `OUTER::<$x>` or `$CALLER::x`, whose read answers
    /// a value. A dynamic variable of an enclosing scope (`OUTER::<$*x>`) is
    /// not one: it is not among the scope's own slots.
    // Cost: O(d), d = the parentheses around `expr`.
    pub(super) fn is_outer_entry(expr: &Expr) -> bool {
        let entry = |stash: &str, dynamic: bool| {
            let names = |scopes: &[&str]| scopes.iter().any(|scope| stash.starts_with(scope));
            names(&["CALLER::", "CALLERS::", "CLIENT::"])
                || (!dynamic && names(&["OUTER::", "OUTERS::", "UNIT::"]))
        };
        match expr.peel_parens() {
            Expr::Index {
                target,
                index,
                is_positional: false,
                ..
            } => match (target.as_ref(), index.as_ref()) {
                (Expr::PseudoStash(stash), Expr::Literal(key)) => key
                    .as_str()
                    .is_some_and(|key| key.starts_with('$') && entry(stash, key.starts_with("$*"))),
                _ => false,
            },
            Expr::Var(name) => entry(name, name.contains("::*")),
            _ => false,
        }
    }

    /// Whether `expr` is a pseudo-package's entry or a symbolic name.
    // Cost: O(d), d = the parentheses around `expr`.
    pub(super) fn names_symbolic_variable(expr: &Expr) -> bool {
        match expr.peel_parens() {
            Expr::Index { target, .. } => matches!(target.as_ref(), Expr::PseudoStash(_)),
            Expr::SymbolicDeref { .. } => true,
            _ => false,
        }
    }

    /// Whether the target of a `cas` answers its container only when it runs:
    /// an entry of a pseudo-package, a symbolic name or a routine's result.
    // Cost: O(d), d = the parentheses around `target`.
    pub(super) fn cas_target_is_held(target: &Expr) -> bool {
        Self::names_symbolic_variable(target)
            || matches!(
                target.peel_parens(),
                Expr::Ternary { .. } | Expr::Call { .. } | Expr::CallOn { .. }
            )
    }

    /// Whether the target of `cas($target, &code)` is a container no name
    /// leads to: what an accessor answers (`$o.x`), or an element of anything
    /// but an `@` or `%` variable (`$o.x[0]`, `@a[0][1]`, `$r<a>`, `@a[0;1]`).
    // Cost: O(d), d = the parentheses around `target`.
    pub(super) fn cas_code_target_is_held(target: &Expr) -> bool {
        match target.peel_parens() {
            Expr::MethodCall { .. } | Expr::DynamicMethodCall { .. } => true,
            Expr::MultiDimIndex { .. } => true,
            Expr::Index { target, .. } => {
                !matches!(target.as_ref(), Expr::ArrayVar(_) | Expr::HashVar(_))
            }
            _ => false,
        }
    }

    /// Turn the entry just read ([`Self::is_outer_entry`]) into its variable's
    /// cell. `false` when the read names no variable of this unit.
    // Cost: O(1).
    pub(super) fn emit_outer_entry_cell(&mut self) -> bool {
        let read = self.outer_entry_read();
        read.is_some_and(|read| {
            self.emit_cell_of_read(read);
            true
        })
    }

    /// Compile the entry `expr` ([`Self::is_outer_entry`]) as its variable's
    /// cell, or as its value when no variable is known to hold it.
    // Cost: O(l), l = the length of the names.
    pub(super) fn compile_outer_entry_cell(&mut self, expr: &Expr) {
        self.outside_container_position(|c| c.compile_expr(expr));
        self.emit_outer_entry_cell();
    }

    /// The dynamic variable `name` just read: its container, this frame's own
    /// or that of the caller that has it.
    // Cost: O(1).
    pub(super) fn emit_dynamic_variable_cell(&mut self, name: &str) {
        if self.local_map.contains_key(name) {
            self.emit_wrap_var_ref(name);
            self.code.emit(OpCode::CaptureVarCell);
            return;
        }
        let name_idx = self
            .code
            .add_constant(crate::value::Value::str(name.to_string()));
        self.code.emit(OpCode::CallerVarCell {
            name_idx,
            depth: 1,
            outward: true,
        });
    }

    /// The op that read the entry just compiled.
    // Cost: O(1).
    fn outer_entry_read(&self) -> Option<OpCode> {
        let read = self
            .code
            .ops
            .iter()
            .rfind(|op| !matches!(op, OpCode::ContainerizePair))?;
        matches!(
            read,
            OpCode::GetOuterVar { .. }
                | OpCode::GetOuterCapture { .. }
                | OpCode::GetCallerOuterVar { .. }
                | OpCode::GetCallerVar { .. }
                | OpCode::GetCallersVar { .. }
        )
        .then(|| read.clone())
    }

    /// Replace the value `read` left on the stack by the cell it came from.
    // Cost: O(1).
    fn emit_cell_of_read(&mut self, read: OpCode) {
        match read {
            OpCode::GetOuterCapture { key_idx, .. } => {
                self.code.emit(OpCode::Pop);
                self.code.emit(OpCode::GetCallTempRaw(key_idx));
            }
            OpCode::GetCallerVar { name_idx, depth } => {
                self.code.emit(OpCode::CallerVarCell {
                    name_idx,
                    depth,
                    outward: false,
                });
            }
            OpCode::GetCallersVar {
                name_idx,
                depth,
                cascade,
            } => {
                self.code.emit(OpCode::CallerVarCell {
                    name_idx,
                    depth,
                    outward: cascade
                        || super::compile_inputs::current_language_version_starts_with("6.e"),
                });
            }
            OpCode::GetOuterVar { name_idx, slot, .. }
            | OpCode::GetCallerOuterVar { name_idx, slot, .. } => {
                if let Some(slot) = slot {
                    self.code.emit(OpCode::wrap_var_ref(name_idx, slot));
                } else {
                    let name = self.code.constants[name_idx as usize].to_string_value();
                    self.emit_wrap_var_ref(&name);
                }
                self.code.emit(OpCode::CaptureVarCell);
            }
            _ => {}
        }
    }

    /// The argument just compiled from the variable `arg`: hand over the
    /// variable itself when `callee` binds this parameter to a container.
    /// `below` is the number of arguments already above the callee.
    // Cost: O(1).
    fn emit_gated_arg_ref(
        &mut self,
        callee: RwArgCallee,
        positional: Option<u32>,
        below: u32,
        arg: &Expr,
    ) {
        let outer_read = Self::is_outer_entry(arg)
            .then(|| self.outer_entry_read())
            .flatten();
        let name = match arg.peel_parens() {
            _ if outer_read.is_some() => None,
            Expr::Var(name) if !self.is_readonly_scalar_param(name) => Some(name),
            _ => return,
        };
        let Some(positional) = positional else {
            return;
        };
        self.code.emit(OpCode::RwArgCalleeBindsContainer(Box::new(
            RwArgCalleeMark {
                positional,
                stack_offset: below,
                callee,
            },
        )));
        let to_end = self.code.emit(OpCode::JumpIfFalse(0));
        // The cell itself, as an element argument arrives: a method call drops
        // the source a `VarRef` names.
        if let Some(name) = name {
            self.emit_wrap_var_ref(name);
            self.code.emit(OpCode::CaptureVarCell);
        } else if let Some(read) = outer_read {
            self.emit_cell_of_read(read);
        }
        self.code.patch_jump(to_end);
    }

    /// Compile `target.VAR` for a conditional or a symbolic name: the `.VAR` of
    /// what it chooses. `false`, with nothing emitted, for any other target.
    // Cost: O(a), a = arms of the conditional, plus compiling them.
    pub(super) fn compile_var_of_choice(&mut self, target: &Expr) -> bool {
        let var_of = |target: &Expr| Expr::MethodCall {
            target: Box::new(target.clone()),
            name: crate::sym!("VAR"),
            args: Vec::new(),
            modifier: None,
            quoted: false,
            sugar: false,
        };
        if let Some(source) = self
            .symbolic_container_source(target)
            .or_else(|| self.assigned_element_source(target))
        {
            self.compile_expr(&var_of(&source));
            return true;
        }
        // `CALLER::<$x>.VAR`
        if Self::is_outer_entry(target) {
            self.compile_outer_entry_cell(target);
            let key = match target.peel_parens() {
                Expr::Index { index, .. } => match index.as_ref() {
                    Expr::Literal(key) => key.as_str().unwrap_or_default().to_string(),
                    _ => String::new(),
                },
                Expr::Var(name) => format!("${}", name.rsplit("::").next().unwrap_or(name)),
                _ => String::new(),
            };
            let key_idx = self.code.add_constant(crate::value::Value::str(key));
            self.code.emit(OpCode::LoadConst(key_idx));
            let name_idx = self.code.add_constant(crate::value::Value::str(
                "__mutsu_entry_var_meta".to_string(),
            ));
            self.code.emit(OpCode::CallFunc {
                name_idx,
                arity: 2,
                arg_sources_idx: None,
                literal_native_args: 0,
                static_arg_types: crate::opcode::StaticArgTypes::NONE,
            });
            return true;
        }
        // `(do { $x }).VAR`: the container the block answers.
        if Self::is_block_argument(target.peel_parens())
            && self.compile_bind_through_block(target.peel_parens(), true, false)
        {
            self.code
                .emit(OpCode::MopMacro(crate::opcode::MopMacroKind::Var));
            return true;
        }
        // `($o.attr // 3).VAR`: the accessor is called once, for its container.
        if let Some(Choice::ShortCircuit { left, .. }) = Choice::of(target)
            && Self::is_accessor_shaped_source(left.peel_parens())
            && self.compile_container_choice(target, Self::compile_list_choice_arm)
        {
            self.code
                .emit(OpCode::MopMacro(crate::opcode::MopMacroKind::Var));
            return true;
        }
        self.is_container_choice(target)
            && self.compile_choice(target, ArmKind::Other, |c, arm| {
                c.compile_expr(&var_of(arm))
            })
    }

    /// Whether `expr` is a scalar's symbolic name, `$::($n)`.
    // Cost: O(d), d = the parentheses around `expr`.
    pub(super) fn is_symbolic_name(&self, expr: &Expr) -> bool {
        matches!(expr.peel_parens(), Expr::SymbolicDeref { sigil, .. } if sigil == "$")
    }

    /// Compile an argument of `List.new` or `Map.new` that is an element of an
    /// array or a hash, or what [`Self::compile_list_choice_element`] compiles,
    /// keeping the container it names. `false`, with nothing emitted, for any
    /// other argument.
    // Cost: as `compile_list_choice_element`.
    pub(super) fn compile_held_argument(&mut self, arg: &Expr) -> bool {
        if matches!(
            arg.peel_parens(),
            Expr::Index { .. } | Expr::MultiDimIndex { .. }
        ) && !Self::is_outer_entry(arg)
        {
            self.compile_element_reference(arg);
            return true;
        }
        self.compile_list_choice_element(arg)
    }

    /// Compile an element of a list literal that is a conditional or a symbolic
    /// name, keeping the container it names. `false`, with nothing emitted, for
    /// any other element.
    // Cost: O(a), a = arms of the conditional, plus compiling them.
    pub(super) fn compile_list_choice_element(&mut self, elem: &Expr) -> bool {
        // `(do { $x }, 2)`: what the last statement of the block answers.
        if Self::is_block_argument(elem.peel_parens()) {
            return self.compile_bind_through_block(elem.peel_parens(), true, false);
        }
        if let Some(source) = self
            .symbolic_container_source(elem)
            .or_else(|| self.assigned_element_source(elem))
        {
            self.compile_list_choice_arm(&source);
            return true;
        }
        if Self::is_outer_entry(elem) {
            self.compile_outer_entry_cell(elem);
            return true;
        }
        self.compile_chosen_container(elem, Self::compile_list_choice_arm)
    }

    // Cost: O(n), n = nodes of `arm`.
    fn compile_list_choice_arm(&mut self, arm: &Expr) {
        if self.compile_list_choice_element(arm) {
            return;
        }
        match arm.peel_parens() {
            Expr::Index { .. } | Expr::MultiDimIndex { .. } => self.compile_element_reference(arm),
            Expr::Var(name) => {
                self.compile_expr(arm);
                match Self::scalar_container_alias_name(arm.peel_parens()) {
                    Some(alias) => {
                        let alias = alias.to_string();
                        self.emit_wrap_var_ref(&alias);
                    }
                    None if !name.is_empty() => {
                        self.code.emit(OpCode::Itemize);
                    }
                    None => {}
                }
            }
            sigilless if let Some(alias) = self.sigilless_local_container_name(sigilless) => {
                self.compile_expr(arm);
                self.emit_wrap_var_ref(&alias);
            }
            _ => {
                self.compile_expr(arm);
                if Self::is_accessor_shaped_source(arm) {
                    self.mark_trailing_method_call_as_accessor_ref();
                }
            }
        }
    }

    /// Compile a pair's value or a capture's item whose container is kept: a
    /// conditional, a symbolic name or an attribute accessor. `false`, with
    /// nothing emitted, for any other expression.
    // Cost: as `compile_list_choice_element`.
    pub(super) fn compile_kept_container(&mut self, expr: &Expr) -> bool {
        if Self::is_accessor_shaped_source(expr.peel_parens()) {
            self.compile_list_choice_arm(expr.peel_parens());
            return true;
        }
        (self.may_choose_container(expr)
            || Self::assigns_to_element(expr)
            || Self::assigns_through_accessor(expr)
            || Self::is_block_argument(expr.peel_parens()))
            && self.compile_list_choice_element(expr)
    }
}
