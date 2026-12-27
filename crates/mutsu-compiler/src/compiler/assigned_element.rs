//! An element assignment as a container (#23785).
//!
//! `@a[$i++] = 5` yields the element's own container, so a bind, a loop topic,
//! a substitution or an `is rw` parameter around it reaches the element. The
//! store leaves the assigned value, so a position that wants the container runs
//! the assignment, with each subscript evaluated once, and then names the
//! element.

use super::list_item_cells::is_slice;
use super::*;
use crate::ast::call_result;

/// Whether `index` picks one element and can be kept in a slot of its own.
// Cost: O(1).
pub(super) fn is_single_subscript(index: &Expr) -> bool {
    !Compiler::for_index_is_slice(index.peel_parens())
        && !matches!(
            index.peel_parens(),
            Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::ArrayLiteral(_) | Expr::HyperWhatever
        )
}

/// The root of the subscript chain `target`, when every subscript on the way
/// picks one element.
// Cost: O(d), d = depth of the chain.
fn chain_root(target: &Expr) -> Option<&Expr> {
    let mut root = target;
    loop {
        match root {
            Expr::Index { target, index, .. } => {
                if !is_single_subscript(index) {
                    return None;
                }
                root = target;
            }
            Expr::MultiDimIndex {
                target, dimensions, ..
            } => {
                if !dimensions.iter().all(is_single_subscript) {
                    return None;
                }
                root = target;
            }
            other => return Some(other),
        }
    }
}

/// Whether naming `element` twice evaluates nothing twice: each subscript is a
/// literal or a variable, and so is the root.
// Cost: O(d), d = depth of the chain.
pub(super) fn reads_the_same_again(element: &Expr) -> bool {
    let plain = |expr: &Expr| {
        matches!(
            expr.peel_parens(),
            Expr::Literal(_)
                | Expr::Var(_)
                | Expr::ArrayVar(_)
                | Expr::HashVar(_)
                | Expr::BareWord(_)
                | Expr::WhateverCurry(..)
        )
    };
    let mut root = element;
    loop {
        match root {
            Expr::Index { target, index, .. } if plain(index) => root = target,
            other => return plain(other),
        }
    }
}

/// Whether the call of `name` with `args` is `(TARGET) = value`.
// Cost: O(1).
fn is_assign_callable(name: &str, args: &[Expr]) -> bool {
    args.len() == 3
        && matches!(
            crate::lvalue_call::classify(name, args),
            Some(crate::lvalue_call::LvalueCall::AssignCallable(_))
        )
}

/// `type` as the class name in `value.isa(type)`.
// Cost: O(n), n = nodes of `value`.
fn isa(value: &Expr, type_name: &str) -> Expr {
    Expr::MethodCall {
        target: Box::new(value.clone()),
        name: crate::symbol::Symbol::intern("isa"),
        args: vec![Expr::BareWord(type_name.to_string())],
        modifier: None,
        quoted: false,
        sugar: false,
    }
}

/// The invocant and the method of `$o.name = value` and `$.name = value`,
/// where reading the invocant again is the same.
// Cost: O(1), plus a copy of the name.
fn assigned_accessor(expr: &Expr) -> Option<(Expr, String)> {
    if let Expr::AssignExpr {
        name,
        is_bind: false,
        ..
    } = expr
    {
        let method = name.strip_prefix('.').filter(|name| is_method_name(name))?;
        return Some((Expr::BareWord("self".to_string()), method.to_string()));
    }
    let assign = match expr {
        Expr::LvalueCall { form, args } => crate::lvalue_call::classify(form.name(), args),
        Expr::Call { name, args, .. } => name.with_str(|n| crate::lvalue_call::classify(n, args)),
        _ => None,
    };
    let Some(crate::lvalue_call::LvalueCall::AssignMethod(call)) = assign else {
        return None;
    };
    let (Expr::Literal(name), Expr::ArrayLiteral(method_args)) = (call.method, call.method_args)
    else {
        return None;
    };
    // `$o!name` and `$o.^name` keep their sigil in the name.
    let name = name.as_str().filter(|name| is_method_name(name))?;
    let reads_twice = match call.invocant {
        Expr::Var(_) => true,
        Expr::BareWord(word) => word == "self",
        _ => false,
    };
    (method_args.is_empty() && reads_twice).then(|| (call.invocant.clone(), name.to_string()))
}

/// Whether the slice subscript `index` selects the same elements before and
/// after a store: a list in it may be lazy, and then ends at the length the
/// array has.
// Cost: O(k), k = the keys written.
fn names_same_elements_again(index: &Expr) -> bool {
    let Expr::ArrayLiteral(keys) = index else {
        return true;
    };
    keys.iter().all(|key| {
        matches!(
            key,
            Expr::Literal(_)
                | Expr::Var(_)
                | Expr::BareWord(_)
                | Expr::Binary { .. }
                | Expr::Unary { .. }
                | Expr::PostfixOp { .. }
                | Expr::Index { .. }
                | Expr::Whatever
                | Expr::WhateverCurry(..)
        )
    })
}

/// Whether the value of `expr` may be a container that a call or the
/// subscript of an object answered.
// Cost: O(n), n = the expressions `expr` chooses from.
// ast-walkers: allow -- it follows the operands that are the value of `expr`
fn may_answer_container(expr: &Expr) -> bool {
    match expr {
        Expr::Call { .. }
        | Expr::UserRoutineCall { .. }
        | Expr::CallOn { .. }
        | Expr::MethodCall { .. } => true,
        Expr::Index { target, .. } => {
            !matches!(target.as_ref(), Expr::ArrayVar(_) | Expr::HashVar(_))
        }
        Expr::Grouped(inner) => may_answer_container(inner),
        Expr::Ternary {
            then_expr,
            else_expr,
            ..
        } => may_answer_container(then_expr) || may_answer_container(else_expr),
        Expr::Binary {
            left,
            op:
                TokenKind::OrOr
                | TokenKind::SlashSlash
                | TokenKind::AndAnd
                | TokenKind::OrWord
                | TokenKind::AndWord,
            right,
            ..
        } => may_answer_container(left) || may_answer_container(right),
        Expr::DoBlock { body, .. } | Expr::Try { body, .. } => body_may_answer_container(body),
        Expr::DoStmt(stmt) => stmt_may_answer_container(stmt),
        _ => false,
    }
}

/// [`may_answer_container`] of the last statement of `body`.
// Cost: O(n), n = the statements and expressions the value is chosen from.
fn body_may_answer_container(body: &[Stmt]) -> bool {
    crate::ast::last_value_stmt(body, crate::ast::TailSkip::Markers)
        .is_some_and(stmt_may_answer_container)
}

/// [`may_answer_container`] of the value of `stmt`.
// Cost: O(n), n = the statements and expressions the value is chosen from.
// ast-walkers: allow -- the places a statement takes its value from
fn stmt_may_answer_container(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::Expr(expr) => may_answer_container(expr),
        Stmt::Call { .. } => true,
        Stmt::If {
            then_branch,
            else_branch,
            ..
        } => body_may_answer_container(then_branch) || body_may_answer_container(else_branch),
        Stmt::Given { body, .. }
        | Stmt::When { body, .. }
        | Stmt::Default(body)
        | Stmt::Block(body)
        | crate::ast::sequence!(body) => body.iter().any(stmt_may_answer_container),
        Stmt::Label { stmt, .. } => stmt_may_answer_container(stmt),
        _ => false,
    }
}

/// Whether `name` is the name of a public method, without a sigil.
// Cost: O(1).
fn is_method_name(name: &str) -> bool {
    name.starts_with(|c: char| c.is_alphabetic() || c == '_')
}

impl Compiler {
    /// Whether the block tail `expr` assigns, plainly or with an operator, to
    /// one element of a variable. An element of what a call returned is left
    /// to its assignment, which words the refusal when there is no container.
    // Cost: O(d), d = depth of the subscript chain.
    pub(super) fn assigns_to_variable_element(expr: &Expr) -> bool {
        let target = match expr.peel_parens() {
            Expr::CompoundAssign { target, .. }
                if matches!(
                    target.peel_parens(),
                    Expr::Index { .. } | Expr::MultiDimIndex { .. }
                ) =>
            {
                target.peel_parens()
            }
            assign @ (Expr::IndexAssign { target, .. }
            | Expr::MultiDimIndexAssign { target, .. })
                if Self::assigns_to_element(assign) =>
            {
                target
            }
            _ => return false,
        };
        chain_root(target)
            .is_some_and(|root| matches!(root, Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::Var(_)))
    }

    /// Whether `expr` assigns to one element of an `@` or `%` variable, a
    /// scalar or what a call returned.
    // Cost: O(d), d = depth of the subscript chain.
    pub(super) fn assigns_to_element(expr: &Expr) -> bool {
        let (target, single) = match expr.peel_parens() {
            Expr::IndexAssign {
                target,
                index,
                value,
                ..
            } => (
                target,
                is_single_subscript(index) && !matches!(value.as_ref(), Expr::IndexBindValue(_)),
            ),
            Expr::MultiDimIndexAssign {
                target,
                dimensions,
                value,
                ..
            } => (
                target,
                dimensions.iter().all(is_single_subscript)
                    && !matches!(value.as_ref(), Expr::IndexBindValue(_)),
            ),
            _ => return false,
        };
        single
            && chain_root(target).is_some_and(|root| match root {
                Expr::ArrayVar(_) | Expr::HashVar(_) => true,
                Expr::Var(name) => !name.starts_with("__mutsu_"),
                other => call_result::is_container_call(other),
            })
    }

    /// Whether the tail `expr` of a block that a bind reads is a variable or an
    /// element assignment, whose container the bind gets.
    // Cost: O(d), d = depth of the subscript chain.
    pub(super) fn names_tail_container(&self, expr: &Expr) -> bool {
        self.return_rw_container_name(expr).is_some()
            || matches!(expr, Expr::Var(name)
                if Self::rw_tail_attribute_name(name).is_some() || Self::is_dot_twigil_scalar(name))
            || Self::assigns_to_element(expr)
            || Self::assigns_to_container(expr)
            || Self::is_element_method_call(expr)
            || matches!(expr, Expr::MethodCall { .. }) && Self::is_accessor_shaped_arg(expr)
    }

    /// [`Self::names_tail_container`] for the tail of a branch, which in a
    /// block that hands out its tail's container is also an element.
    // Cost: O(d), d = depth of the subscript chain.
    pub(super) fn branch_names_container(&self, expr: &Expr) -> bool {
        self.names_tail_container(expr)
            || (self.rw_tail && self.rw_tail_block && self.rw_tail_shape_is_container(expr))
    }

    /// Whether `expr` assigns to a scalar variable or through an accessor
    /// (`($x = 4)`, `$o.a = 4`), or is a compound assignment.
    // Cost: O(1), plus the parentheses around `expr`.
    pub(super) fn assigns_to_container(expr: &Expr) -> bool {
        match expr.peel_parens() {
            Expr::CompoundAssign { .. } => true,
            Expr::AssignExpr {
                name,
                is_bind: false,
                ..
            } if !name.starts_with('.') => {
                Self::is_plain_lexical_name(name) || Self::rw_tail_attribute_name(name).is_some()
            }
            assign => assigned_accessor(assign).is_some(),
        }
    }

    /// Run the assignment `expr` to a scalar variable, and answer that
    /// variable. `None`, with nothing emitted, for any other expression.
    // Cost: O(n), n = nodes of `expr`.
    pub(super) fn assigned_scalar_source(&mut self, expr: &Expr) -> Option<Expr> {
        let expr = expr.peel_parens();
        let Expr::AssignExpr { name, .. } = expr else {
            return None;
        };
        if name.starts_with('.') || !Self::assigns_to_container(expr) {
            return None;
        }
        self.outside_container_position(|c| c.compile_expr(expr));
        self.code.emit(OpCode::Pop);
        Some(Expr::Var(name.clone()))
    }

    /// Run `$o.a = v`, and answer `$o.a`. `None`, with nothing emitted, for any
    /// other expression.
    // Cost: O(n), n = nodes of `expr`.
    pub(super) fn assigned_accessor_source(&mut self, expr: &Expr) -> Option<Expr> {
        let expr = expr.peel_parens();
        let (invocant, method) = assigned_accessor(expr)?;
        self.outside_container_position(|c| c.compile_expr(expr));
        self.code.emit(OpCode::Pop);
        Some(Expr::MethodCall {
            target: Box::new(invocant),
            name: crate::symbol::Symbol::intern(&method),
            args: Vec::new(),
            modifier: None,
            quoted: false,
            sugar: false,
        })
    }

    /// Read `expr`, just compiled, as the List of its elements' containers when
    /// it is a slice.
    // Cost: O(d), d = dimensions of the subscript.
    pub(super) fn keep_slice_containers(&mut self, expr: &Expr) {
        if !is_slice(expr) {
            return;
        }
        if matches!(expr, Expr::MultiDimIndex { .. })
            && let Some(at) = self.last_value_op()
            && let last = &mut self.code.ops[at]
            && let OpCode::MultiDimIndex {
                ndims,
                is_positional,
            } = *last
        {
            *last = OpCode::MultiDimIndexBindRef {
                ndims,
                is_positional,
            };
            return;
        }
        self.mark_trailing_index_as_invocant_ref(expr, false, true, false);
    }

    /// The value of a routine or block just compiled is `expr`: a slice of a
    /// variable from outside of it is the List of the elements' containers.
    /// Nothing else sees the containers of a variable of its own.
    // Cost: O(1), plus the parentheses around `expr`.
    pub(super) fn keep_returned_slice(&mut self, expr: &Expr) {
        let expr = expr.peel_parens();
        if let Expr::Index { target, .. } | Expr::MultiDimIndex { target, .. } = expr
            && let Some(name) = match target.as_ref() {
                Expr::ArrayVar(name) => Some(format!("@{name}")),
                Expr::HashVar(name) => Some(format!("%{name}")),
                _ => None,
            }
            && !self.local_map.contains_key(name.as_str())
        {
            self.keep_slice_containers(expr);
        }
    }

    /// The body of a routine just compiled: one that is neither `is rw` nor
    /// `is raw` hands back the value of a container that its last statement
    /// answers (#24580). An expression statement did so by itself
    /// (`compile_routine_tail_expr`).
    // Cost: O(n), n = the statements and expressions the value is chosen from.
    pub(super) fn finish_routine_value(&mut self, body: &[Stmt]) {
        if self.is_routine
            && !self.rw_tail
            && let Some(last) = crate::ast::last_value_stmt(body, crate::ast::TailSkip::Markers)
            && !matches!(last, Stmt::Expr(_))
            && stmt_may_answer_container(last)
        {
            self.code.emit(OpCode::DerefResult);
        }
    }

    /// Read the container the value on the stack, of `expr`, may be.
    // Cost: O(n), n = the expressions `expr` chooses from.
    pub(super) fn return_value_of(&mut self, expr: &Expr) {
        if may_answer_container(expr) {
            self.code.emit(OpCode::DerefResult);
        }
    }

    /// The argument just compiled is `arg`: a slice of a variable a routine or
    /// block of the unit writes is the List of the elements' containers, so
    /// that the callee sees such a write.
    // Cost: O(1), plus the parentheses around `arg`.
    pub(super) fn keep_passed_slice(&mut self, arg: &Expr) {
        let arg = arg.peel_parens();
        if let Expr::Index { target, .. } | Expr::MultiDimIndex { target, .. } = arg
            && self.is_written_by_callable(target)
        {
            self.keep_slice_containers(arg);
        }
    }

    /// Whether `expr` is `$o.a = v` for an invocant that can be read again.
    // Cost: O(1), plus the parentheses around `expr`.
    pub(super) fn assigns_through_accessor(expr: &Expr) -> bool {
        assigned_accessor(expr.peel_parens()).is_some()
    }

    /// Run the assignment `expr` to a slice of an `@` or `%` variable, and
    /// answer the slice: rakudo's assignment answers the elements' containers,
    /// the store the values it was given. `None`, with nothing emitted, for any
    /// other expression.
    // Cost: O(n), n = nodes of `expr`.
    pub(super) fn assigned_slice_source(&mut self, expr: &Expr) -> Option<Expr> {
        let Expr::IndexAssign {
            target,
            index,
            value,
            is_positional,
            spelling,
        } = expr.peel_parens()
        else {
            return None;
        };
        if self.suppress_list_var_alias
            || matches!(value.as_ref(), Expr::IndexBindValue(_))
            || !matches!(target.as_ref(), Expr::ArrayVar(_) | Expr::HashVar(_))
            || !Self::for_index_is_slice(index.peel_parens())
            || !names_same_elements_again(index.peel_parens())
        {
            return None;
        }
        self.outside_container_position(|c| {
            let index = Box::new(match index.peel_parens() {
                Expr::Whatever => (**index).clone(),
                Expr::ArrayLiteral(keys) => Expr::ArrayLiteral(
                    keys.iter()
                        .map(|key| match key {
                            Expr::Whatever => key.clone(),
                            key => c.held_subscript(key),
                        })
                        .collect(),
                ),
                other => c.held_subscript(other),
            });
            c.compile_expr(&Expr::IndexAssign {
                target: target.clone(),
                index: index.clone(),
                value: value.clone(),
                is_positional: *is_positional,
                spelling: *spelling,
            });
            c.code.emit(OpCode::Pop);
            Some(Expr::Index {
                target: target.clone(),
                index,
                is_positional: *is_positional,
                spelling: *spelling,
            })
        })
    }

    /// [`Self::assigned_slice_source`], and the slice as a List of containers.
    /// `false`, with nothing emitted, for any other expression.
    // Cost: O(n), n = nodes of `expr`.
    pub(super) fn compile_assigned_slice(&mut self, expr: &Expr) -> bool {
        let Some(slice) = self.assigned_slice_source(expr) else {
            return false;
        };
        self.outside_container_position(|c| c.compile_expr(&slice));
        self.mark_trailing_index_as_invocant_ref(&slice, false, true, false);
        true
    }

    /// Compile `$o.a = v` so that it leaves the container of the attribute.
    /// The assignment runs as it is written, with its own checks; for a method
    /// the class wrote it leaves the value. `false`, with nothing emitted, for
    /// any other expression.
    // Cost: O(n), n = nodes of `expr`.
    pub(super) fn compile_accessor_assign_container(&mut self, expr: &Expr) -> bool {
        let expr = expr.peel_parens();
        let Some((invocant, method)) = assigned_accessor(expr) else {
            return false;
        };
        self.outside_container_position(|c| {
            c.compile_expr(expr);
            c.compile_expr(&invocant);
        });
        let name_idx = self.code.add_constant(Value::str(method));
        self.code.emit(OpCode::AssignedAccessorContainer(name_idx));
        true
    }

    /// Run `call = value`: `call` runs once, its result is bound to a
    /// temporary, and the value is stored through that. Answers the temporary.
    // Cost: O(n), n = nodes of `call` and `value`.
    pub(super) fn assign_to_call_result(&mut self, call: Expr, value: Expr) -> Expr {
        let (body, result) = call_result::bind_call(call);
        let assign = crate::rakuast::lower_expression_assign(crate::ast::parsed::Assign::written(
            result.clone(),
            value,
        ));
        self.outside_container_position(|c| {
            for stmt in &body {
                c.compile_stmt(stmt);
            }
            c.compile_expr(&assign);
        });
        self.code.emit(OpCode::Pop);
        result
    }

    /// Compile `(@a[i] = v) OP= rhs` and `(@a[i] = v).=method`: the assignment
    /// runs, then the operator changes its element. `false`, with nothing
    /// emitted, for any other target.
    // Cost: O(n), n = nodes of `target` and `rhs`.
    pub(super) fn compile_compound_on_assigned(
        &mut self,
        target: &Expr,
        op: &str,
        rhs: &Expr,
    ) -> bool {
        if !Self::assigns_to_element(target) && !Self::assigns_through_accessor(target) {
            return false;
        }
        enum Change {
            Method(Expr),
            Operator(crate::rakuast::compound::op::CompoundAssignOp),
        }
        let change = match rhs {
            Expr::MethodCall { .. } if op == ".=" => Change::Method(rhs.clone()),
            _ => match op
                .strip_suffix('=')
                .and_then(crate::rakuast::compound::op::CompoundAssignOp::from_op_name)
            {
                Some(operator) => Change::Operator(operator),
                None => return false,
            },
        };
        let Some(element) = self.run_element_assign(target) else {
            return false;
        };
        let changed = match change {
            Change::Method(call) => crate::rakuast::dotty_assign::wrap_dot_assign_with_terms(
                element,
                |target| {
                    let mut call = call.clone();
                    if let Expr::MethodCall { target: old, .. } = &mut call {
                        **old = target;
                    }
                    call
                },
                &|_| false,
            ),
            Change::Operator(operator) => Expr::CompoundAssign {
                target: Box::new(element.clone()),
                op: op.to_string(),
                rhs: Box::new(rhs.clone()),
                expanded: Box::new(
                    match crate::rakuast::compound::expansion::build_compound_assign_expr(
                        element,
                        operator,
                        rhs.clone(),
                    ) {
                        Ok(expanded) => expanded,
                        // Only a target that is no lvalue is refused.
                        Err(_) => return false,
                    },
                ),
            },
        };
        self.compile_expr(&changed);
        true
    }

    /// Run the assignment `expr` to an element or an attribute (`$o.a = v`) and
    /// answer the expression that names what was assigned to; each subscript,
    /// and a call at the root, is evaluated once.
    /// `None`, with nothing emitted, for any other expression.
    // Cost: O(n), n = nodes of `expr`.
    pub(super) fn run_element_assign(&mut self, expr: &Expr) -> Option<Expr> {
        if !Self::assigns_to_element(expr) {
            return self.assigned_accessor_source(expr);
        }
        self.outside_container_position(|c| {
            let (assign, element, _) = c.held_element_assign(expr)?;
            c.compile_expr(&assign);
            c.code.emit(OpCode::Pop);
            Some(element)
        })
    }

    /// Run `(ASSIGNMENT) = value`, where ASSIGNMENT is to an element or a scalar
    /// variable or is itself such an assignment, and answer the expression that
    /// names the container. `None`, with nothing emitted, for any other
    /// expression.
    // Cost: O(n), n = nodes of `expr`.
    // ast-walkers: allow -- compiles one chain of assignments, innermost first
    pub(super) fn run_assign_to_assigned(&mut self, expr: &Expr) -> Option<Expr> {
        let args = match expr.peel_parens() {
            Expr::LvalueCall { args, form } if is_assign_callable(form.name(), args) => args,
            Expr::Call { name, args, .. } if name.with_str(|n| is_assign_callable(n, args)) => args,
            _ => return None,
        };
        let source = self
            .run_assign_to_assigned(&args[0])
            .or_else(|| self.run_element_assign(&args[0]))
            .or_else(|| self.assigned_scalar_source(&args[0]))?;
        let assign = crate::rakuast::lower_expression_assign(crate::ast::parsed::Assign::written(
            source.clone(),
            args[2].clone(),
        ));
        self.outside_container_position(|c| c.compile_expr(&assign));
        self.code.emit(OpCode::Pop);
        Some(source)
    }

    /// Run `@a[$i++][$j++] OP= rhs`, an operator assignment to an element of a
    /// variable, with each subscript evaluated once, and answer the element.
    /// `None`, with nothing emitted, for any other expression.
    // Cost: O(n), n = nodes of `expr`.
    pub(super) fn run_compound_on_element(&mut self, expr: &Expr) -> Option<Expr> {
        let Expr::CompoundAssign {
            target, op, rhs, ..
        } = expr
        else {
            return None;
        };
        if !Self::assigns_to_variable_element(expr) {
            return None;
        }
        let operator = op
            .strip_suffix('=')
            .and_then(crate::rakuast::compound::op::CompoundAssignOp::from_op_name)?;
        self.outside_container_position(|c| {
            let element = c.held_chain(target.peel_parens());
            let expanded = crate::rakuast::compound::expansion::build_compound_assign_expr(
                element.clone(),
                operator,
                (**rhs).clone(),
            )
            .ok()?;
            c.compile_expr(&Expr::CompoundAssign {
                target: Box::new(element.clone()),
                op: op.clone(),
                rhs: rhs.clone(),
                expanded: Box::new(expanded),
            });
            c.code.emit(OpCode::Pop);
            Some(element)
        })
    }

    /// [`Self::run_element_assign`] for a position that takes the result of the
    /// assignment whatever its target is. An object with an `ASSIGN-POS` or an
    /// `ASSIGN-KEY` of its own answers what that method returned, so an element
    /// below anything but an `@` or `%` variable is named only when what holds
    /// it is an Array or a Hash.
    // Cost: O(n), n = nodes of `expr`.
    pub(super) fn assigned_element_source(&mut self, expr: &Expr) -> Option<Expr> {
        if !Self::assigns_to_element(expr) {
            return None;
        }
        self.outside_container_position(|c| {
            let (assign, element, holder) = c.held_element_assign(expr)?;
            if matches!(holder, Expr::ArrayVar(_) | Expr::HashVar(_)) {
                c.compile_expr(&assign);
                c.code.emit(OpCode::Pop);
                return Some(element);
            }
            let (_, result) = c.hold_stash_key(&assign);
            let otherwise = Expr::Ternary {
                cond: Box::new(isa(&holder, "Hash")),
                then_expr: Box::new(element.clone()),
                else_expr: Box::new(result),
            };
            Some(Expr::Ternary {
                cond: Box::new(isa(&holder, "Array")),
                then_expr: Box::new(element),
                else_expr: Box::new(otherwise),
            })
        })
    }

    /// The assignment `expr`, the element it assigns to and what holds that
    /// element, over subscripts that were evaluated here, in the order they are
    /// written.
    // Cost: O(n), n = nodes of `expr`.
    fn held_element_assign(&mut self, expr: &Expr) -> Option<(Expr, Expr, Expr)> {
        match expr.peel_parens() {
            Expr::IndexAssign {
                target,
                index,
                value,
                is_positional,
                spelling,
            } => {
                let holder = self.held_chain(target);
                let target = Box::new(holder.clone());
                let index = Box::new(self.held_subscript(index));
                let element = Expr::Index {
                    target: target.clone(),
                    index: index.clone(),
                    is_positional: *is_positional,
                    spelling: *spelling,
                };
                let assign = Expr::IndexAssign {
                    target,
                    index,
                    value: value.clone(),
                    is_positional: *is_positional,
                    spelling: *spelling,
                };
                Some((assign, element, holder))
            }
            Expr::MultiDimIndexAssign {
                target,
                dimensions,
                value,
                is_positional,
            } => {
                let holder = self.held_chain(target);
                let target = Box::new(holder.clone());
                let dimensions: Vec<Expr> =
                    dimensions.iter().map(|d| self.held_subscript(d)).collect();
                let element = Expr::MultiDimIndex {
                    target: target.clone(),
                    dimensions: dimensions.clone(),
                    is_positional: *is_positional,
                };
                let assign = Expr::MultiDimIndexAssign {
                    target,
                    dimensions,
                    value: value.clone(),
                    is_positional: *is_positional,
                };
                Some((assign, element, holder))
            }
            _ => None,
        }
    }

    /// The element `element` over subscripts that were evaluated here, for a
    /// caller that names it more than once. A chain with a slice in it, or one
    /// of plain variables and literals, is answered as it is.
    // Cost: O(n), n = nodes of `element`.
    pub(super) fn with_subscripts_held(&mut self, element: &Expr) -> Expr {
        if chain_root(element).is_none() || reads_the_same_again(element) {
            return element.clone();
        }
        self.outside_container_position(|c| c.held_chain(element))
    }

    // Cost: O(n), n = nodes of `target`.
    // ast-walkers: allow -- a rewrite along the subscript chain of one lvalue
    fn held_chain(&mut self, target: &Expr) -> Expr {
        match target {
            Expr::Index {
                target,
                index,
                is_positional,
                spelling,
            } => Expr::Index {
                target: Box::new(self.held_chain(target)),
                index: Box::new(self.held_subscript(index)),
                is_positional: *is_positional,
                spelling: *spelling,
            },
            Expr::MultiDimIndex {
                target,
                dimensions,
                is_positional,
            } => Expr::MultiDimIndex {
                target: Box::new(self.held_chain(target)),
                dimensions: dimensions.iter().map(|d| self.held_subscript(d)).collect(),
                is_positional: *is_positional,
            },
            call if call_result::is_container_call(call) => {
                let (decl, result) = call_result::bind_call_result(call.clone());
                self.compile_stmt(&decl);
                result
            }
            root => root.clone(),
        }
    }

    /// `index`, or the variable that keeps its value. A literal needs none, and
    /// a WhateverCode has to stay in the subscript, which gives it the length.
    // Cost: O(n), n = nodes of `index`.
    fn held_subscript(&mut self, index: &Expr) -> Expr {
        match index.peel_parens() {
            Expr::Literal(_) | Expr::WhateverCurry(..) => index.clone(),
            _ => self.hold_stash_key(index).1,
        }
    }
}
