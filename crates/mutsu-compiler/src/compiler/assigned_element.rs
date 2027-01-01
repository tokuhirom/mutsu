//! An element assignment as a container (#23785).
//!
//! `@a[$i++] = 5` yields the element's own container, so a bind, a loop topic,
//! a substitution or an `is rw` parameter around it reaches the element. The
//! store leaves the assigned value, so a position that wants the container runs
//! the assignment, with each subscript evaluated once, and then names the
//! element.

use super::deferred_slip::slip_operand;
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

/// Whether `expr` is a variable of the program, not a temporary of the compiler.
// Cost: O(1).
fn is_named_variable(expr: &Expr) -> bool {
    match expr {
        Expr::ArrayVar(_) | Expr::HashVar(_) => true,
        Expr::Var(name) => !name.starts_with("__mutsu_"),
        _ => false,
    }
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

mod store;

/// An assignment through what a method answers.
enum MethodAssign<'a> {
    /// `$.name = value`: the name of the method, and the value.
    OnSelf(&'a str, &'a Expr),
    /// `INVOCANT.name(ARGS) = value`
    Call(crate::lvalue_call::AssignMethodArgs<'a>),
    /// `INVOCANT.?name = value`, which the parser expanded: the temporary
    /// bound to what the method answered.
    Expanded(Expr),
}

/// [`MethodAssign`] of `expr`, `None` for any other expression.
// Cost: O(1).
fn method_assign(expr: &Expr) -> Option<MethodAssign<'_>> {
    let assign = match expr {
        Expr::AssignExpr {
            name,
            expr: value,
            is_bind: false,
        } => {
            let method = name.strip_prefix('.').filter(|name| is_method_name(name))?;
            return Some(MethodAssign::OnSelf(method, value));
        }
        Expr::DoBlock { body, .. } => {
            let Expr::Var(result) = call_result::bound_temporary(expr)? else {
                return None;
            };
            let assigns = matches!(body.last(), Some(Stmt::Expr(Expr::AssignExpr {
                name,
                is_bind: false,
                ..
            })) if *name == result);
            return assigns.then_some(MethodAssign::Expanded(Expr::Var(result)));
        }
        // One that already answers its container is asked by a temporary.
        Expr::LvalueCall { args, .. }
            if args.len() > crate::lvalue_call::ANSWERS_CONTAINER_ARG_INDEX =>
        {
            None
        }
        Expr::LvalueCall { form, args } => crate::lvalue_call::classify(form.name(), args),
        Expr::Call { name, args, .. } => name.with_str(|n| crate::lvalue_call::classify(n, args)),
        _ => None,
    };
    let Some(crate::lvalue_call::LvalueCall::AssignMethod(call)) = assign else {
        return None;
    };
    let named = match call.method {
        // `$o!name` and `$o.^name` keep their sigil in the name.
        Expr::Literal(name) => name.as_str().is_some_and(is_method_name),
        // `$o."$name"()`
        Expr::StringInterpolation(_) => true,
        _ => false,
    };
    (named && matches!(call.method_args, Expr::ArrayLiteral(_))).then_some(MethodAssign::Call(call))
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
        expr => call_result::binds_element(expr),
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
                if name == "_"
                    || Self::rw_tail_attribute_name(name).is_some()
                    || Self::is_dot_twigil_scalar(name))
            || matches!(expr.peel_parens(), Expr::Var(name) if Self::is_dynamic_scalar(name))
            || Self::assigns_to_element(expr)
            || Self::assigns_to_container(expr)
            || Self::is_element_method_call(expr)
            || matches!(expr, Expr::MethodCall { .. }) && Self::is_accessor_shaped_arg(expr)
            || matches!(
                expr.peel_parens(),
                Expr::Ternary { .. } | Expr::Binary { .. }
            ) && self.is_container_choice(expr)
            || super::topic_container::is_block_topic(expr)
            || Self::reads_variable_element(expr)
            || Self::reads_variable_slice(expr)
    }

    /// Compile `expr`, for which [`Self::names_tail_container`] holds, as the
    /// container it names: for a slice the List of its elements' containers.
    // Cost: O(n), n = nodes of `expr`.
    // ast-walkers: allow -- a spine: follows the operands a conditional chooses from
    pub(super) fn compile_tail_container(&mut self, expr: &Expr) {
        if Self::reads_variable_slice(expr) {
            let slice = expr.peel_parens();
            self.compile_expr(slice);
            self.keep_slice_containers(slice);
        } else if matches!(expr.peel_parens(), Expr::Binary { .. })
            && self.compile_container_choice(expr, |c, arm| {
                // `do { %h<a> // 3 }`: the operand chosen is the tail.
                if c.names_tail_container(arm) {
                    c.compile_tail_container(arm);
                } else {
                    c.compile_expr(arm);
                }
            })
        {
        } else {
            self.compile_return_rw_arg(expr);
        }
    }

    /// Whether `expr` is a slice of a variable, `@a[0, 1]` or `$r<x y>`.
    // Cost: O(d), d = depth of the subscript chain.
    fn reads_variable_slice(expr: &Expr) -> bool {
        let expr = expr.peel_parens();
        let (Expr::Index { target, .. } | Expr::MultiDimIndex { target, .. }) = expr else {
            return false;
        };
        is_slice(expr) && chain_root(target).is_some_and(is_named_variable)
    }

    /// Whether `expr` is one element of a variable or of what an expression
    /// answers, `@a[0]`, `$r<x><y>` or `@s[1;0]`, without an adverb.
    // Cost: O(d), d = depth of the subscript chain.
    fn reads_variable_element(expr: &Expr) -> bool {
        let expr = expr.peel_parens();
        // `%h<a b>` as well: the op lists the containers of the keys.
        let below = match expr {
            Expr::Index {
                target,
                index,
                is_positional: false,
                ..
            } if matches!(index.peel_parens(), Expr::ArrayLiteral(_)) => target,
            _ => expr,
        };
        matches!(expr, Expr::Index { .. } | Expr::MultiDimIndex { .. })
            && chain_root(below).is_some_and(is_named_variable)
    }

    /// [`Self::names_tail_container`] for the tail of a branch, which in a
    /// block that hands out its tail's container is also an element.
    // Cost: O(d), d = depth of the subscript chain.
    pub(super) fn branch_names_container(&self, expr: &Expr) -> bool {
        self.names_tail_container(expr)
            || (self.rw_tail_block
                && if self.rw_tail {
                    self.rw_tail_shape_is_container(expr)
                } else {
                    self.is_container_choice(expr)
                })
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
            assign => method_assign(assign).is_some(),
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

    /// Run `$o.a = v`, and answer the expression that names the container it
    /// stored into. The method runs once. `None`, with nothing emitted, for any
    /// other expression.
    // Cost: O(n), n = nodes of `expr`.
    pub(super) fn assigned_accessor_source(&mut self, expr: &Expr) -> Option<Expr> {
        let expr = expr.peel_parens();
        let call = match method_assign(expr)? {
            MethodAssign::Call(call) => call,
            MethodAssign::Expanded(result) => {
                self.outside_container_position(|c| c.compile_expr(expr));
                self.finish_call_result_store(&result);
                return Some(result);
            }
            MethodAssign::OnSelf(method, value) => {
                let accessor = Expr::MethodCall {
                    target: Box::new(Expr::BareWord("self".to_string())),
                    name: crate::symbol::Symbol::intern(method),
                    args: Vec::new(),
                    modifier: None,
                    quoted: false,
                    sugar: false,
                };
                return Some(self.assign_through_method(accessor, value.clone()));
            }
        };
        let Expr::ArrayLiteral(args) = call.method_args else {
            return None;
        };
        let target = Box::new(call.invocant.clone());
        let method = match call.method {
            Expr::Literal(name) => Expr::MethodCall {
                target,
                name: crate::symbol::Symbol::intern(name.as_str()?),
                args: args.clone(),
                modifier: None,
                quoted: false,
                sugar: false,
            },
            name => Expr::DynamicMethodCall {
                target,
                name_expr: Box::new(name.clone()),
                args: args.clone(),
                modifier: None,
                quoted: true,
            },
        };
        Some(if super::expr_call_result::changes_element(&method) {
            self.assign_to_call_result(method, call.value.clone())
        } else {
            self.assign_through_method(method, call.value.clone())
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

    /// Whether the variable `name` is declared in this routine or block.
    // Cost: O(1).
    fn declares_variable(&self, name: &str) -> bool {
        self.local_map
            .get(name)
            .is_some_and(|slot| self.declared_slots.contains(slot))
    }

    /// Whether `name` is a variable from around this routine or block, or a
    /// parameter of a routine. A `.map` takes the values of a parameter's slice.
    // Cost: O(1).
    fn comes_from_outside(&self, name: &str) -> bool {
        !self.local_map.contains_key(name)
            || !(self.rw_tail_elems_only || self.declares_variable(name))
    }

    /// Whether `expr` is an array that a caller of this routine or block may
    /// name too: one from outside of it, or a parameter.
    // Cost: O(n), n = methods of the chain that answer their invocant.
    fn is_shared_array(&self, expr: &Expr) -> bool {
        // A `.map` takes the values of a Slip that its block answers.
        if self.rw_tail_elems_only {
            return false;
        }
        let is_own = |name: &str| self.declares_variable(name);
        match super::list_item_cells::array_behind(expr) {
            Expr::ArrayVar(name) => name.starts_with('!') || !is_own(&format!("@{name}")),
            Expr::Var(name) => self.local_map.contains_key(name.as_str()) && !is_own(name),
            Expr::BareWord(name) => {
                let name = format!("\\{name}");
                self.local_map.contains_key(name.as_str()) && !is_own(&name)
            }
            _ => false,
        }
    }

    /// `slip @a` as the value of a routine or block, reading the containers of the
    /// elements of an array it shares with its caller. `None` for anything else.
    // Cost: O(n), n = AST nodes of `expr`.
    pub(super) fn returned_slip_cells(&self, expr: &Expr) -> Option<Expr> {
        let Expr::Call { name, args, .. } = expr.peel_parens() else {
            return None;
        };
        let [list] = args.as_slice() else {
            return None;
        };
        (*name == crate::sym!("slip") && self.is_shared_array(slip_operand(list).unwrap_or(list)))
            .then(|| self.core_list_cells(expr, super::list_item_cells::containers_source))
            .flatten()
    }

    /// [`Self::keep_returned_slice`] for a block that runs in place (`do { … }`,
    /// a branch): the array of a `|@a` is still there after it.
    // Cost: as `keep_returned_slice`.
    pub(super) fn keep_block_slice(&mut self, expr: &Expr) {
        if !self.rw_tail_elems_only
            && let Some(operand) = slip_operand(expr.peel_parens())
            && matches!(
                super::list_item_cells::array_behind(operand),
                Expr::ArrayVar(_)
            )
        {
            self.mark_trailing_slip_as_cells(expr);
        } else {
            self.keep_returned_slice(expr);
        }
    }

    /// The value of a routine or block just compiled is `expr`: a slice of a
    /// variable from outside of it is the List of the elements' containers.
    /// Nothing else sees the containers of a variable of its own.
    // Cost: O(d), d = depth of the subscript chain, plus the parentheses.
    pub(super) fn keep_returned_slice(&mut self, expr: &Expr) {
        if let Some(operand) = slip_operand(expr.peel_parens())
            && self.is_shared_array(operand)
        {
            // `sub f { |@a }`: the Slip holds the elements themselves.
            self.mark_trailing_slip_as_cells(expr);
            return;
        }
        let expr = expr.peel_parens();
        if let Expr::Index { target, .. } | Expr::MultiDimIndex { target, .. } = expr
            && let Some(name) = chain_root(target).and_then(|root| match root {
                Expr::ArrayVar(name) => Some(format!("@{name}")),
                Expr::HashVar(name) => Some(format!("%{name}")),
                Expr::Var(name) => Some(name.clone()),
                _ => None,
            })
            // An attribute (`$!h`) is outside of the method it has a slot in.
            && (name.starts_with('!') || self.comes_from_outside(&name))
        {
            if matches!(expr, Expr::Index { index, is_positional: false, .. }
                if matches!(index.peel_parens(), Expr::ArrayLiteral(_) | Expr::ArrayVar(_)))
            {
                // `%h<a b>`, whose plain read has no container for a missing key.
                self.mark_trailing_index_as_invocant_ref(expr, false, true, false);
            } else {
                self.keep_slice_containers(expr);
            }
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

    /// Whether `expr` assigns through what a method answers, `$o.a = v`.
    // Cost: O(1), plus the parentheses around `expr`.
    pub(super) fn assigns_through_accessor(expr: &Expr) -> bool {
        method_assign(expr.peel_parens()).is_some()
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
}
