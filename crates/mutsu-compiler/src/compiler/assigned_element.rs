//! An element assignment as a container (#23785).
//!
//! `@a[$i++] = 5` yields the element's own container, so a bind, a loop topic,
//! a substitution or an `is rw` parameter around it reaches the element. The
//! store leaves the assigned value, so a position that wants the container runs
//! the assignment, with each subscript evaluated once, and then names the
//! element.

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
        self.return_rw_container_name(expr).is_some() || Self::assigns_to_element(expr)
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
        if !Self::assigns_to_element(target) {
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

    /// Run the element assignment `expr` and answer the expression that names
    /// the element; each subscript, and a call at the root, is evaluated once.
    /// `None`, with nothing emitted, for any other expression.
    // Cost: O(n), n = nodes of `expr`.
    pub(super) fn run_element_assign(&mut self, expr: &Expr) -> Option<Expr> {
        if !Self::assigns_to_element(expr) {
            return None;
        }
        self.outside_container_position(|c| {
            let (assign, element, _) = c.held_element_assign(expr)?;
            c.compile_expr(&assign);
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
