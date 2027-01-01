//! Compile stores whose result is used as a container.

use super::*;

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

impl Compiler {
    /// Whether `(target) = v` runs `target` once and stores through the
    /// container it answers: a block or conditional run in place, or the bind
    /// of an element.
    // Cost: O(n), n = the expressions `target` chooses from.
    pub(in crate::compiler) fn answers_assignable(target: &Expr) -> bool {
        call_result::binds_element(target)
            || Self::is_bind_container_block(target)
                && !matches!(target, Expr::Grouped(_) | Expr::PhaserExpr { .. })
                && !matches!(target, Expr::DoStmt(stmt)
                    if crate::ast::decl_compound_assign::declared(stmt).is_some())
    }

    /// Run `call = value`: `call` runs once, its result is bound to a
    /// temporary, and the value is stored through that. Answers the temporary.
    // Cost: O(n), n = nodes of `call` and `value`.
    pub(in crate::compiler) fn assign_to_call_result(&mut self, call: Expr, value: Expr) -> Expr {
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

    /// Run `call = value` for a method call, and bind a temporary to the
    /// container the assignment stored into. Answers the temporary. The
    /// assignment runs as it does in a statement of its own, with its checks and
    /// its messages. One that knows of no container (a native attribute, the
    /// value of a Pair) runs no code of the program, so the method is asked.
    // Cost: O(n), n = nodes of `call` and `value`.
    pub(in crate::compiler) fn assign_through_method(
        &mut self,
        mut call: Expr,
        value: Expr,
    ) -> Expr {
        let invocant = call_result::bind_invocant(&mut call);
        let assign = crate::rakuast::lower_expression_assign(crate::ast::parsed::Assign::written(
            call.clone(),
            value,
        ));
        let (decl, result) =
            call_result::bind_call_result(crate::lvalue_call::answering_container(assign));
        self.outside_container_position(|c| {
            for stmt in invocant.iter().chain([&decl]) {
                c.compile_stmt(stmt);
            }
        });
        if let Expr::Var(name) = &result {
            self.note_call_result(name, &call);
        }
        self.ask_call_result_again(&result);
        result
    }

    /// Compile `(@a[i] = v) OP= rhs` and `(@a[i] = v).=method`: the assignment
    /// runs, then the operator changes its element. `false`, with nothing
    /// emitted, for any other target.
    // Cost: O(n), n = nodes of `target` and `rhs`.
    pub(in crate::compiler) fn compile_compound_on_assigned(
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
    pub(in crate::compiler) fn run_element_assign(&mut self, expr: &Expr) -> Option<Expr> {
        if !Self::assigns_to_element(expr) {
            return self.assigned_accessor_source(expr);
        }
        let source = self.stored_element(expr)?;
        if matches!(source, Expr::Ternary { .. }) {
            let (decl, temp) = call_result::bind_call_result(source);
            self.outside_container_position(|c| c.compile_stmt(&decl));
            return Some(temp);
        }
        Some(source)
    }

    /// Run a store, keeping a shaped array's result as the value arm of
    /// a choice for callers that need to compile the element separately.
    // Cost: O(n), n = nodes in the assignment.
    pub(in crate::compiler) fn stored_element(&mut self, expr: &Expr) -> Option<Expr> {
        self.element_store_result(expr, false)
    }

    /// Run `(ASSIGNMENT) = value`, where ASSIGNMENT is to an element or a scalar
    /// variable or is itself such an assignment, and answer the expression that
    /// names the container. `None`, with nothing emitted, for any other
    /// expression.
    // Cost: O(n), n = nodes of `expr`.
    // ast-walkers: allow -- compiles one chain of assignments, innermost first
    pub(in crate::compiler) fn run_assign_to_assigned(&mut self, expr: &Expr) -> Option<Expr> {
        let args = match expr.peel_parens() {
            Expr::LvalueCall { args, form } if is_assign_callable(form.name(), args) => args,
            Expr::Call { name, args, .. } if name.with_str(|n| is_assign_callable(n, args)) => args,
            _ => return None,
        };
        if Self::answers_assignable(&args[0]) {
            return Some(self.assign_to_call_result(args[0].clone(), args[2].clone()));
        }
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
    pub(in crate::compiler) fn run_compound_on_element(&mut self, expr: &Expr) -> Option<Expr> {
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
    pub(in crate::compiler) fn assigned_element_source(&mut self, expr: &Expr) -> Option<Expr> {
        if !Self::assigns_to_element(expr) {
            return None;
        }
        self.element_store_result(expr, true)
    }

    // Cost: O(n), n = nodes of the assignment.
    fn element_store_result(&mut self, expr: &Expr, check_custom: bool) -> Option<Expr> {
        self.outside_container_position(|c| {
            let (assign, element, holder) = c.held_element_assign(expr)?;
            let custom = check_custom && !matches!(holder, Expr::ArrayVar(_) | Expr::HashVar(_));
            let positional = Self::positional_store(&assign);
            if !positional && !custom {
                c.compile_expr(&assign);
                c.code.emit(OpCode::Pop);
                return Some(element);
            }
            let (_, result) = c.hold_stash_key(&assign);
            let element = if positional {
                c.positional_result(&holder, element, result.clone())
            } else {
                element
            };
            if !custom {
                return Some(element);
            }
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

    // Cost: O(1).
    fn positional_store(assign: &Expr) -> bool {
        matches!(
            assign,
            Expr::IndexAssign {
                is_positional: true,
                ..
            } | Expr::MultiDimIndexAssign {
                is_positional: true,
                ..
            }
        )
    }

    /// Shaped ASSIGN-POS returns the stored value. Keep the decision dynamic
    /// because e.g. the same parameter can receive either kind of array.
    // Cost: O(n), n = nodes in the held target.
    fn positional_result(&mut self, holder: &Expr, element: Expr, result: Expr) -> Expr {
        self.compile_expr(holder);
        self.code.emit(OpCode::IsShapedArray);
        let name = format!("__mutsu_shaped_store_{}", self.code.ops.len());
        let slot = self.alloc_local(&name);
        self.code.emit(OpCode::SetLocal(slot));
        Expr::Ternary {
            cond: Box::new(Expr::Var(name)),
            then_expr: Box::new(Expr::Call {
                name: crate::sym!("nqp::decont"),
                args: vec![result],
                listop: Default::default(),
            }),
            else_expr: Box::new(element),
        }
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
                // A literal type object can itself run .Str or warn (#24736).
                let index = Box::new(
                    if *is_positional && crate::rakuast::compound::is_position_block(index) {
                        self.held_block_position(&holder, index)
                    } else if !*is_positional
                        && matches!(index.peel_parens(),
                    Expr::Literal(v) if matches!(v.view(), crate::ast::LitView::Package(_)) || v.is_nil())
                    {
                        self.hold_stash_key(index).1
                    } else {
                        self.held_subscript(index)
                    },
                );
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
    pub(in crate::compiler) fn with_subscripts_held(&mut self, element: &Expr) -> Expr {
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
            } => {
                let target = self.held_chain(target);
                let index = if *is_positional && crate::rakuast::compound::is_position_block(index)
                {
                    self.held_block_position(&target, index)
                } else {
                    self.held_subscript(index)
                };
                Expr::Index {
                    target: Box::new(target),
                    index: Box::new(index),
                    is_positional: *is_positional,
                    spelling: *spelling,
                }
            }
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

    /// The variable that keeps the position the block `index` of a subscript
    /// answers for the length of `holder`, so that the block runs once.
    // Cost: O(n), n = nodes of both operands.
    fn held_block_position(&mut self, holder: &Expr, index: &Expr) -> Expr {
        let position = crate::rakuast::compound::block_position(holder, index);
        self.hold_stash_key(&position).1
    }

    /// `index`, or the variable that keeps its value. A literal needs none, and
    /// a WhateverCode has to stay in the subscript, which gives it the length.
    // Cost: O(n), n = nodes of `index`.
    pub(super) fn held_subscript(&mut self, index: &Expr) -> Expr {
        match index.peel_parens() {
            Expr::Literal(_) | Expr::WhateverCurry(..) => index.clone(),
            _ => self.hold_stash_key(index).1,
        }
    }
}
