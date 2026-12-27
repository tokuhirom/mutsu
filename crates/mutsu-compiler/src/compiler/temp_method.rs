//! `temp` / `let` over a method-call lvalue (`Stmt::TempMethodAssign`) and over
//! an element (`Stmt::Let` with an `index` or a nested lvalue).

use super::Compiler;
use crate::ast::{Expr, Stmt};
use crate::opcode::OpCode;
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

impl Compiler {
    /// `temp $obj.m = v`, `let Type.^meta = v`, a bare `temp $obj.m;`: save
    /// what the rw call yields now, then (when a value is given) assign through
    /// it. The save is restored at scope exit for `temp`, and only on a failed
    /// scope for `let`.
    ///
    /// `self` and the `$.attr` spelling save the frame's invocant, the one
    /// object every holder shares. Any other invocant -- a variable, an
    /// element, a type object -- saves the ATTRIBUTE through
    /// `__mutsu_temp_method_save`: its old value goes back through the same rw
    /// accessor, so `$obj` stays the one shared object (#16144) and a type
    /// object's class-level state (`temp Bla.^table`, Red) is what is restored
    /// (#18392).
    ///
    /// With `keep_value` the statement is an expression (`say (temp $o.m = v)`)
    /// and leaves its value: what was assigned, or what the call yields.
    // Cost: O(n), n = nodes in the method arguments and the assigned value.
    pub(super) fn compile_temp_method_assign(&mut self, stmt: &Stmt, keep_value: bool) {
        let Stmt::TempMethodAssign {
            var_name,
            method_name,
            method_args,
            value,
            is_let,
            is_attribute,
            type_invocant,
            invocant_expr,
            method_expr,
        } = stmt
        else {
            return;
        };
        let (is_let, is_attribute, type_invocant) = (*is_let, *is_attribute, *type_invocant);
        let invocant_expr = invocant_expr.as_deref();
        // Named three times below, evaluated once (`temp @o[$i++].a = v`).
        let invocant = if let Some(e) = invocant_expr {
            if super::assigned_element::reads_the_same_again(e) {
                e.clone()
            } else {
                self.hold_stash_key(e).1
            }
        } else if var_name == "self" || type_invocant {
            Expr::BareWord(var_name.clone())
        } else {
            Expr::Var(var_name.clone())
        };
        // The save and the assignment call one method, so a name that has to be
        // computed (`temp $obj."{ $i++ }"()`) is computed once.
        let method = match method_expr {
            Some(name) => self.hold_stash_key(name).1,
            None => Expr::Literal(crate::ast::Literal::str(method_name.clone())),
        };
        let frame_invocant = invocant_expr.is_none() && (var_name == "self" || is_attribute);
        if frame_invocant {
            let slot = self.local_map.get(var_name).copied();
            let name_idx = self.variable_name_constant(var_name);
            self.code.emit(OpCode::LetSave {
                name_idx,
                is_temp: !is_let,
                slot,
            });
        } else {
            let save = Expr::Call {
                name: Symbol::intern("__mutsu_temp_method_save"),
                args: vec![
                    invocant.clone(),
                    method.clone(),
                    Expr::ArrayLiteral(method_args.clone()),
                    Expr::Literal(if is_let {
                        crate::ast::Literal::FALSE
                    } else {
                        crate::ast::Literal::TRUE
                    }),
                ],
                listop: false,
            };
            self.compile_expr(&save);
            self.code.emit(OpCode::Pop);
        }
        let Some(value) = value else {
            if keep_value {
                let (target, args) = (Box::new(invocant), method_args.clone());
                self.compile_expr(&match method_expr {
                    Some(_) => Expr::DynamicMethodCall {
                        target,
                        name_expr: Box::new(method),
                        args,
                        modifier: None,
                        quoted: true,
                    },
                    None => Expr::MethodCall {
                        target,
                        name: Symbol::intern(method_name),
                        args,
                        modifier: None,
                        quoted: false,
                        sugar: false,
                    },
                });
            }
            return;
        };
        let value = match value {
            Expr::Unary {
                op: TokenKind::Pipe,
                ..
            } => Expr::Grouped(Box::new(value.clone())),
            _ => value.clone(),
        };
        // The variable the call's result is written back to: none for an
        // element, and a sigilless spelling for a type object, which is no
        // variable to rebind.
        let target_var = if invocant_expr.is_some() {
            None
        } else if type_invocant {
            Some(format!("\\{var_name}"))
        } else {
            Some(var_name.clone())
        };
        let assign_expr = crate::lvalue_call::assign_method(
            invocant,
            method,
            method_args.clone(),
            value,
            crate::lvalue_call::AssignMethodHints {
                target_var,
                ..Default::default()
            },
        );
        self.compile_expr(&assign_expr);
        if !keep_value {
            self.code.emit(OpCode::Pop);
        }
    }

    /// Compile the `let` / `temp` statement `stmt` over an element and answer
    /// the expression that names the element; `None`, with nothing emitted, for
    /// any other statement.
    // Cost: O(n), n = nodes of the statement.
    pub(super) fn compile_let_element(&mut self, stmt: &Stmt) -> Option<Expr> {
        let Stmt::Let {
            name,
            index,
            value,
            is_temp,
            nested_lvalue,
            ..
        } = stmt
        else {
            return None;
        };
        // A compound element temp (`temp $t[1]<k>[1] = v`, `temp (@a)[0] = v`):
        // `value` is the whole element assignment; temporize the element it
        // targets. A bare one (`temp (@a)[0]`) carries just the element and
        // only saves it.
        if *nested_lvalue && let Some(elem) = value.as_deref() {
            match elem {
                Expr::IndexAssign {
                    target,
                    index,
                    value,
                    is_positional,
                    ..
                } => {
                    return Some(self.compile_let_save_elem(
                        target,
                        index,
                        *is_positional,
                        *is_temp,
                        Some(value),
                    ));
                }
                Expr::Index {
                    target,
                    index,
                    is_positional,
                    ..
                } => {
                    return Some(self.compile_let_save_elem(
                        target,
                        index,
                        *is_positional,
                        *is_temp,
                        None,
                    ));
                }
                _ => {}
            }
        }
        // A single-level element temp (`temp @a[i] = v`, `let %h<k>`).
        let key = index.as_deref()?;
        let container = if let Some(stripped) = name.strip_prefix('@') {
            Expr::ArrayVar(stripped.to_string())
        } else if let Some(stripped) = name.strip_prefix('%') {
            Expr::HashVar(stripped.to_string())
        } else {
            Expr::Var(name.clone())
        };
        Some(self.compile_let_save_elem(
            &container,
            key,
            !name.starts_with('%'),
            *is_temp,
            value.as_deref(),
        ))
    }

    /// Emit an ELEMENT `let`/`temp` (`temp @a[i] = v`, `temp $t[1]<k>[1] = v`):
    /// save the element `container[key]`, then assign `value` to it (if any),
    /// so scope exit writes the old value back into that element in place
    /// (#9434). When the container does not exist yet, `LetSaveElem` leaves
    /// `True` and the element is saved again once the assignment has vivified
    /// the path. Each subscript is evaluated once. Answers the expression that
    /// names the element.
    // Cost: O(n), n = nodes of the operands.
    fn compile_let_save_elem(
        &mut self,
        container: &Expr,
        key: &Expr,
        is_positional: bool,
        is_temp: bool,
        value: Option<&Expr>,
    ) -> Expr {
        let written = Expr::Index {
            target: Box::new(container.clone()),
            index: Box::new(key.clone()),
            is_positional,
            spelling: Default::default(),
        };
        let element = self.with_subscripts_held(&written);
        let Expr::Index {
            target: container,
            index: key,
            ..
        } = &element
        else {
            return element;
        };
        self.compile_expr(container);
        self.compile_expr(key);
        self.code.emit(OpCode::LetSaveElem {
            is_temp,
            is_positional,
        });
        if let Some(value) = value {
            self.compile_expr(&Expr::IndexAssign {
                target: container.clone(),
                index: key.clone(),
                value: Box::new(value.clone()),
                is_positional,
                spelling: Default::default(),
            });
            self.code.emit(OpCode::Pop);
        }
        let saved = self.code.emit(OpCode::JumpIfFalse(0));
        self.compile_expr(container);
        self.compile_expr(key);
        self.code.emit(OpCode::LetSaveElemVivified {
            is_temp,
            is_positional,
        });
        self.code.patch_jump(saved);
        element
    }
}
