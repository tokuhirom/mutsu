//! A conditional, or a symbolic name, where the program wants a container:
//! `f($c ?? $a !! $b)`, `my $r := $::($name)`, `($c ?? $a !! 3, 4)` (#23488).
//!
//! `?? !!` yields the container of the arm it selects, so an argument, a bind
//! source or a list element that is a conditional is the same thing written in
//! each arm. A symbolic name (`$::($name)`, `MY::{$key}`) is a conditional too:
//! the scopes and their variables are known, and the name picks one of them.

use super::Compiler;
use super::runtime_key_store::KEY_SLOT;
use super::symbolic_name_store::{SymbolicName, symbolic_name};
use crate::ast::{BinaryForm, Expr, IndexSpelling, Literal};
use crate::opcode::{OpCode, RwArgCallee, RwArgCalleeMark};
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

/// Whether `key` is read back from [`Compiler::hold_stash_key`]: the choice was
/// made, and the lookup by name is what is left.
// Cost: O(1).
fn is_held(key: &Expr) -> bool {
    matches!(key, Expr::Var(held) if held.starts_with(KEY_SLOT))
}

// Cost: O(1).
fn is_element(expr: &Expr) -> bool {
    matches!(expr, Expr::Index { .. })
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

    /// Whether `expr` is a conditional with an arm that names a container: a
    /// scalar variable, an element, an attribute or a symbolic name.
    // Cost: O(a), a = arms of the conditional.
    pub(super) fn is_container_choice(&self, expr: &Expr) -> bool {
        let Expr::Ternary {
            then_expr,
            else_expr,
            ..
        } = expr.peel_parens()
        else {
            return false;
        };
        let mut arms = vec![then_expr.as_ref(), else_expr.as_ref()];
        while let Some(arm) = arms.pop() {
            match arm.peel_parens() {
                Expr::Var(name) if !self.is_readonly_scalar_param(name) => return true,
                Expr::Index { .. } | Expr::MultiDimIndex { .. } => return true,
                Expr::SymbolicDeref { sigil, .. } if sigil == "$" => return true,
                source if Self::is_accessor_shaped_arg(source) => return true,
                Expr::AssignExpr {
                    name,
                    is_bind: false,
                    ..
                } if !name.starts_with(['@', '%', '&']) => return true,
                Expr::Ternary {
                    then_expr,
                    else_expr,
                    ..
                } => arms.extend([then_expr.as_ref(), else_expr.as_ref()]),
                _ => {}
            }
        }
        false
    }

    /// Compile a conditional that chooses between containers, each arm by
    /// `arm`. `false`, with nothing emitted, for any other expression.
    // Cost: O(a), a = arms of the conditional, plus compiling them.
    pub(super) fn compile_container_choice(
        &mut self,
        expr: &Expr,
        mut arm: impl FnMut(&mut Self, &Expr),
    ) -> bool {
        if !self.is_container_choice(expr) {
            return false;
        }
        let Expr::Ternary {
            cond,
            then_expr,
            else_expr,
        } = expr.peel_parens()
        else {
            return false;
        };
        self.outside_container_position(|c| c.compile_expr(cond));
        let jump_else = self.code.emit(OpCode::JumpIfFalse(0));
        arm(self, then_expr);
        let jump_end = self.code.emit(OpCode::Jump(0));
        self.code.patch_jump(jump_else);
        arm(self, else_expr);
        self.code.patch_jump(jump_end);
        true
    }

    /// The expression that names the container of a symbolic name (`$::($n)`)
    /// or of a pseudo-package's entry under a run-time key (`OUTER::{$n}`): a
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
            // `($c ?? $a !! $b) = v`
            Expr::LvalueCall { form, args } => {
                let Some(crate::lvalue_call::LvalueCall::AssignCallable(call)) =
                    crate::lvalue_call::classify(form.name(), args)
                else {
                    return None;
                };
                let target = call.callable.peel_parens();
                if !matches!(target, Expr::Ternary { .. }) || !self.is_container_choice(target) {
                    return None;
                }
                self.assigned_choice(target, args.get(2)?)
            }
            expr => self.symbolic_variable_source(expr),
        }
    }

    /// [`Self::symbolic_container_source`] of a name that is only read.
    // Cost: as `symbolic_container_source`.
    fn symbolic_variable_source(&mut self, expr: &Expr) -> Option<Expr> {
        let (stash, key, sigil) = match expr.peel_parens() {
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
            } if !is_held(index) && !matches!(index.as_ref(), Expr::Literal(_)) => {
                let Expr::PseudoStash(stash) = target.as_ref() else {
                    return None;
                };
                (stash.clone(), index.as_ref().clone(), "")
            }
            _ => return None,
        };
        if let Expr::Literal(lit) = &key {
            let key = lit.as_str()?;
            if stash == "LEXICAL::" && !self.lexical_key_is_declared(key) {
                return None;
            }
            return Some(entry(&stash, key));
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

    /// [`Self::compile_choice_arg`] for a method call.
    // Cost: as `compile_choice_arg`.
    pub(super) fn compile_method_choice_arg(
        &mut self,
        method: &str,
        positional: Option<u32>,
        below: u32,
        arg: &Expr,
    ) -> bool {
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
            Expr::Ternary { .. }
                | Expr::SymbolicDeref { .. }
                | Expr::SymbolicDerefAssign { .. }
                | Expr::LvalueCall { .. }
        ) || matches!(expr.peel_parens(), Expr::Index { target, .. }
            if matches!(target.as_ref(), Expr::PseudoStash(_)))
            || Self::is_outer_entry(expr)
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

    /// Whether `expr` is the entry of an enclosing scope under a literal key,
    /// `OUTER::<$x>` or `$OUTER::x`, whose read answers a value.
    // Cost: O(d), d = the parentheses around `expr`.
    pub(super) fn is_outer_entry(expr: &Expr) -> bool {
        let outer = |stash: &str| {
            ["OUTER::", "OUTERS::", "UNIT::"]
                .iter()
                .any(|scope| stash.starts_with(scope))
        };
        match expr.peel_parens() {
            Expr::Index {
                target,
                index,
                is_positional: false,
                ..
            } => {
                matches!(target.as_ref(), Expr::PseudoStash(stash) if outer(stash))
                    && matches!(index.as_ref(), Expr::Literal(key)
                        if key.as_str().is_some_and(|key| key.starts_with('$')))
            }
            Expr::Var(name) => outer(name),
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
            OpCode::GetOuterVar { .. } | OpCode::GetOuterCapture { .. }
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
            OpCode::GetOuterVar { name_idx, slot, .. } => {
                if let Some(slot) = slot {
                    self.code.emit(OpCode::WrapVarRef { name_idx, slot });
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
        if let Some(source) = self.symbolic_container_source(target) {
            self.compile_expr(&var_of(&source));
            return true;
        }
        self.compile_container_choice(target, |c, arm| c.compile_expr(&var_of(arm)))
    }

    /// Compile an element of a list literal that is a conditional or a symbolic
    /// name, keeping the container it names. `false`, with nothing emitted, for
    /// any other element.
    // Cost: O(a), a = arms of the conditional, plus compiling them.
    pub(super) fn compile_list_choice_element(&mut self, elem: &Expr) -> bool {
        if let Some(source) = self.symbolic_container_source(elem) {
            self.compile_list_choice_arm(&source);
            return true;
        }
        self.compile_container_choice(elem, Self::compile_list_choice_arm)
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
            _ => self.compile_expr(arm),
        }
    }
}
