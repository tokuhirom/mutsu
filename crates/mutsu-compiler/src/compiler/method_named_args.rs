//! The literal named arguments of a call site that travel out-of-band.
//!
//! `Dog.new(name => "Rex", legs => 4)` used to build one heap `Pair` per named
//! argument (`MakeNamedArg`) and drop it after the call, ~600 instructions an
//! argument, although the default constructor and the binders only read the
//! key and the value. A site whose named argument has a literal key and a
//! value that no `MakeNamedArg` special case touches compiles the VALUE alone
//! and records `(position, key)` in a `NamedArgsSpec`, as `CallFuncNamed`
//! already does for a sub call. The VM builds the Pairs in place at the
//! site's entry unless a lane consumes the values by key first
//! (`vm_method_named_args`), so every other reader still sees the Pair the
//! eager op would have built.

use super::Compiler;
use super::container_choice::Choice;
use crate::ast::Expr;
use crate::token_kind::TokenKind;
use crate::value::LiteralValueExt;
use crate::value::Value;

/// What the Pair of an out-of-band method named argument holds
/// ([`Compiler::out_of_band_method_named_arg`]).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum MethodNamedValue {
    /// The value itself.
    Plain,
    /// The lazily resolved `VarRef` of a plain lexical scalar or the topic.
    LazyVar,
    /// A readonly parameter's value in its readonly binding container.
    Readonly,
}

impl Compiler {
    /// The key, value expression and value kind of `arg` when it is a named
    /// argument whose Pair the method call site may build itself: a literal
    /// `Str` key (`key => v`, `:key(v)`) and a value whose `MakeNamedArg`
    /// the site can reproduce --
    ///
    /// - a literal, an infix expression (other than a nested `=>`), a string
    ///   interpolation, an `@`/`%` variable or an array/hash composer: the
    ///   plain `key => value` Pair (none of them is `WrapVarRef`-tagged, so
    ///   `MakeNamedArg` paired the value as it was);
    /// - a plain lexical scalar (or the topic) whose argument travels lazily
    ///   (#19384): the Pair of the `WrapVarRef`-tagged value, which the site
    ///   resolves as before (`vm_lazy_named_args`). The site reads a local of
    ///   this frame again there; for a variable of an enclosing scope it has
    ///   the value read here, so none of the arguments `later` may write one;
    /// - a readonly parameter: the Pair of its readonly binding container.
    ///
    /// Any other variable value keeps the in-band op (its Pair captures the
    /// container eagerly), and so do the element, declaration and
    /// sigilless-term shapes. A lexical `&infix:<=>>` keeps it too.
    // Cost: O(l), l = `later`, plus O(o) for the lexical-operator check, o =
    // lexical infix operators in scope.
    pub(super) fn out_of_band_method_named_arg<'a>(
        &self,
        arg: &'a Expr,
        later: &[Expr],
    ) -> Option<(String, &'a Expr, MethodNamedValue)> {
        let peeled = Self::peel_assign_parens(arg);
        let Expr::Binary {
            op: TokenKind::FatArrow,
            left,
            right,
            ..
        } = peeled
        else {
            return None;
        };
        let Expr::Literal(key) = left.as_ref() else {
            return None;
        };
        let crate::ast::LitView::Str(key) = key.view() else {
            return None;
        };
        let kind = match right.as_ref() {
            Expr::Literal(_)
            | Expr::StringInterpolation(_)
            | Expr::ArrayVar(_)
            | Expr::HashVar(_)
            | Expr::BracketArray(..)
            | Expr::Hash(..) => MethodNamedValue::Plain,
            // `k => %h<a> // 3` names a container, which the Pair keeps.
            Expr::Binary { op, .. }
                if !matches!(op, TokenKind::FatArrow) && !self.is_container_choice(right) =>
            {
                MethodNamedValue::Plain
            }
            Expr::Var(_) if self.is_readonly_param_operand(right) => MethodNamedValue::Readonly,
            Expr::Var(name)
                if Self::lazy_named_arg_value_addr(peeled) != 0
                    && (self.local_map.contains_key(name)
                        || name == "_"
                        || later.iter().all(Self::cannot_write_variables)) =>
            {
                MethodNamedValue::LazyVar
            }
            _ => return None,
        };
        if !self.lexical_infix_ops.is_empty()
            && self.lexical_infix_callable(&TokenKind::FatArrow).is_some()
        {
            return None;
        }
        Some((key.to_string(), right.as_ref(), kind))
    }

    /// The spec-entry tag of a lazily travelling variable value `name`: the
    /// `WrapVarRef` operands `emit_wrap_var_ref` would have emitted, with its
    /// container-capture registration.
    // Cost: O(1).
    pub(super) fn named_value_wrap(&mut self, name: &str) -> (u32, u32) {
        let name_idx = self
            .code
            .add_constant(Value::str(self.slot_spelling(name).into_owned()));
        let slot = self.local_map.get(name).copied().unwrap_or(u32::MAX);
        self.register_container_ref_capture_if_free(name);
        (name_idx, slot)
    }

    /// Trim the tail of a sub call site's out-of-band named value compiled
    /// from `before` on, and answer the `WrapVarRef` it moved to the spec.
    ///
    /// A plain variable compiles to `[read, ContainerizePair, WrapVarRef]`;
    /// the `VarRef` is the call site's provenance for a binder that takes the
    /// variable's container, which only a route that builds the Pairs uses.
    /// That route applies the tag itself (`materialize_named_args`), so the
    /// light path binds the bare value without allocating it. A literal that
    /// is not a Pair compiles to `[LoadConst, ContainerizePair]`, and the
    /// `ContainerizePair` (which only rewrites a Pair) is dropped.
    // Cost: O(1).
    pub(super) fn take_named_value_tail(
        &mut self,
        before: usize,
        value: &Expr,
    ) -> Option<(u32, u32, u32)> {
        use crate::opcode::OpCode;
        let wrap = match (value, self.code.ops.get(before..)) {
            (
                Expr::Var(name),
                Some(
                    [
                        _,
                        OpCode::ContainerizePair,
                        OpCode::WrapVarRef { name_idx, slot, .. },
                    ],
                ),
            ) if Self::is_plain_lexical_name(name) => {
                Some((*name_idx, *slot, crate::opcode::NOT_A_LOCAL))
            }
            (
                Expr::CodeVar(_),
                Some(
                    [
                        _,
                        OpCode::ContainerizePair,
                        OpCode::WrapVarRef { name_idx, slot, .. },
                    ],
                ),
            ) => Some((*name_idx, *slot, crate::opcode::NOT_A_LOCAL)),
            (Expr::Literal(v), Some([OpCode::LoadConst(_), OpCode::ContainerizePair]))
                if !v.to_value().is_any_pair_value() =>
            {
                None
            }
            _ => return None,
        };
        // `op_lines` runs parallel to `ops`. Nothing jumps to the popped op:
        // it ends a straight-line operand emitted just now.
        self.code.ops.pop();
        self.code.op_lines.pop();
        wrap
    }

    /// Compile the value of a named argument that travels beside the call's
    /// other arguments. No fat-arrow expression is built for it, so an element
    /// is compiled as its container here, as an in-band Pair compiles it; so is
    /// one that a conditional chooses (`k => %h<a> // 3`).
    // Cost: O(n), n = nodes of `value`.
    // ast-walkers: allow -- a spine: follows the operands a conditional chooses from
    pub(super) fn compile_named_value(&mut self, value: &Expr, escaping: bool) {
        if matches!(value.peel_parens(), Expr::Index { .. }) {
            self.compile_rw_chain_index_arg(value.peel_parens());
        } else if !self.compile_chosen_container(value, |c, arm| {
            c.compile_named_value(arm, escaping);
        }) {
            self.compile_call_arg_with_escape(&super::Compiler::positional_arm(value), escaping);
        }
    }

    /// `$x` for a scalar in parentheses, `($x)`, and `a` for the term `(a)`;
    /// else `expr` itself.
    // Cost: O(d), d = parentheses around `expr`.
    pub(super) fn ungrouped_variable(expr: &Expr) -> &Expr {
        match expr.peel_parens() {
            variable @ (Expr::Var(_) | Expr::BareWord(_)) => variable,
            _ => expr,
        }
    }

    /// Whether the named argument with the value `right` travels as its Pair,
    /// which holds the container `right` answers. So does an assignment to an
    /// element or through an accessor, and a value with a container that one
    /// of the arguments `later` can write: `f(a => ($x = 3), b => ($x = 7))`.
    /// A plain variable has its own way there.
    // Cost: O(l + a), l = `later`, a = operands `right` chooses from.
    pub(super) fn named_value_needs_pair(&self, right: &Expr, later: &[Expr]) -> bool {
        let value = right.peel_parens();
        let names_container = match value {
            Expr::Literal(_)
            | Expr::StringInterpolation(_)
            | Expr::ArrayVar(_)
            | Expr::HashVar(_)
            | Expr::BracketArray(..)
            | Expr::Hash(..)
            | Expr::Var(_) => return false,
            Expr::Binary { .. } => self.is_container_choice(value),
            _ => true,
        };
        if !names_container {
            return false;
        }
        later.iter().any(|arg| !Self::cannot_write_variables(arg))
            || Self::assigns_to_element(value)
            || Self::assigns_through_accessor(value)
            || matches!(value, Expr::CompoundAssign { target, .. }
                if !matches!(target.peel_parens(), Expr::Var(_)))
            || Choice::of(value).is_some_and(|choice| {
                choice
                    .arms()
                    .iter()
                    .any(|arm| Self::is_accessor_shaped_source(arm.peel_parens()))
            })
    }

    /// Whether evaluating the argument `arg` can write no variable: a
    /// literal, a plain variable read, or a fat-arrow pair of those. Any
    /// other expression may run code (a call, an operator a class
    /// overloads, an assignment). So may `$.x`, `@.x` and `%.x`: they are
    /// method calls on `self`, which the parser spells as variables.
    // Cost: O(1).
    pub(super) fn cannot_write_variables(arg: &Expr) -> bool {
        fn plain(e: &Expr) -> bool {
            match e {
                Expr::Literal(_) => true,
                Expr::Var(name) | Expr::ArrayVar(name) | Expr::HashVar(name) => {
                    !name.starts_with('.')
                }
                _ => false,
            }
        }
        match arg {
            Expr::Binary {
                op: TokenKind::FatArrow,
                left,
                right,
                ..
            } => plain(left) && plain(right),
            _ => plain(arg),
        }
    }
}
