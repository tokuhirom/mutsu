//! A nested element as an argument of a method (`$o.m(%h<a><b>)`), whose
//! missing levels a parameter that binds its container creates on its first
//! write.
//!
//! The common subscripts, whose keys are variables and constants, compile to
//! the ordinary read ending in `IndexArgRef`, which reads the path again as
//! locations when a level turns out to be missing
//! (`vm_missing_path_arg.rs`). A key whose second run could be noticed
//! (`%h{f()}<b>`) needs the callee's answer before it runs.

use super::*;
use crate::opcode::{RwArgCallee, RwArgCalleeMark};
use crate::token_kind::TokenKind;

/// Whether evaluating a key twice is the same as once, and it compiles to ops
/// that `key_op_effect` in `vm_missing_path_arg.rs` lists.
struct RunsAgain {
    answer: bool,
}

impl<'ast> crate::ast_visit::Visit<'ast> for RunsAgain {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            // The body of a WhateverCode does not run here.
            Expr::Literal(_) | Expr::Var(_) | Expr::WhateverCurry(..) => {}
            Expr::Binary {
                op: TokenKind::Plus | TokenKind::Minus | TokenKind::Star,
                ..
            }
            | Expr::Grouped(_) => crate::ast_visit::walk_expr(self, expr),
            _ => self.answer = false,
        }
    }
}

// Cost: O(n), n = nodes of `key`.
fn may_run_again(key: &Expr) -> bool {
    let mut check = RunsAgain { answer: true };
    crate::ast_visit::Visit::visit_expr(&mut check, key);
    check.answer
}

/// Whether the path `element` is one that the VM can read again.
// Cost: O(n), n = nodes of `element`.
fn is_plain_path(mut element: &Expr) -> bool {
    while let Expr::Index { target, index, .. } = element {
        if !may_run_again(index) {
            return false;
        }
        element = target;
    }
    matches!(
        element,
        Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::BareWord(_)
    )
}

impl Compiler {
    /// What the gate of the method argument `arg` asks about: its signature
    /// index, or any positional parameter when a slip before it hides that.
    // Cost: O(1).
    pub(super) fn asked_positional(positional: Option<u32>, arg: &Expr) -> Option<u32> {
        positional.or_else(|| {
            (!Self::is_named_arg_expr(arg)).then_some(crate::opcode::RWARG_POSITIONAL_UNKNOWN)
        })
    }

    /// [`argument_source`](super::list_item_cells::argument_source) of an
    /// argument of `.method`. Only the methods of the unit are known not to be
    /// core ones, which read the items.
    // Cost: O(n), n = nodes of `arg`.
    pub(super) fn method_argument_source(&self, method: &str, arg: &Expr) -> Option<Expr> {
        self.unit_writes
            .declares_method(method)
            .then(|| self.core_list_cells(arg, super::list_item_cells::argument_source))
            .flatten()
    }

    /// Compile `arg` when it is a nested element with a key that must run
    /// once only; `false`, with nothing compiled, for any other argument.
    // Cost: O(n), n = nodes of `arg`.
    pub(super) fn compile_nested_method_arg(
        &mut self,
        method: &str,
        positional: Option<u32>,
        below: u32,
        arg: &Expr,
    ) -> bool {
        let element = Self::peel_assign_parens(arg);
        if !Self::is_nested_element(element) || is_plain_path(element) {
            return false;
        }
        let Some(positional) = Self::asked_positional(positional, arg) else {
            return false;
        };
        let name_idx = self.code.add_constant(Value::str(method.to_string()));
        self.compile_nested_arg_of(RwArgCallee::Method { name_idx }, positional, below, element);
        true
    }

    // Cost: O(1).
    fn is_nested_element(element: &Expr) -> bool {
        matches!(element, Expr::Index { target, .. } if matches!(**target, Expr::Index { .. }))
            && !Self::index_arg_is_whatever_slice(element)
    }

    // Cost: O(n), n = nodes of `element`.
    fn compile_nested_arg_of(
        &mut self,
        callee: RwArgCallee,
        positional: u32,
        stack_offset: u32,
        element: &Expr,
    ) {
        let mark = RwArgCalleeMark {
            positional,
            stack_offset,
            callee: callee.clone(),
        };
        // The ordinary read keeps its mark: a slice whose elements the callee
        // writes is not what the gate asks about.
        self.compile_nested_element_arg(mark, element, |c| {
            c.compile_method_arg_with_escape(element, false);
            c.mark_arg_index_as_container_candidate_callee(
                callee,
                Some(positional),
                stack_offset,
                element,
            );
        });
    }

    /// Compile one argument of `$o."$name"(...)`, with the method's name (or
    /// its code) and `below` arguments on the stack under it.
    // Cost: O(n), n = nodes of `arg`.
    pub(super) fn compile_dynamic_method_arg(
        &mut self,
        positional: Option<u32>,
        below: u32,
        arg: &Expr,
    ) {
        self.compile_late_method_arg(RwArgCallee::DynamicMethod, positional, below, arg);
    }

    /// Compile the arguments of a hyper method call, whose `callee` the
    /// elements decide.
    // Cost: O(n), n = nodes of `args`.
    pub(super) fn compile_hyper_method_args(&mut self, callee: &RwArgCallee, args: &[Expr]) {
        let positional = Self::arg_positional_indices(args);
        for (i, arg) in args.iter().enumerate() {
            self.compile_late_method_arg(callee.clone(), positional[i], i as u32, arg);
            self.mark_slip_arg(arg, i, |_| callee.clone());
        }
    }

    /// Compile one argument of a call whose `callee` only the run knows.
    // Cost: O(n), n = nodes of `arg`.
    fn compile_late_method_arg(
        &mut self,
        callee: RwArgCallee,
        positional: Option<u32>,
        below: u32,
        arg: &Expr,
    ) {
        let element = Self::peel_assign_parens(arg);
        let asked = Self::asked_positional(positional, arg);
        if let Some(positional) = asked
            && Self::is_nested_element(element)
            && !is_plain_path(element)
        {
            self.compile_nested_arg_of(callee, positional, below, element);
            return;
        }
        self.compile_method_arg(arg);
        if Self::may_hand_out_container(arg) {
            self.mark_arg_as_rw_container_candidate_callee(callee, positional, below, arg);
            return;
        }
        self.mark_arg_index_as_container_candidate_callee(callee, asked, below, arg);
    }
}
