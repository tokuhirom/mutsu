//! Scalars bound with no container of their own, decided at compile time
//! (ADR-19693 D2, stage 2a).
//!
//! rakudo binds an `is rw` parameter to the caller's container, and a source
//! with no container is refused: `my $i := 5; inc($i)` dies with
//! `X::Parameter::RW`, and a multi whose only candidate is `is rw` does not
//! match it. A readonly `$` parameter was already decided here
//! (`Compiler::readonly_scalar_params`, #13782). This module adds the other
//! sources the compiler can decide: a declaration bound to a value
//! (`my $i := 5`), a readonly alias (`my $y := $p` for a readonly `$p`) and a
//! readonly pointy `for` parameter. A call argument naming one is compiled as a
//! value with a `NIL` arg source, so no callee probes the caller by name.
//!
//! A declaration's verdict lives in its lexical scope frame
//! ([`ScopeFrame::record_readonly_scalar`]), so a shadow in a nested block
//! and the end of the block both answer correctly, and a closure sees it
//! through `enclosing_scopes`. It holds only if nothing rebinds the name
//! anywhere in the unit, or in the declaring body
//! ([`super::rebound_scalars`], [`Compiler::narrow_rebound_scalars`]).
//!
//! [`ScopeFrame::record_readonly_scalar`]: super::lex_scope::ScopeFrame::record_readonly_scalar

use super::Compiler;
use crate::ast::Expr;
use crate::symbol::Symbol;

impl Compiler {
    /// Decide which scalars the routine or closure `body` this compiler is for
    /// rebinds, when the enclosing unit's scan answered
    /// [`Unknown`](super::rebound_scalars::ReboundScalars::Unknown). Only the
    /// body's own declarations are asked about, and only code inside the body
    /// sees them, so an `EVAL` in another routine cannot rebind them: without
    /// this, one `EVAL` or `CALLER::` anywhere in a file made `$o.a = $i` in
    /// every loop of the file five times slower.
    // Cost: O(1) when the unit was decided; else O(n), n = `body`'s AST.
    pub(super) fn narrow_rebound_scalars(&mut self, body: &[crate::ast::Stmt]) {
        use super::rebound_scalars::{ReboundScalars, rebound_scalars};
        if matches!(*self.rebound_scalars, ReboundScalars::Unknown) {
            self.rebound_scalars = std::sync::Arc::new(rebound_scalars(body));
        }
    }

    /// Empty the slots a statement took for scalars of its blocks that a `:=`
    /// may have bound elsewhere: the ones from `first` on whose name means
    /// another variable again now. A `state` variable's slot is written back
    /// when the frame ends, so it stays.
    // Cost: O(s), s = slots from `first` on.
    pub(super) fn forget_rebound_slots(&mut self, first: usize) {
        for slot in first..self.code.locals.len() {
            let name = &self.code.locals[slot];
            if Self::is_plain_scalar_name(name)
                && !self.rebound_scalars.keeps_binding(name)
                && self
                    .local_map
                    .get(name)
                    .is_none_or(|&at| at as usize != slot)
                && !self
                    .code
                    .state_locals
                    .iter()
                    .any(|(state, _)| *state == slot)
            {
                self.code
                    .emit(crate::opcode::OpCode::ForgetSlot(slot as u32));
            }
        }
    }

    /// Whether the innermost declaration of the plain scalar `name` that is in
    /// scope here binds it with no container of its own.
    // Cost: O(d), d = the depth of the lexical scope chain.
    pub(super) fn scope_readonly_scalar(&self, name: &str) -> bool {
        for frame in self.local_scopes.iter().rev() {
            if frame.contains_key(name) {
                return frame.readonly_scalar(name);
            }
        }
        // A name this chunk binds itself but no open scope frame records
        // (a parameter, a loop variable) is not an enclosing scope's.
        if self.local_map.contains_key(name) {
            return false;
        }
        for frame in self.enclosing_scopes.iter().rev() {
            if frame.contains_key(name) {
                return frame.readonly_scalar(name);
            }
        }
        false
    }

    /// Whether `my $name := rhs` binds `$name` with no container of its own:
    /// the RHS is a value (a literal, an operator result over values) or a
    /// readonly scalar, and nothing in the unit rebinds `$name`. Asked before
    /// the declaration is in scope, so a self-referencing RHS reads the outer
    /// binding.
    // Cost: O(|rhs| + d), d = the depth of the lexical scope chain.
    pub(super) fn scalar_bind_is_readonly(&self, name: &str, rhs: &Expr) -> bool {
        Self::is_plain_scalar_name(name)
            && self.rebound_scalars.keeps_binding(name)
            && (Self::expr_yields_container_less_value(rhs) || self.readonly_bind_source(rhs))
    }

    /// Whether the readonly pointy parameter `name` of an `if`/`with`/`orwith`
    /// block ([`crate::ast::var_marks::VarMarks::pointy_readonly`]) binds no
    /// container for the whole block: a plain scalar that nothing in the unit
    /// rebinds. rakudo binds such a parameter readonly, so `r($t)` with an
    /// `is rw` `r` dies with `X::Parameter::RW` (#20922).
    // Cost: O(|name|).
    pub(super) fn pointy_param_is_readonly(&self, name: &str) -> bool {
        Self::is_plain_scalar_name(name) && self.rebound_scalars.keeps_binding(name)
    }

    /// Record the verdict of the plain scalar `name`'s declaration in the
    /// innermost scope frame. A declaration that is not readonly clears the
    /// verdict of an earlier same-scope declaration of the name.
    // Cost: O(|name|).
    pub(super) fn record_scalar_decl_readonly(&mut self, name: &str, readonly: bool) {
        if let Some(frame) = self.local_scopes.last_mut().map(std::rc::Rc::make_mut) {
            frame.record_readonly_scalar(name, readonly);
        }
    }

    /// Record whether the declaration of `name` in the innermost scope frame is
    /// a `my` with a container of its own (`own_container`) that nothing in the
    /// unit rebinds.
    // Cost: O(|name|).
    pub(super) fn record_scalar_decl_writable(&mut self, name: &str, own_container: bool) {
        let writable = own_container
            && Self::is_plain_scalar_name(name)
            && self.rebound_scalars.keeps_binding(name);
        if let Some(frame) = self.local_scopes.last_mut().map(std::rc::Rc::make_mut) {
            frame.record_writable_scalar(name, writable);
        }
    }

    /// Record a parameter that is in a container for the whole body: a plain
    /// scalar that is `is copy` or `is rw`, which nothing in the unit rebinds.
    // Cost: O(|name| + t), t = the parameter's traits.
    pub(super) fn note_writable_scalar_param(&mut self, pd: &crate::ast::ParamDef) {
        if !pd.sigilless
            && !pd.is_invocant
            && !pd.is_variadic()
            && Self::is_plain_scalar_name(&pd.name)
            && pd.traits.iter().any(|t| t == "copy" || t == "rw")
            && self.rebound_scalars.keeps_binding(&pd.name)
        {
            self.writable_scalar_params.insert(pd.name.clone());
        }
    }

    /// Fill `CompiledCode::writable_free_scalars`, once the code's free
    /// variables are final.
    // Cost: O(f * d), f = the code's free variables, d = the depth of the
    // lexical scope chain around the code.
    pub(super) fn record_writable_free_scalars(&mut self) {
        let writable = |sym: &Symbol| {
            sym.with_str(|name| {
                self.enclosing_writable_scalar_params.contains(name)
                    || Self::is_plain_scalar_name(name)
                        && self
                            .enclosing_scopes
                            .iter()
                            .rev()
                            .find(|frame| frame.contains_key(name))
                            .is_some_and(|frame| frame.writable_scalar(name))
            })
        };
        self.code.writable_free_scalars = self
            .code
            .free_var_syms
            .iter()
            .filter(|sym| writable(sym))
            .copied()
            .collect();
    }

    /// Whether a pointy `for` loop parameter named `name` is readonly for the
    /// whole loop body: a plain scalar with no `is rw` / `is copy` / `is raw`,
    /// which nothing in the unit rebinds.
    // Cost: O(|name|).
    pub(super) fn loop_param_is_readonly(&self, name: &str, writable_trait: bool) -> bool {
        !writable_trait
            && Self::is_plain_scalar_name(name)
            && self.rebound_scalars.keeps_binding(name)
    }

    /// Whether a `for` over `iterable` runs once over a readonly scalar
    /// (`sub f($x) { for $x { ... } }`): the topic is then a value.
    // Cost: O(d), d = the depth of the lexical scope chain.
    pub(super) fn is_readonly_scalar_iterable(&self, iterable: &Expr) -> bool {
        matches!(iterable.peel_parens(), Expr::Var(name)
            if Self::is_plain_scalar_name(name) && self.is_readonly_scalar_param(name))
    }

    /// A readonly scalar read, possibly parenthesized.
    // Cost: O(d), d = the depth of the lexical scope chain.
    fn readonly_bind_source(&self, rhs: &Expr) -> bool {
        let mut rhs = rhs;
        while let Expr::Grouped(inner) = rhs {
            rhs = inner;
        }
        matches!(rhs, Expr::Var(src) if self.is_readonly_scalar_param(src))
    }

    /// A `$` variable's name as the AST spells it: no sigil, no twigil, no
    /// package qualifier, and not the topic.
    // Cost: O(|name|).
    fn is_plain_scalar_name(name: &str) -> bool {
        name != "_"
            && name
                .chars()
                .next()
                .is_some_and(|c| c.is_alphabetic() || c == '_')
            && !name.contains("::")
    }
}
