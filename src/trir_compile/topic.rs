//! The topicalizing statements in a TRIR body (ADR-20992 B.1): `given EXPR
//! { ... }`, its statement-modifier form `STMT given EXPR`, and the
//! `with EXPR { ... } else { ... }` desugar built on it.
//!
//! The topic is one mechanism with the `for` loop's (`compile/for_loop.rs`):
//! a read-only boxed slot named `_` for the block, holding the topic's value.
//! A direct write to `$_` declines the routine, as does a mutating method on
//! it (`VALUE_METHODS` admits none), and a resolved callee's `is rw`
//! parameter refuses a read-only slot at compile time.
//!
//! `with X { ... }` reaches here as the parser's scaffold
//! (`crate::with_desugar`):
//!
//! ```text
//! if (my $__with_tmp_N = X).defined { given $__with_tmp_N { BODY } } else { ... }
//! ```
//!
//! The temp is a decontainerized copy of `X`'s value, so reading `X` for its
//! value (a sigilless parameter included) is exactly what the declaration
//! does, and the condition is the untyped `CallDefined` probe, through the
//! same routine (`TrOp::CallDefined`). A `given` over a plain variable (`given $x`, `with $x`)
//! aliases that variable as its topic -- `$_ = ...` and `.push` write back --
//! which a value slot does not, so those decline.

use super::TrirCompiler;
use crate::ast::{Expr, Stmt};
use crate::trir_ir::{TrKind, TrOp};

impl TrirCompiler<'_> {
    /// `given TOPIC { BODY }` (or `BODY given TOPIC`) in sink position.
    pub(super) fn compile_given(
        &mut self,
        topic: &Expr,
        body: &[Stmt],
        is_statement_modifier: bool,
    ) -> Option<()> {
        let aliases = match topic {
            Expr::Var(n) => !crate::with_desugar::is_tmp_name(n),
            Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::Index { .. } => true,
            _ => false,
        };
        if aliases {
            self.note_decline(|| "a `given` aliasing a variable as its topic".to_string());
            return None;
        }
        // The topic is read for its value, as a method receiver is, and held
        // decontainerized: a value slot is what the module doc claims.
        let tk = self.compile_nqp_operand(topic)?;
        self.coerce(tk, TrKind::Obj)?;
        self.ops.push(TrOp::DecontO);
        // The block form is its own scope; the modifier form is not, so a
        // `my` in it stays visible after it -- but its topic does not.
        let saved = (!is_statement_modifier).then(|| self.locals.clone());
        let outer_topic = self.binding_of("_");
        let slot = self.alloc("_", TrKind::Obj);
        self.readonly_slots.push((slot, TrKind::Obj));
        self.store(slot, TrKind::Obj);
        let compiled = self.compile_body(body, true);
        match saved {
            Some(locals) => self.locals = locals,
            None => match outer_topic {
                Some(b) => {
                    self.locals.insert("_".to_string(), b);
                }
                None => {
                    self.locals.remove("_");
                }
            },
        }
        compiled.map(|_| ())
    }

    /// The condition of a `with X { ... }` scaffold, leaving its 0/1 truth on
    /// the int bank, or `None` when `cond` is not that shape. A condition of
    /// that shape that cannot compile declines the routine through `why`.
    pub(super) fn try_compile_with_cond(&mut self, cond: &Expr) -> Option<Option<()>> {
        let Expr::MethodCall {
            target,
            name,
            args,
            modifier: None,
            ..
        } = cond
        else {
            return None;
        };
        if name.resolve() != "defined" || !args.is_empty() {
            return None;
        }
        let Expr::DoStmt(decl) = target.as_ref() else {
            return None;
        };
        let Stmt::VarDecl {
            name: tmp,
            expr,
            type_constraint: None,
            bind: None,
            ..
        } = decl.as_ref()
        else {
            return None;
        };
        if !crate::with_desugar::is_tmp_name(tmp) {
            return None;
        }
        // `with $x` / `with @a` / `with %h<k>` topicalize the variable itself
        // (the scaffold's `given` names it, not the temp); see the module doc.
        if matches!(
            expr,
            Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::Index { .. }
        ) {
            self.note_decline(|| "a `with` over a variable".to_string());
            return Some(None);
        }
        let compiled = (|| {
            let k = self.compile_nqp_operand(expr)?;
            self.coerce(k, TrKind::Obj)?;
            // The declaration assigns: the temp holds the value, not the
            // container a sigilless parameter may be bound to (a `Proxy`
            // stays raw, as `nqp::decont` leaves it, for `CallDefined` to
            // FETCH).
            self.ops.push(TrOp::DecontO);
            let slot = self.alloc(tmp, TrKind::Obj);
            self.store(slot, TrKind::Obj);
            self.load(slot, TrKind::Obj);
            self.ops.push(TrOp::CallDefined);
            Some(())
        })();
        Some(compiled)
    }
}
