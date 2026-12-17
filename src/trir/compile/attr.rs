//! `nqp::getattr` / `nqp::bindattr` sites whose attribute name is a literal
//! (ADR-0121 D3): the name is resolved here, once, instead of by the generic
//! `NqpOpGen` dispatch on every execution.

use super::TrirCompiler;
use crate::ast::Expr;
use crate::core_ext::NqpAttrConvNqpAttrExt;
use crate::core_ext::NqpAttrNameNqpAttrExt;
use crate::runtime::nqp_attr::{NqpAttrConv, NqpAttrName};
use crate::trir::class_operand::ClassOperandSite;
use crate::trir::{TrKind, TrOp};

impl TrirCompiler<'_> {
    /// Lower an attribute op with a literal name. `None`: not such a site,
    /// and the caller takes the generic path. `Some(None)`: an operand
    /// declined.
    pub(super) fn try_attr_op(&mut self, op: &str, args: &[Expr]) -> Option<Option<TrKind>> {
        let arity = match op {
            "getattr" | "getattr_i" | "getattr_n" | "getattr_s" => 3,
            "bindattr" | "bindattr_i" | "bindattr_n" | "bindattr_s" => 4,
            _ => return None,
        };
        if args.len() != arity {
            return None;
        }
        // A storage bind rebinds its handle variable afterwards (ADR-12666
        // §9): the slot then holds what the object answers for the attribute,
        // as the bytecode compiler does. An `IterationBuffer` handle is a view
        // since ADR-12700, and would otherwise keep its detached node.
        let rebind =
            crate::compiler::Compiler::bindattr_storage_rebind_target(&format!("nqp::{op}"), args);
        let Expr::Literal(lit) = &args[2] else {
            return None;
        };
        let crate::ast::LitView::Str(name) = lit.view() else {
            return None;
        };
        let site = Box::new((NqpAttrName::new(name), NqpAttrConv::of_op(op)));
        // The operands in source order, minus the literal: evaluating a
        // string literal has no effect to preserve.
        if self.emit_attr_operands(args).is_none() {
            return Some(None);
        }
        self.ops.push(if arity == 3 {
            TrOp::GetAttrC(site)
        } else {
            TrOp::BindAttrC(site)
        });
        if let Some(handle) = rebind {
            let Some(super::Binding { slot, kind }) = self.binding_of(&handle) else {
                self.note_decline(|| format!("storage-bind handle {handle} is not a local"));
                return Some(None);
            };
            if kind != TrKind::Obj || self.slot_is_readonly_param(slot, kind) {
                self.note_decline(|| format!("storage-bind handle {handle} cannot be rebound"));
                return Some(None);
            }
            // `$handle := nqp::getattr(OBJ, CLASS, NAME)`, which is also the
            // bind's value: the object and class operands are plain names
            // (the rebind target requires a variable object), so evaluating
            // them again has no effect to repeat.
            self.ops.push(TrOp::PopObj);
            if self.emit_attr_operands(&args[..3]).is_none() {
                return Some(None);
            }
            let read = Box::new((NqpAttrName::new(name), NqpAttrConv::Obj));
            self.ops.push(TrOp::GetAttrC(read));
            self.store(slot, kind);
            self.load(slot, kind);
        }
        self.nqp_sourced = true;
        self.nqp_int_result = crate::nqp_op_ids::nqp_op_returns_int(op);
        Some(Some(TrKind::Obj))
    }

    /// Push the attribute op's operands in source order, minus the literal
    /// name (index 2): evaluating a string literal has no effect to preserve.
    /// `None`: an operand declined.
    fn emit_attr_operands(&mut self, args: &[Expr]) -> Option<()> {
        for (i, a) in args.iter().enumerate() {
            if i == 2 {
                continue;
            }
            if i == 1
                && let Expr::BareWord(class) = a
                && self.plain_bareword(class)
            {
                self.ops
                    .push(TrOp::ClassOperand(Box::new(ClassOperandSite::new(
                        crate::symbol::Symbol::intern(class),
                    ))));
                continue;
            }
            let got = self.compile_nqp_operand(a)?;
            self.coerce(got, TrKind::Obj)?;
        }
        Some(())
    }

    /// Whether `name` in operand position compiles to a plain bareword `ClassOperand`
    /// (see the `BareWord` arm of `compile_expr`): not a no-paren `nqp::`
    /// term, a sigilless parameter or an inlined inner sub.
    fn plain_bareword(&self, name: &str) -> bool {
        !name.starts_with("nqp::")
            && self
                .binding_of(&super::params::sigilless_key(name))
                .is_none()
            && self
                .binding_of(&super::params::sigilless_local_key(name))
                .is_none()
            && !self.inline_subs.contains_key(name)
    }
}
