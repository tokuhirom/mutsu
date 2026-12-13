//! Operand-direct forms of the string ops a scanner runs per token
//! (`nqp::eqat`, `nqp::index`, `nqp::substr`, `nqp::findcclass`): when the
//! string operand is a plain, never-reassigned boxed slot (JSON::Fast's
//! `str $text`) and a needle is a string literal, the op reads them in place
//! instead of the generic stack form's `LoadObj`/`ConstObj`, each of which
//! clones a `Value` (an atomic refcount pair) only for the op to read through
//! it and drop it (#8673). The `OrdAtLocal` family is the precedent.

use super::TrirCompiler;
use crate::ast::Expr;
use crate::trir::{TrKind, TrOp};
use crate::value::ValueView;

impl TrirCompiler<'_> {
    /// The boxed slot a string operand reads, when it is a plain local that
    /// nothing in the body has reassigned so far.
    fn local_str_slot(&self, e: &Expr) -> Option<u16> {
        let Expr::Var(n) = e else { return None };
        let b = self.binding_of(n)?;
        (b.kind == TrKind::Obj && !self.obj_slot_written(b.slot)).then_some(b.slot)
    }

    /// The constant index of a string-literal needle.
    fn str_literal_const(&mut self, e: &Expr) -> Option<u32> {
        let Expr::Literal(v) = e else { return None };
        matches!(v.view(), ValueView::Str(_))
            .then(|| self.add_const(crate::value::Value::from(v.clone())))
    }

    /// Compile the int operands `args`, in order.
    fn compile_int_operands(&mut self, args: &[&Expr]) -> Option<()> {
        for a in args {
            let got = self.compile_nqp_operand(a)?;
            self.coerce(got, TrKind::Int)?;
        }
        Some(())
    }

    /// The operand-direct lowering of `nqp::op(args)`. `None`: the op or its
    /// operand shapes are not covered and the generic form applies;
    /// `Some(None)`: an operand declined, so the chunk does; `Some(Some(k))`:
    /// emitted, leaving a `k`.
    pub(super) fn try_local_str_op(&mut self, op: &str, args: &[Expr]) -> Option<Option<TrKind>> {
        // Shape first, before anything is emitted.
        let (slot, emit, ints, result): (u16, TrOp, Vec<&Expr>, TrKind) = match (op, args) {
            ("eqat" | "index", [text, needle, pos]) => {
                let slot = self.local_str_slot(text)?;
                let Expr::Literal(_) = needle else {
                    return None;
                };
                let needle = self.str_literal_const(needle)?;
                let emit = if op == "eqat" {
                    TrOp::EqAtLocalC { text: slot, needle }
                } else {
                    TrOp::IndexLocalC { text: slot, needle }
                };
                (slot, emit, vec![pos], TrKind::Int)
            }
            ("substr", [text, from, want]) => {
                let slot = self.local_str_slot(text)?;
                (slot, TrOp::SubstrLocal(slot), vec![from, want], TrKind::Obj)
            }
            ("findcclass" | "findnotcclass", [class, text, from, count]) => {
                let slot = self.local_str_slot(text)?;
                let emit = TrOp::FindCClassLocal {
                    want: op == "findcclass",
                    text: slot,
                };
                (slot, emit, vec![class, from, count], TrKind::Int)
            }
            _ => return None,
        };
        if self.compile_int_operands(&ints).is_none() {
            return Some(None);
        }
        // The direct form reads the slot at the op, the generic form before
        // the int operands ran: one that writes the slot would tell them
        // apart.
        if self.obj_slot_written(slot) {
            self.note_decline(|| "a direct string read whose operand writes its slot".to_string());
            return Some(None);
        }
        self.ops.push(emit);
        self.nqp_sourced = true;
        Some(Some(result))
    }
}
