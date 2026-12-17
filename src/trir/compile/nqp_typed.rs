//! The typed lowering of the `nqp::` ops a type-dispatching encoder runs per
//! value (ADR-20992 Part A): `istype` against a bareword type, `isconcrete`,
//! `decont`, `atpos` with a native index and `push_s`. The run-time half is
//! `trir/exec_nqp_typed.rs`.

use super::TrirCompiler;
use crate::ast::Expr;
use crate::trir::{TrKind, TrOp};
use crate::value::LiteralValueExt;

impl TrirCompiler<'_> {
    /// `None` means "not one of these shapes" and nothing has been emitted;
    /// `Some(r)` is the compile's answer (`r == None` declines, as any operand
    /// may).
    pub(super) fn try_typed_encoder_op(
        &mut self,
        op: &str,
        args: &[Expr],
    ) -> Option<Option<TrKind>> {
        let r = match (op, args.len()) {
            ("isconcrete", 1) => (|| {
                self.compile_obj_operand(&args[0])?;
                self.ops.push(TrOp::IsConcreteO);
                Some(TrKind::Int)
            })(),
            ("decont", 1) => (|| {
                self.compile_obj_operand(&args[0])?;
                self.ops.push(TrOp::DecontO);
                Some(TrKind::Obj)
            })(),
            ("istype", 2) => (|| {
                self.compile_obj_operand(&args[0])?;
                let at = self.ops.len();
                self.compile_obj_operand(&args[1])?;
                // A type operand that is a lone type-object constant, or a
                // bareword `ClassOperand` term (still resolved per
                // execution), names the type that keys the site's answer
                // cache. Any other operand keeps the generic op.
                let named = match &self.ops[at..] {
                    [TrOp::ConstObj(idx)] => match self.constants[*idx as usize].view() {
                        crate::value::ValueView::Package(p) if !p.as_str().is_empty() => Some(p),
                        _ => None,
                    },
                    [TrOp::ClassOperand(site)] if !site.effect_only => Some(site.name),
                    _ => None,
                };
                Some(match named {
                    Some(name) => {
                        self.ops.push(TrOp::IsTypeO(Box::new(
                            crate::nqp_istype_site::NqpIsTypeSite::new(name),
                        )));
                        TrKind::Int
                    }
                    None => self.generic_two("istype")?,
                })
            })(),
            ("atpos", 2) => (|| {
                self.compile_obj_operand(&args[0])?;
                let ik = self.compile_nqp_operand(&args[1])?;
                if ik == TrKind::Int {
                    self.ops.push(TrOp::AtPosO);
                    return Some(TrKind::Obj);
                }
                // Only a native index is the typed shape; a boxed one keeps
                // the table's own coercion.
                self.coerce(ik, TrKind::Obj)?;
                self.generic_two("atpos")
            })(),
            ("push_s", 2) => (|| {
                self.compile_obj_operand(&args[0])?;
                // As the generic path compiles it: a literal is unboxed at the
                // call site, a native int is stringified.
                if let Expr::Literal(value) = &args[1]
                    && let Some(native) =
                        crate::runtime::nqp_ops_text::nqp_string_literal(&(value.to_value()))
                {
                    let idx = self.add_const(native);
                    self.ops.push(TrOp::ConstObj(idx));
                } else {
                    let got = self.compile_nqp_operand(&args[1])?;
                    let got = self.nqp_native_operand_kind_fix("push_s", 1, &args[1], got)?;
                    if got == TrKind::Int {
                        self.ops.push(TrOp::IntToStr);
                    } else {
                        self.coerce(got, TrKind::Obj)?;
                    }
                }
                self.ops.push(TrOp::PushSO);
                Some(TrKind::Obj)
            })(),
            _ => return None,
        };
        self.nqp_sourced = r.is_some();
        self.nqp_int_result = r.is_some() && matches!(op, "istype") && r == Some(TrKind::Obj);
        Some(r)
    }

    /// Compile an `nqp::` operand onto the boxed bank.
    fn compile_obj_operand(&mut self, e: &Expr) -> Option<()> {
        let got = self.compile_nqp_operand(e)?;
        self.coerce(got, TrKind::Obj)
    }

    /// The generic two-operand op `op`, its operands already compiled.
    fn generic_two(&mut self, op: &str) -> Option<TrKind> {
        let id = crate::runtime::nqp_op_ids::nqp_op_id(op)?;
        self.ops.push(TrOp::NqpOpGen { id, arity: 2 });
        Some(TrKind::Obj)
    }
}
