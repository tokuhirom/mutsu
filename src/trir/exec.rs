//! Tier 0 of ADR-0110 §3.4: the switch-dispatched execution of a
//! [`TrChunk`].
//!
//! Every operand kind here was proved by [`mutsu_compiler::trir_compile`], so an arm is a
//! handful of instructions: no `view_kind`, no `Symbol`, no `Env`, no
//! per-instruction line/stat/trace bookkeeping. That is the whole claim of
//! the ADR — mutsu already emits about the right NUMBER of operations and
//! pays ~211 ns for each one re-discovering what the compiler knew.
//!
//! The loop is a method on [`Interpreter`] rather than on a state struct
//! because a TRIR body may now call out (`CallGen`), and a call needs the
//! whole interpreter.

use super::frame::TrFrame;
use super::{TrChunk, TrOp};
use crate::core_ext::NqpAttrConvNqpAttrExt;
use crate::opcode::CompiledFns;
use crate::runtime::Interpreter;
use crate::runtime::nqp_native as nat;
use crate::value::{RuntimeError, Value};

/// What a TRIR chunk did.
pub(crate) enum TrOutcome {
    Value(Value),
    /// An operation met a value whose shape the compiler's proof did not
    /// cover — an `nqp::atpos_i` on something that is not a list, an
    /// `UnboxI` of a non-integer, a callee that has been replaced. The caller
    /// re-runs the routine on the untyped path, which raises whatever the
    /// program should see.
    ///
    /// This is NOT a fallback arm inside the instruction set: it is a bail,
    /// and the compiler only ever places a bail-capable op where re-running
    /// the routine from the beginning is equivalent to never having started
    /// it (see [`mutsu_compiler::trir_compile`]'s `effectful` tracking).
    Bail,
}

#[inline]
fn f(bits: i64) -> f64 {
    f64::from_bits(bits as u64)
}

#[inline]
fn b(v: f64) -> i64 {
    v.to_bits() as i64
}

impl Interpreter {
    /// Run `chunk` in `frame`, which the caller opened and will close.
    pub(crate) fn run_trir_chunk(
        &mut self,
        chunk: &TrChunk,
        frame: TrFrame,
        compiled_fns: &CompiledFns,
    ) -> Result<TrOutcome, RuntimeError> {
        // An inlined callee runs inside a routine that already noted this.
        crate::runtime::begin_replay::watch::note_routine_entry();
        if chunk.inline_regions.is_empty() {
            return self.run_trir_ops(chunk, frame, compiled_fns, 0);
        }
        self.run_trir_chunk_with_regions(chunk, frame, compiled_fns)
    }

    /// The empty array of a `my T @a` declaration.
    // Cost: O(1).
    #[inline(never)]
    fn trir_new_typed_array(&mut self, elem_type: &str) -> Value {
        let array = Value::real_array(Vec::new());
        let declared_type = crate::runtime::native_types::is_native_array_element_type(elem_type)
            .then(|| format!("array[{elem_type}]"));
        self.tag_container_metadata(
            array,
            crate::runtime::ContainerTypeInfo {
                value_type: elem_type.to_string(),
                key_type: None,
                declared_type,
            },
        )
    }

    /// The value of the dynamic variable `name`.
    // Cost: O(d), d = dynamic scopes searched.
    #[inline(never)]
    fn trir_load_dynamic(&mut self, name: &Value) -> Value {
        let name = name.to_string_value();
        let found = self
            .env()
            .get(&name)
            .cloned()
            .or_else(|| self.lexicals.get_process_dynamic(&name));
        // Declared nowhere in the dynamic scope: the same lazy
        // X::Dynamic::NotFound Failure the VM's `GetGlobal` read
        // yields, not Nil.
        match found {
            Some(v) => v,
            None if !crate::runtime::utils::is_builtin_dynamic_var(&name) => self
                .fail_error_to_failure_value(&crate::runtime::utils::dynamic_not_found_error(
                    &format!("${name}"),
                )),
            None => Value::NIL,
        }
    }

    /// The op loop of [`Self::run_trir_chunk`], from `start`.
    ///
    /// Only short arms belong here. An arm that calls into the interpreter
    /// goes behind an `#[inline(never)]` function: the profile-guided build
    /// otherwise inlines whatever its thresholds allow that day, and every op
    /// then pays for the registers it takes (#24457).
    // Cost: O(1) dispatch per op executed.
    pub(super) fn run_trir_ops(
        &mut self,
        chunk: &TrChunk,
        frame: TrFrame,
        compiled_fns: &CompiledFns,
        start: usize,
    ) -> Result<TrOutcome, RuntimeError> {
        let nbase = frame.nbase as usize;
        let obase = frame.obase as usize;
        let cbase = frame.outer_base as usize;
        let ops = &chunk.ops;
        let mut ip = start;
        loop {
            match &ops[ip] {
                TrOp::ConstI(v) => self.trir.ns.push(*v),
                TrOp::LoadI(n) => {
                    let v = self.trir.nl[nbase + *n as usize];
                    self.trir.ns.push(v);
                }
                TrOp::StoreI(n) => {
                    let v = self.ipop();
                    self.trir.nl[nbase + *n as usize] = v;
                }
                TrOp::IncI(n) => {
                    let s = nbase + *n as usize;
                    let v = nat::add_i(self.trir.nl[s], 1);
                    self.trir.nl[s] = v;
                    self.trir.ns.push(v);
                }
                TrOp::DecI(n) => {
                    let s = nbase + *n as usize;
                    let v = nat::sub_i(self.trir.nl[s], 1);
                    self.trir.nl[s] = v;
                    self.trir.ns.push(v);
                }
                TrOp::IncIVoid(n) => {
                    let s = nbase + *n as usize;
                    self.trir.nl[s] = nat::add_i(self.trir.nl[s], 1);
                }
                TrOp::DecIVoid(n) => {
                    let s = nbase + *n as usize;
                    self.trir.nl[s] = nat::sub_i(self.trir.nl[s], 1);
                }

                // ---- `is rw` native parameters, through their reference ----
                TrOp::GetRefI(n) => {
                    let r = self.trir.nl[nbase + *n as usize] as usize;
                    let v = self.trir.nl[r];
                    self.trir.ns.push(v);
                }
                TrOp::SetRefI(n) => {
                    let v = self.ipop();
                    let r = self.trir.nl[nbase + *n as usize] as usize;
                    self.trir.nl[r] = v;
                }
                TrOp::IncRefI(n) => {
                    let r = self.trir.nl[nbase + *n as usize] as usize;
                    let v = nat::add_i(self.trir.nl[r], 1);
                    self.trir.nl[r] = v;
                    self.trir.ns.push(v);
                }
                TrOp::IncRefIVoid(n) => {
                    let r = self.trir.nl[nbase + *n as usize] as usize;
                    self.trir.nl[r] = nat::add_i(self.trir.nl[r], 1);
                }
                TrOp::DecRefI(n) => {
                    let r = self.trir.nl[nbase + *n as usize] as usize;
                    let v = nat::sub_i(self.trir.nl[r], 1);
                    self.trir.nl[r] = v;
                    self.trir.ns.push(v);
                }
                TrOp::DecRefIVoid(n) => {
                    let r = self.trir.nl[nbase + *n as usize] as usize;
                    self.trir.nl[r] = nat::sub_i(self.trir.nl[r], 1);
                }

                // ---- arithmetic: native `int` semantics, the one body each op
                // has (`runtime::nqp_native`, shared with the `nqp::` tables) ----
                TrOp::AddI => self.bin_i(nat::add_i),
                TrOp::SubI => self.bin_i(nat::sub_i),
                TrOp::MulI => self.bin_i(nat::mul_i),
                TrOp::DivI => {
                    let r = self.ipop();
                    let l = self.ipop();
                    // A zero divisor raises the same error `runtime/nqp_ops.rs`
                    // does, rather than a bail: a bail re-runs the routine,
                    // and by this point the body may already have written
                    // through an `is rw` reference.
                    let q = nat::div_i(l, r)
                        .ok_or_else(|| RuntimeError::new("nqp::div_i: division by zero"))?;
                    self.trir.ns.push(q);
                }
                TrOp::ModI => {
                    let r = self.ipop();
                    let l = self.ipop();
                    // `nqp::mod_i` follows the dividend's sign; Raku's own `%`
                    // does not, which is why only the `nqp::` spelling reaches
                    // here (`compile/binary.rs`).
                    let m = nat::mod_i(l, r)
                        .ok_or_else(|| RuntimeError::new("nqp::mod_i: division by zero"))?;
                    self.trir.ns.push(m);
                }
                TrOp::NegI => {
                    let v = self.ipop();
                    self.trir.ns.push(nat::neg_i(v));
                }
                TrOp::BitAndI => self.bin_i(|a, b| a & b),
                TrOp::BitOrI => self.bin_i(|a, b| a | b),
                TrOp::BitXorI => self.bin_i(|a, b| a ^ b),
                TrOp::ShlI => self.bin_i(nat::shl_i),
                TrOp::ShrI => self.bin_i(nat::shr_i),
                TrOp::EqI => self.cmp_i(|a, b| a == b),
                TrOp::NeI => self.cmp_i(|a, b| a != b),
                TrOp::LtI => self.cmp_i(|a, b| a < b),
                TrOp::LeI => self.cmp_i(|a, b| a <= b),
                TrOp::GtI => self.cmp_i(|a, b| a > b),
                TrOp::GeI => self.cmp_i(|a, b| a >= b),
                TrOp::NotI => {
                    let v = self.ipop();
                    self.trir.ns.push((v == 0) as i64);
                }
                TrOp::AddN => self.bin_n(|a, b| a + b),
                TrOp::SubN => self.bin_n(|a, b| a - b),
                TrOp::MulN => self.bin_n(|a, b| a * b),
                TrOp::DivN => self.bin_n(|a, b| a / b),
                TrOp::EqN => self.cmp_n(|a, b| a == b),
                TrOp::LtN => self.cmp_n(|a, b| a < b),
                TrOp::LeN => self.cmp_n(|a, b| a <= b),
                TrOp::GtN => self.cmp_n(|a, b| a > b),
                TrOp::GeN => self.cmp_n(|a, b| a >= b),
                TrOp::IntToNum => {
                    let v = self.ipop();
                    self.trir.ns.push(b(v as f64));
                }
                TrOp::NumToInt => {
                    let v = f(self.ipop());
                    self.trir.ns.push(v as i64);
                }
                TrOp::IntToStr => {
                    let v = self.ipop();
                    self.trir
                        .os
                        .push(Value::str(Value::int(v).to_string_value()));
                }

                // ---- control flow ----
                TrOp::Jump(t) => {
                    ip = *t as usize;
                    continue;
                }
                TrOp::JumpBackCounted(t) => {
                    chunk.loop_heat.iterate();
                    ip = *t as usize;
                    continue;
                }
                TrOp::JumpIfFalseI(t) => {
                    if self.ipop() == 0 {
                        ip = *t as usize;
                        continue;
                    }
                }
                TrOp::JumpIfTrueI(t) => {
                    if self.ipop() != 0 {
                        ip = *t as usize;
                        continue;
                    }
                }
                TrOp::JumpIfFalseKeepI(t) => {
                    if self.trir.ns.last().copied().unwrap_or(0) == 0 {
                        ip = *t as usize;
                        continue;
                    }
                }
                TrOp::JumpIfTrueKeepI(t) => {
                    if self.trir.ns.last().copied().unwrap_or(0) != 0 {
                        ip = *t as usize;
                        continue;
                    }
                }
                // ---- fused compare-and-branch (`peephole.rs`) ----
                TrOp::JumpCmp { cmp, on, target } => {
                    let r = self.ipop();
                    let l = self.ipop();
                    if cmp.eval(l, r) == *on {
                        ip = *target as usize;
                        continue;
                    }
                }
                TrOp::JumpCmpC { cmp, on, c, target } => {
                    let l = self.ipop();
                    if cmp.eval(l, *c as i64) == *on {
                        ip = *target as usize;
                        continue;
                    }
                }
                TrOp::JumpCmpLC {
                    cmp,
                    on,
                    slot,
                    c,
                    target,
                } => {
                    let l = self.trir.nl[nbase + *slot as usize];
                    if cmp.eval(l, *c as i64) == *on {
                        ip = *target as usize;
                        continue;
                    }
                }

                // ---- boxed bank ----
                TrOp::ConstObj(i) => {
                    let v = chunk.constants[*i as usize].clone();
                    self.trir.os.push(v);
                }
                TrOp::LoadObj(n) => {
                    let v = self.trir.ol[obase + *n as usize].clone();
                    self.trir.os.push(v);
                }
                TrOp::StoreObj(n) => {
                    let v = self.opop();
                    self.trir.ol[obase + *n as usize] = v;
                }
                TrOp::ItemizeObj => {
                    let v = self.opop();
                    self.trir.os.push(Self::assigned_scalar_value(v));
                }
                TrOp::BoxI => {
                    let v = self.ipop();
                    self.trir.os.push(Value::int(v));
                }
                TrOp::BoxB => {
                    let v = self.ipop();
                    self.trir.os.push(Value::truth(v != 0));
                }
                TrOp::BoxN => {
                    let v = f(self.ipop());
                    self.trir.os.push(Value::num(v));
                }
                // Cost: O(1).
                TrOp::ReadonlyParamCell => {
                    // The parameter's slot holds the bare argument; its
                    // Scalar holds it as one item.
                    let v = Self::itemize_scalar_store_value(self.opop());
                    self.trir
                        .os
                        .push(crate::runtime::Interpreter::readonly_param_cell(v));
                }
                TrOp::WrapI { bits, signed } => {
                    let v = self.ipop();
                    self.trir
                        .ns
                        .push(super::exec_str::wrap_sized(v, *bits, *signed));
                }
                TrOp::NarrowStoreI(i) => {
                    let v = self.opop();
                    let n = match v.as_int() {
                        Some(n) => n,
                        None => {
                            // A failed narrowing raises an error: observe.
                            self.trir_observe();
                            let tn = chunk.constants[*i as usize].to_string_value();
                            self.trir_narrow_store(&tn, v)?
                        }
                    };
                    self.trir.ns.push(n);
                }
                TrOp::UnboxI => {
                    // `nqp`'s own `iarg` coercion. The compiler only emits
                    // this for a value an `nqp::` op produced, where these
                    // ARE the semantics; it refuses to narrow an arbitrary
                    // boxed expression into a native slot, which the general
                    // binder would reject rather than coerce.
                    let v = self.opop();
                    let i = v.as_int().unwrap_or_else(|| crate::runtime::to_int(&v));
                    self.trir.ns.push(i);
                }
                TrOp::PopObj => {
                    self.trir.os.pop();
                }
                TrOp::PopI => {
                    self.ipop();
                }
                TrOp::LoadOuter(n) => {
                    let abs = cbase + *n as usize;
                    self.trir.ensure_outer(abs);
                    let v = self.trir.outer(abs).clone();
                    self.trir.os.push(v);
                }
                TrOp::StoreOuter(n) => {
                    let v = self.opop();
                    self.trir_store_outer(chunk, frame, *n, v)?;
                }

                // ---- operand-direct string and list reads ----
                TrOp::OrdAtLocal(n) => {
                    let pos = self.ipop();
                    // Read in place: the operand is not consumed, so cloning
                    // it (a refcount pair) bought nothing.
                    let t = &mut self.trir;
                    let cp = crate::trir::exec_str::trir_ord_at_memo(
                        &mut t.str_memo,
                        &t.ol[obase + *n as usize],
                        pos,
                    );
                    self.trir.ns.push(cp);
                }
                TrOp::OrdAtLocalSlot { text, pos } => {
                    let pos = self.trir.nl[nbase + *pos as usize];
                    let t = &mut self.trir;
                    let cp = crate::trir::exec_str::trir_ord_at_memo(
                        &mut t.str_memo,
                        &t.ol[obase + *text as usize],
                        pos,
                    );
                    self.trir.ns.push(cp);
                }
                TrOp::OrdAtLocalRef { text, pos_ref } => {
                    let r = self.trir.nl[nbase + *pos_ref as usize] as usize;
                    let pos = self.trir.nl[r];
                    let t = &mut self.trir;
                    let cp = crate::trir::exec_str::trir_ord_at_memo(
                        &mut t.str_memo,
                        &t.ol[obase + *text as usize],
                        pos,
                    );
                    self.trir.ns.push(cp);
                }
                TrOp::AddLocalIC { slot, c } => {
                    let v = nat::add_i(self.trir.nl[nbase + *slot as usize], *c as i64);
                    self.trir.ns.push(v);
                }
                TrOp::AddLocalICVoid { slot, c } => {
                    let s = nbase + *slot as usize;
                    self.trir.nl[s] = nat::add_i(self.trir.nl[s], *c as i64);
                }
                TrOp::AddRefIC { pos_ref, c } => {
                    let r = self.trir.nl[nbase + *pos_ref as usize] as usize;
                    let v = nat::add_i(self.trir.nl[r], *c as i64);
                    self.trir.ns.push(v);
                }
                TrOp::AddRefICVoid { pos_ref, c } => {
                    let r = self.trir.nl[nbase + *pos_ref as usize] as usize;
                    self.trir.nl[r] = nat::add_i(self.trir.nl[r], *c as i64);
                }
                TrOp::JumpAtPosIOuter { outer, on, target } => {
                    let idx = self.ipop();
                    let abs = cbase + *outer as usize;
                    self.trir.ensure_outer(abs);
                    let v = crate::trir::exec_str::trir_atpos_i(self.trir.outer(abs), idx)?;
                    if (v != 0) == *on {
                        ip = *target as usize;
                        continue;
                    }
                }
                TrOp::JumpCmpOrdAtRefC {
                    text,
                    pos_ref,
                    cmp,
                    on,
                    c,
                    target,
                } => {
                    let r = self.trir.nl[nbase + *pos_ref as usize] as usize;
                    let pos = self.trir.nl[r];
                    let t = &mut self.trir;
                    let cp = crate::trir::exec_str::trir_ord_at_memo(
                        &mut t.str_memo,
                        &t.ol[obase + *text as usize],
                        pos,
                    );
                    if cmp.eval(cp, *c as i64) == *on {
                        ip = *target as usize;
                        continue;
                    }
                }
                TrOp::JumpCmpOrdAtSlotC {
                    text,
                    pos,
                    cmp,
                    on,
                    c,
                    target,
                } => {
                    let pos = self.trir.nl[nbase + *pos as usize];
                    let t = &mut self.trir;
                    let cp = crate::trir::exec_str::trir_ord_at_memo(
                        &mut t.str_memo,
                        &t.ol[obase + *text as usize],
                        pos,
                    );
                    if cmp.eval(cp, *c as i64) == *on {
                        ip = *target as usize;
                        continue;
                    }
                }
                TrOp::CopyObjLocal { from, to } => {
                    let v = self.trir.ol[obase + *from as usize].clone();
                    self.trir.ol[obase + *to as usize] = v;
                }
                TrOp::UnboxILocal(n) => {
                    // `UnboxI`'s coercion, on the slot in place.
                    let v = &self.trir.ol[obase + *n as usize];
                    let i = v.as_int().unwrap_or_else(|| crate::runtime::to_int(v));
                    self.trir.ns.push(i);
                }
                TrOp::OrdAtOuter(n) => {
                    let pos = self.ipop();
                    let abs = cbase + *n as usize;
                    self.trir.ensure_outer(abs);
                    // Read in place: the operand is not consumed, so cloning
                    // it (a refcount pair) bought nothing.
                    let t = &mut self.trir;
                    let cp = crate::trir::exec_str::trir_ord_at_memo(
                        &mut t.str_memo,
                        t.outers[abs].as_ref().unwrap_or(&crate::value::NIL_VALUE),
                        pos,
                    );
                    self.trir.ns.push(cp);
                }
                TrOp::AtPosILocal(n) => {
                    let idx = self.ipop();
                    let v = crate::trir::exec_str::trir_atpos_i(
                        &self.trir.ol[obase + *n as usize],
                        idx,
                    )?;
                    self.trir.ns.push(v);
                }
                TrOp::AtPosIOuter(n) => {
                    let idx = self.ipop();
                    let abs = cbase + *n as usize;
                    self.trir.ensure_outer(abs);
                    let v = crate::trir::exec_str::trir_atpos_i(self.trir.outer(abs), idx)?;
                    self.trir.ns.push(v);
                }
                TrOp::CharsLocal(n) => {
                    let len =
                        crate::trir::exec_str::trir_chars_len(&self.trir.ol[obase + *n as usize]);
                    self.trir.ns.push(len);
                }
                TrOp::OrdAt => {
                    let pos = self.ipop();
                    let s = self.opop();
                    let cp = crate::trir::exec_str::trir_ord_at(&s, pos);
                    self.trir.ns.push(cp);
                }
                TrOp::AtPosI => {
                    let idx = self.ipop();
                    let v = self.opop();
                    let e = crate::trir::exec_str::trir_atpos_i(&v, idx)?;
                    self.trir.ns.push(e);
                }
                TrOp::DupObj => {
                    let v = self.trir.os.last().cloned().unwrap_or(Value::NIL);
                    self.trir.os.push(v);
                }
                // ADR-20992 B.6: the VM's own `MakeLambda`, over the chunk's
                // self-contained template.
                TrOp::MakeClosure(i) => {
                    let template = &chunk.closures[*i as usize];
                    self.exec_make_lambda_op(
                        &template.code,
                        0,
                        Some(0),
                        template.is_whatever_code,
                    )?;
                    let v = self.stack.pop().unwrap_or(Value::NIL);
                    self.trir.os.push(v);
                }
                TrOp::ZenSlice => {
                    let v = self.opop();
                    self.trir.os.push(Self::zen_slice_value(v));
                }
                TrOp::SameObject => {
                    let r = self.opop();
                    let l = self.opop();
                    self.trir
                        .os
                        .push(Value::truth(crate::value::identity::values_same_object(
                            &l, &r,
                        )));
                }
                TrOp::NewHash => self
                    .trir
                    .os
                    .push(Value::hash(crate::value::ValueMap::default())),
                TrOp::NewArray => self.trir.os.push(Value::real_array(Vec::new())),
                TrOp::NewTypedArray(elem_type) => {
                    let array = self.trir_new_typed_array(elem_type);
                    self.trir.os.push(array);
                }
                TrOp::MakeListN(n) => {
                    let base = self.trir.os.len().saturating_sub(*n as usize);
                    let items: Vec<Value> = self.trir.os.drain(base..).collect();
                    // `Value::array` IS the `List` kind (see its definition);
                    // `real_array` is the `Array` kind `my @a` declares.
                    self.trir.os.push(Value::array(items));
                }
                TrOp::CharsS => {
                    let v = self.opop();
                    let n = crate::trir::exec_str::trir_chars_len(&v);
                    self.trir.ns.push(n);
                }
                TrOp::SubstrS => {
                    let want = self.ipop();
                    let from = self.ipop();
                    let src = self.opop();
                    let v = self.trir_substr(&src, from, want)?;
                    self.trir.os.push(v);
                }
                TrOp::FindCClassS { want } => self.trir_find_cclass(*want),
                op @ (TrOp::EqAtLocalC { .. }
                | TrOp::IndexLocalC { .. }
                | TrOp::SubstrLocal(_)
                | TrOp::FindCClassLocal { .. }) => {
                    self.trir_local_str_op(op, obase, &chunk.constants)?;
                }
                TrOp::IsCClassS => self.trir_iscclass(),
                TrOp::IndexS
                | TrOp::StrToCodesS
                | TrOp::StrFromCodesS
                | TrOp::P6ScalarWithValueS => self.trir_str_value_op(&ops[ip])?,
                TrOp::CreateO => self.trir_create()?,
                TrOp::EqAtS => {
                    let pos = self.ipop();
                    let needle = self.opop();
                    let haystack = self.opop();
                    let yes = self.trir_eqat(&haystack, &needle, pos);
                    self.trir.ns.push(yes);
                }

                TrOp::LoadDynamic(i) => {
                    let v = self.trir_load_dynamic(&chunk.constants[*i as usize]);
                    self.trir.os.push(v);
                }
                TrOp::ElemsO
                | TrOp::ShiftIO
                | TrOp::PushIO
                | TrOp::ElemsLocal(_)
                | TrOp::ShiftILocal(_)
                | TrOp::PushILocal(_)
                | TrOp::PushILocalVoid(_) => self.trir_list_op(&ops[ip], obase)?,
                // The two ops of a codepoint-copying loop (JSON::Fast's
                // `unjsonify-string` runs one of each per character) get arms
                // of their own: routed through `trir_list_op` they paid a
                // second jump-table dispatch on the op they had just matched.
                TrOp::ShiftIStoreLocal {
                    list,
                    slot,
                    bits,
                    signed,
                } => {
                    let v = self.trir_shift_int_local(obase + *list as usize)?;
                    self.trir.nl[nbase + *slot as usize] =
                        super::exec_str::wrap_sized(v, *bits, *signed);
                }
                // Cost: as `trir_loop_op` states (linear in the codepoints).
                TrOp::ShiftCopyRun { .. }
                | TrOp::ScanAtPosIRef { .. }
                | TrOp::IndexScanRun { .. } => {
                    ip = self.trir_loop_op(ops, &chunk.copy_masks, ip, nbase, obase, cbase)?;
                    continue;
                }
                TrOp::PushISlotLocalVoid { list, slot } => {
                    let i = self.trir.nl[nbase + *slot as usize];
                    self.trir_push_int_local(obase + *list as usize, i)?;
                }
                TrOp::JumpIfNonEmptyLocal { slot, target } => {
                    if self.trir_local_elems(obase + *slot as usize)? != 0 {
                        ip = *target as usize;
                        continue;
                    }
                }
                TrOp::JumpIfEmptyLocal { slot, target } => {
                    if self.trir_local_elems(obase + *slot as usize)? == 0 {
                        ip = *target as usize;
                        continue;
                    }
                }
                TrOp::GetAttrC(site) => {
                    let _class = self.opop();
                    let obj = self.opop();
                    let (name, conv) = **site;
                    let code_do = if name.code_do {
                        // A `Code`'s `$!do` read can run code: an observer.
                        self.trir_observe();
                        self.nqp_code_do_attr(&obj, name.name.as_str(), None)
                    } else {
                        None
                    };
                    let v = match code_do {
                        Some(body) => conv.read(Some(body?)),
                        None => conv.read(crate::runtime::nqp_attr::nqp_getattr_named(&obj, name)),
                    };
                    self.trir.os.push(v);
                }
                TrOp::BindAttrC(site) => {
                    let (name, conv) = **site;
                    let val = conv.bind(self.opop());
                    let _class = self.opop();
                    let obj = self.opop();
                    let code_do = if name.code_do {
                        self.trir_observe();
                        self.nqp_code_do_attr(&obj, name.name.as_str(), Some(&val))
                    } else {
                        None
                    };
                    match code_do {
                        Some(done) => {
                            done?;
                        }
                        None => crate::runtime::nqp_attr::nqp_bindattr_named(
                            conv.bind_op(),
                            &obj,
                            name,
                            val.clone(),
                        )?,
                    }
                    self.trir.os.push(val);
                }
                // Cost: O(a) plus the op's own cost, a = operands.
                TrOp::NqpOpGen { id, arity } => self.trir_nqp_generic(*id, *arity as usize)?,
                // ADR-20992 Part A: the typed forms of the encoder's ops.
                // Cost: O(1) for the operands each form serves; otherwise the
                // generic op's cost (`trir_nqp_typed_op`).
                TrOp::IsTypeO(_)
                | TrOp::IsConcreteO
                | TrOp::DecontO
                | TrOp::AtPosO
                | TrOp::PushSO => self.trir_nqp_typed_op(&ops[ip])?,

                // ---- calls ----
                // A call between TRIR bodies observes nothing: the callee's
                // routine-stack entry is deferred (ADR-8673 D1).
                TrOp::CallTr(site) => {
                    match self.exec_trir_inner_call(chunk, *site, frame, compiled_fns)? {
                        Some(()) => {}
                        None => return Ok(TrOutcome::Bail),
                    }
                    // A callee may have written a free variable this frame
                    // holds a copy of; re-reading the bindings is the sound
                    // alternative to proving it did not (`outers.rs`). One
                    // cell read per CALL, where the untyped path pays a
                    // by-name lookup per ACCESS.
                    if !self.trir_reseed_outers(chunk, frame) {
                        return Ok(TrOutcome::Bail);
                    }
                }

                // A linked site observes nothing; the generic dispatch pushes
                // the deferred routine-stack entries itself.
                TrOp::CallGen(site) => {
                    if self
                        .exec_trir_generic_call(chunk, *site, frame, compiled_fns)?
                        .is_none()
                    {
                        return Ok(TrOutcome::Bail);
                    }
                    if !self.trir_reseed_outers(chunk, frame) {
                        return Ok(TrOutcome::Bail);
                    }
                }

                // ---- inlined callees (ADR-8673 D2, `inline_exec.rs`) ----
                // Not observers: they move the deferred routine-stack entry,
                // they never read the stack.
                op @ (TrOp::InlineEnter { .. }
                | TrOp::InlineReturn { .. }
                | TrOp::InlineReseed(_)) => {
                    match self.exec_trir_inline_op(chunk, op, frame, compiled_fns)? {
                        None => return Ok(TrOutcome::Bail),
                        Some(Some(join)) => {
                            ip = join;
                            continue;
                        }
                        Some(None) => {}
                    }
                }

                // ---- `for` (ADR-20992 B.2, `exec_for.rs`) ----
                // Not observers on an in-place source; a source iterated
                // through its `.iterator` pushes the deferred entries itself.
                TrOp::ForInit {
                    iter,
                    pos,
                    via_list,
                } => {
                    if self
                        .exec_trir_for_init(chunk, frame, (*iter, *pos, *via_list))?
                        .is_none()
                    {
                        return Ok(TrOutcome::Bail);
                    }
                }
                TrOp::ForNext {
                    iter,
                    pos,
                    topic,
                    alias,
                    exit,
                } => match self.exec_trir_for_next(chunk, frame, (*iter, *pos, *topic, *alias))? {
                    Some(true) => {}
                    Some(false) => {
                        ip = *exit as usize;
                        continue;
                    }
                    None => return Ok(TrOutcome::Bail),
                },

                // ---- exits ----
                TrOp::ReturnI => {
                    let v = self.ipop();
                    return Ok(TrOutcome::Value(Value::int(v)));
                }
                TrOp::ReturnN => {
                    let v = f(self.ipop());
                    return Ok(TrOutcome::Value(Value::num(v)));
                }
                TrOp::ReturnObj => return Ok(TrOutcome::Value(self.opop())),
                TrOp::ReturnNil => return Ok(TrOutcome::Value(Value::NIL)),

                // `$s.Numeric`: a pure method of a plain scalar looks at no
                // routine, so the deferred entries stay deferred.
                TrOp::MethodGen(site) if self.trir_scalar_method(chunk, *site) => {}

                // ---- every op that can observe the routine stack ----
                // Anything not listed above. Its deferred routine-stack
                // entries are pushed first (ADR-8673 D1), so an op added
                // later is an observer until it is listed as pure.
                op => {
                    self.trir_observe();
                    match self.exec_trir_observing_op(chunk, op, frame, compiled_fns)? {
                        Some(()) => {}
                        None => return Ok(TrOutcome::Bail),
                    }
                }
            }
            ip += 1;
        }
    }
}
