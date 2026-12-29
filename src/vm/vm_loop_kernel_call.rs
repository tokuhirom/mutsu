//! Loop kernels: method calls on virtual objects, and methods that construct
//! one (ADR-22539 D1, D3).
//!
//! ADR-22416 inlines only the borrowed call shape (every operand a `GetLocal`
//! of an object slot). This module resolves the other calls a body makes on
//! a scalar-replaced object: `$p.shift(1)` (a plain `CallMethodMut` whose
//! arguments are on the stack) and `.len2` on the value `$p.shift(1)`
//! returned. The receiver is either a read of an E2 virtual slot or a
//! *virtual temporary*: the lanes of the object a constructing method's
//! inlined program would build, which only the next call consumes (D2).
//!
//! Each call is resolved at entry from its site IC's entry for the
//! receiver's class, under the same checks the borrowed call's resolution
//! asks (`obj_inline_for`), into a [`CallOp`] program over the receiver's
//! lanes and the arguments. A method kernel ending in `KOp::New` is admitted
//! when its construction is the method body's own direct construction now:
//! the body's `GetBareWord` memo answers the class, and the body's site memo
//! (`CtorKvSiteMemo`) is current, stores every argument as it is and runs no
//! user code (as `kernel_construct` requires). The ADR-22416 D5 guard the
//! entry records covers every resolution here.

use super::vm_accessor_lane::accessor_lane_slot_index;
use super::vm_method_kernel::KOp;
use super::vm_method_kernel_ctor::KernelCtor;
use super::vm_method_site_ic::MethodSiteIcAction;
use super::*;
use crate::opcode::kernel_slot::{CallOp, CallRecv, ObjCall, ObjVirt, TempShape};

/// The plain method call at `ip` (no modifier, no named arguments, no
/// argument sources): its name constant and arity.
// Cost: O(1).
pub(super) fn plain_call(code: &CompiledCode, ip: usize) -> Option<(u32, usize)> {
    match *code.ops.get(ip)? {
        OpCode::CallMethod {
            name_idx,
            arity,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
        }
        | OpCode::CallMethodMut {
            name_idx,
            arity,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
            named_spec_idx: None,
            ..
        } => Some((name_idx, arity as usize)),
        _ => None,
    }
}

/// The ip of the op that pushed the receiver of the plain call at
/// `call_ip`, found by walking back over straight-line ops whose stack
/// effect is known. `None` when another op comes first.
// Cost: O(n), n = ops between the receiver and the call.
pub(super) fn recv_producer(code: &CompiledCode, call_ip: usize, arity: usize) -> Option<usize> {
    // The receiver is the value `arity` below the top at the call.
    let mut depth = arity;
    let mut j = call_ip;
    loop {
        j = j.checked_sub(1)?;
        let (pops, pushes) = match code.ops[j] {
            OpCode::GetLocal(_) | OpCode::LoadConst(_) => (0, 1),
            OpCode::ContainerizePair => (1, 1),
            OpCode::Add
            | OpCode::Sub
            | OpCode::Mul
            | OpCode::Mod
            | OpCode::IntDiv
            | OpCode::NativeIntArithmetic { .. } => (2, 1),
            _ => match plain_call(code, j) {
                Some((_, a)) => (a + 1, 1),
                None => return None,
            },
        };
        if depth < pushes {
            return Some(j);
        }
        depth = depth - pushes + pops;
    }
}

impl Interpreter {
    /// The calls on virtual receivers among the region's object `sites`, in
    /// region order, resolved now (ADR-22539 D3). `None`: such a call that
    /// cannot be inlined, so the region declines.
    // Cost: O(s * k), s = sites, k = kernel ops; once per loop entry.
    pub(super) fn loop_obj_calls(
        &mut self,
        code: &CompiledCode,
        sites: &[u32],
        virts: &[ObjVirt],
        spec_epoch: u64,
    ) -> Option<Vec<ObjCall>> {
        let mut out: Vec<ObjCall> = Vec::new();
        for &ip in sites {
            let ip = ip as usize;
            if code.borrow_call_sites().starts_at(ip)
                || super::vm_loop_kernel_virt::ctor_site(code, ip).is_some()
                || super::vm_loop_kernel_nqp_attr::nqp_obj_site(code, ip).is_some()
                || super::vm_loop_kernel_nqp_write::nqp_bind_site_conv(code, ip).is_some()
                || super::vm_loop_kernel_nqp_virt::nqp_create_site(code, ip).is_some()
                || super::vm_loop_kernel_nqp_hash::nqp_hash_op(code, ip).is_some()
            {
                continue;
            }
            let call = self.loop_obj_call(code, ip, virts, &out, spec_epoch)?;
            out.push(call);
        }
        Some(out)
    }

    /// The call at `call_ip` on a virtual receiver, as its site IC answers
    /// it now.
    // Cost: O(k), k = kernel ops.
    fn loop_obj_call(
        &mut self,
        code: &CompiledCode,
        call_ip: usize,
        virts: &[ObjVirt],
        done: &[ObjCall],
        spec_epoch: u64,
    ) -> Option<ObjCall> {
        let (name_idx, arity) = plain_call(code, call_ip)?;
        let recv_ip = recv_producer(code, call_ip, arity)?;
        let (recv, shape) = match code.ops[recv_ip] {
            OpCode::GetLocal(s) => {
                let v = virts.iter().find(|v| v.slot == s)?;
                let shape = TempShape {
                    class: v.class,
                    layout: v.layout,
                    attrs: v.attrs.clone(),
                };
                (CallRecv::Slot(s), shape)
            }
            _ => {
                let t = done.iter().position(|c| c.call_ip as usize == recv_ip)?;
                (CallRecv::Temp(t as u32), done[t].temp.clone()?)
            }
        };
        let method = code.const_sym(name_idx);
        let method_generation = self.types.registry().method_generation;
        let key = super::vm_method_site_ic::site_key(code, call_ip);
        let entry = self
            .caches
            .method_site_ic
            .get(&(key.0, key.1, shape.class))?;
        if entry.class != shape.class
            || entry.method != method
            || entry.method_generation != method_generation
        {
            return None;
        }
        let (action, write_generation) = (entry.action.clone(), entry.write_generation);
        if !self.method_site_ic_gates_clear() {
            return None;
        }
        let (args, ops, temp) = match action {
            MethodSiteIcAction::Accessor(slot) => {
                if arity != 0 || self.types.method_wrapped_on(shape.class, method) {
                    return None;
                }
                let attr = self.call_accessor_attr(slot, &shape, method)?;
                (Vec::new(), vec![CallOp::SelfAttr(attr)], None)
            }
            MethodSiteIcAction::Plan { arg_keys, plan } => {
                if !self
                    .types
                    .method_site_ic_plan_current(shape.class, method, write_generation)
                {
                    return None;
                }
                let (kernel, body) =
                    crate::runtime::Interpreter::method_site_ic_kernel_of(arity, &arg_keys, &plan)?;
                if kernel.disabled.load(std::sync::atomic::Ordering::Relaxed)
                    || !super::vm_method_kernel_run::kernels_on()
                    || self.dispatch.compiled_bodies_miss_a_wrap()
                    || !self.slot_frame_entry_ok(&plan.slot_atomic_names)
                {
                    return None;
                }
                // Each argument an `Int` or a `Num`, as the site's entry is
                // keyed (`direct_arg_keyed`); the typing pass checks the
                // region passes exactly that.
                let args = arg_keys
                    .iter()
                    .map(|&k| {
                        if k == crate::sym!("Int") {
                            Some(false)
                        } else if k == crate::sym!("Num") {
                            Some(true)
                        } else {
                            None
                        }
                    })
                    .collect::<Option<Vec<bool>>>()?;
                let samples: Vec<Value> = args
                    .iter()
                    .map(|&num| if num { Value::num(0.5) } else { Value::int(1) })
                    .collect();
                if !self.lean_args_ok(&plan.def, plan.arg_types(), &samples) {
                    return None;
                }
                let kops = kernel.ops.clone();
                let ctors = &kernel.ctors;
                let mut ops = Vec::with_capacity(kops.len());
                let mut temp = None;
                for (n, kop) in kops.iter().enumerate() {
                    ops.push(match *kop {
                        KOp::Int(v) => CallOp::Int(v),
                        KOp::Num(f) => CallOp::Num(f),
                        KOp::Param(i) if usize::from(i) < arity => {
                            CallOp::Arg(u8::try_from(i).ok()?)
                        }
                        KOp::Attr(idx) => {
                            let (layout, slot) = body
                                .attr_sites
                                .cached(body.attr_site_words(), idx as usize)?;
                            let attr = u32::try_from(slot).ok()?;
                            if layout != shape.layout || !shape.attrs.contains(&attr) {
                                return None;
                            }
                            CallOp::SelfAttr(attr)
                        }
                        KOp::SelfMethod(name, _) => {
                            CallOp::SelfAttr(self.call_accessor_attr(None, &shape, name)?)
                        }
                        KOp::Add => CallOp::Add,
                        KOp::Sub => CallOp::Sub,
                        KOp::Mul => CallOp::Mul,
                        KOp::PowConst(k) => CallOp::Pow(u32::try_from(k).ok()?),
                        KOp::Sqrt => CallOp::Sqrt,
                        KOp::Negate => CallOp::Negate,
                        // Only as the last op (`vm_method_kernel_ctor`).
                        KOp::New(c, nargs) if n + 1 == kops.len() => {
                            let ctor = ctors.get(usize::from(c))?;
                            let t = self.call_ctor_shape(body, ctor, spec_epoch)?;
                            if t.attrs.len() != usize::from(nargs) {
                                return None;
                            }
                            temp = Some(t);
                            CallOp::New
                        }
                        _ => return None,
                    });
                }
                (args, ops, temp)
            }
            MethodSiteIcAction::Unplanned | MethodSiteIcAction::ProxyVar => return None,
        };
        Some(ObjCall {
            recv_ip: recv_ip as u32,
            call_ip: call_ip as u32,
            recv,
            args: args.into(),
            ops: ops.into(),
            temp,
        })
    }

    /// The receiver lane a generated accessor `method` reads: the site's
    /// remembered lane entry, or the accessor lane's for the receiver's
    /// layout. `None` when it is not one of the receiver's lanes.
    // Cost: O(1) hash probe.
    fn call_accessor_attr(
        &mut self,
        slot: Option<(u32, u32)>,
        shape: &TempShape,
        method: Symbol,
    ) -> Option<u32> {
        let (layout, entry) = match slot {
            Some(slot) => slot,
            None => {
                if self.caches.accessor_lane.is_empty() {
                    return None;
                }
                self.refresh_method_caches_for_generation();
                let entry = *self.caches.accessor_lane.get(&(shape.layout, method))?;
                (shape.layout, entry)
            }
        };
        let attr = u32::try_from(accessor_lane_slot_index(entry)).ok()?;
        (layout == shape.layout && shape.attrs.contains(&attr)).then_some(attr)
    }

    /// The virtual temporary the construction `ctor` of `body` builds, when
    /// the body's own direct construction answers it now (ADR-22539 D1).
    // Cost: O(a + m), a = arguments, m = method-table rows (the `DESTROY`
    // scan).
    fn call_ctor_shape(
        &mut self,
        body: &CompiledCode,
        ctor: &KernelCtor,
        spec_epoch: u64,
    ) -> Option<TempShape> {
        if self.caches.ctor_lane.is_empty()
            || self.accessor_ref().get()
            || self.types.registry_has_destroy_methods()
        {
            return None;
        }
        if !self.push_bare_word_memo_hit(body, ctor.name_idx) {
            return None;
        }
        let class = self.stack.pop()?.package_symbol()?;
        let memo = self.caches.native_ctor_plan_cache.kv_site_hit(
            super::vm_method_site_ic::site_key(body, ctor.call_ip as usize),
            class,
            &ctor.keys,
            self.types.registry_write_generation(),
            spec_epoch,
        )?;
        if !memo.lazy_ok {
            return None;
        }
        Some(TempShape {
            class,
            layout: memo.kernel.layout_id()?,
            attrs: memo.direct.clone()?,
        })
    }
}
