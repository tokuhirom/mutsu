//! String method kernels: the `vm_method_kernel` idea for a slot-frame body
//! that builds a string (#19293).
//!
//! `method describe() { $.name ~ " has " ~ $.legs ~ " legs" }` and
//! `method bark() { "Woof!" }` are as closed as the arithmetic kernels'
//! bodies: constants, the receiver's or a parameter's generated accessors,
//! scalar attributes, parameters, and `~`. Through the slot frame each call
//! cost ~5k instructions of frame around a few hundred of joins.
//!
//! The op list is closed and every op is pure, exactly as in the numeric
//! kernel, and a kernel that cannot finish bails before anything is changed,
//! so the caller runs the call on the slot frame from the same state (see
//! `vm_method_kernel`'s module doc for what the frame would observe and why
//! the entry checks pin it). What this file adds:
//!
//! - a value is a [`Value`], and every value a kernel reads must be *plain*:
//!   a `Str`, an `Int` or a `Num` (through the one container a scalar
//!   attribute holds). Anything else bails: a type object or `Nil` (whose
//!   `~` warns), a Junction (which autothreads), an object with a `.Str` of
//!   its own, a Blob;
//! - `~` is infix `~`'s own plain-operand path (`infix_concat`): with plain
//!   operands, no user `infix:<~>` (the entry checks refuse any user infix)
//!   and no user `^find_method` (checked per run), its answer is
//!   `str_prim::concat`, which this calls;
//! - a body that only returns a constant is a kernel too: the frame is all
//!   the call would cost.

use super::vm_method_kernel::MethodKernel;
use super::*;
use crate::vm::vm_method_frame_plan::LocalInit;
use std::sync::atomic::Ordering::Relaxed;

/// The deepest value stack a string kernel may need.
const STR_KERNEL_STACK: usize = 8;

/// One string-kernel op over the value stack.
#[derive(Debug, Clone)]
pub(crate) enum SOp {
    /// A plain constant (`Str`, `Int` or `Num`).
    Const(Value),
    /// The positional argument at this index (the invocant not counted).
    Param(u16),
    /// The receiver's scalar attribute behind local slot `idx` of the body.
    Attr(u32),
    /// The generated accessor `name` of the positional argument at this
    /// index; the last field indexes the kernel's accessor-slot memo.
    ParamAccessor(u16, Symbol, u16),
    /// The generated accessor `name` of the receiver (`$.x`, `self.x`).
    SelfAccessor(Symbol, u16),
    /// Infix `~` of the two values on top.
    Concat,
}

/// Whether `v` is a value infix `~` stringifies with no dispatch: a `Str`,
/// an `Int` or a `Num`.
// Cost: O(1).
fn plain(v: &Value) -> bool {
    v.is_str_value() || matches!(v.view(), ValueView::Int(_) | ValueView::Num(_))
}

/// `v` read through the one container a scalar attribute holds, when the
/// result is plain.
// Cost: O(1).
fn plain_value(v: &Value) -> Option<Value> {
    if plain(v) {
        return Some(v.clone());
    }
    match v.view() {
        ValueView::ContainerRef(cell) => {
            let inner = cell.load();
            plain(&inner).then_some(inner)
        }
        _ => None,
    }
}

/// The string-kernel ops for `body` (a slot-frame body whose frame plan is
/// `def`'s compiled as `cc`) and the number of accessor ops among them, or
/// `None` when an op is outside the list or the body is not one string
/// expression.
// Cost: O(n), n = ops, once per plan.
pub(super) fn compile_str_ops(
    def: &crate::runtime::MethodDef,
    cc: &CompiledCode,
    body: &CompiledCode,
    owner: Symbol,
    max_ops: usize,
) -> Option<(Box<[SOp]>, u16)> {
    if body.ops.is_empty() || body.ops.len() > max_ops {
        return None;
    }
    let plan = def.frame_plan(owner, cc);
    let inv_offset = usize::from(def.param_defs.iter().any(|pd| pd.is_invocant));
    let mut ops: Vec<SOp> = Vec::with_capacity(body.ops.len());
    let mut depth: usize = 0;
    let mut max_depth: usize = 0;
    let mut accessors: u16 = 0;
    let n = body.ops.len();
    let mut i = 0usize;
    while i < n {
        let op = &body.ops[i];
        let accessor_next = match body.ops.get(i + 1) {
            Some(OpCode::CallMethod {
                name_idx,
                arity: 0,
                modifier_idx: None,
                quoted: false,
                arg_sources_idx: None,
            }) => Some(body.const_sym(*name_idx)),
            _ => None,
        };
        let k = match op {
            OpCode::LoadConst(idx) => {
                let v = body.constants.get(*idx as usize)?;
                if !plain(v) {
                    return None;
                }
                SOp::Const(v.clone())
            }
            OpCode::GetLocal(idx) => match (plan.locals.get(*idx as usize)?, accessor_next) {
                (LocalInit::Param(p), next) => {
                    let arg = u16::try_from((*p as usize).checked_sub(inv_offset)?).ok()?;
                    match next {
                        Some(name) => {
                            i += 1;
                            accessors = accessors.checked_add(1)?;
                            SOp::ParamAccessor(arg, name, accessors - 1)
                        }
                        None => SOp::Param(arg),
                    }
                }
                (LocalInit::Invocant, Some(name)) => {
                    i += 1;
                    accessors = accessors.checked_add(1)?;
                    SOp::SelfAccessor(name, accessors - 1)
                }
                _ if super::vm_method_slot_frame::slot_attr_read(cc, *idx as usize) => {
                    SOp::Attr(*idx)
                }
                _ => return None,
            },
            OpCode::Concat => SOp::Concat,
            // Unwrapping or item-wrapping a plain scalar is the scalar.
            OpCode::DerefContainer | OpCode::Itemize => {
                i += 1;
                continue;
            }
            // Only as the body's last op: its value is the result.
            OpCode::Return if i + 1 == n => {
                i += 1;
                continue;
            }
            _ => return None,
        };
        depth = match k {
            SOp::Concat => depth.checked_sub(1)?,
            _ => depth + 1,
        };
        if depth == 0 {
            return None;
        }
        max_depth = max_depth.max(depth);
        ops.push(k);
        i += 1;
    }
    // One value left, and the body builds a string or returns a constant
    // string (a lone parameter, attribute or accessor read is forwarded by
    // the frame cheaply enough, and a lone number is the numeric kernel's).
    let builds = ops.iter().any(|k| matches!(k, SOp::Concat))
        || matches!(ops.as_slice(), [SOp::Const(v)] if v.is_str_value());
    (depth == 1 && builds && max_depth <= STR_KERNEL_STACK)
        .then(|| (ops.into_boxed_slice(), accessors))
}

impl Interpreter {
    /// Run the string kernel `ops` of `kernel` for a planned call on
    /// `receiver` with `args`, whose slot body is `body`. `None`: it bailed
    /// and nothing was changed.
    // Cost: O(n + b), n = kernel ops, b = bytes joined.
    pub(super) fn run_str_method_kernel(
        &mut self,
        kernel: &MethodKernel,
        ops: &[SOp],
        body: &CompiledCode,
        receiver: &Value,
        args: &[Value],
    ) -> Option<Value> {
        if crate::runtime::find_method_intercept::any_user_find_method() {
            return None;
        }
        let mut stack: [Value; STR_KERNEL_STACK] = [const { Value::NIL }; STR_KERNEL_STACK];
        let mut sp = 0usize;
        for op in ops {
            match op {
                SOp::Const(v) => {
                    stack[sp] = v.clone();
                    sp += 1;
                }
                SOp::Param(i) => {
                    stack[sp] = plain_value(args.get(*i as usize)?)?;
                    sp += 1;
                }
                SOp::Attr(idx) => {
                    stack[sp] = self.str_kernel_attr_read(body, *idx as usize, receiver)?;
                    sp += 1;
                }
                SOp::ParamAccessor(i, name, memo) => {
                    stack[sp] = self.str_kernel_accessor_read(
                        kernel,
                        *memo,
                        args.get(*i as usize)?,
                        *name,
                    )?;
                    sp += 1;
                }
                SOp::SelfAccessor(name, memo) => {
                    stack[sp] = self.str_kernel_accessor_read(kernel, *memo, receiver, *name)?;
                    sp += 1;
                }
                SOp::Concat => {
                    sp -= 1;
                    let right = std::mem::replace(&mut stack[sp], Value::NIL);
                    let left = std::mem::replace(&mut stack[sp - 1], Value::NIL);
                    stack[sp - 1] = crate::builtins::str_prim::concat(left, &right);
                }
            }
        }
        Some(std::mem::replace(&mut stack[0], Value::NIL))
    }

    /// The receiver's scalar attribute behind local slot `idx` of `body`,
    /// when plain, from the body's attribute-site cache.
    // Cost: O(1).
    fn str_kernel_attr_read(
        &self,
        body: &CompiledCode,
        idx: usize,
        receiver: &Value,
    ) -> Option<Value> {
        let (layout_id, slot) = body.attr_sites.cached(body.attr_site_words(), idx)?;
        let ValueView::Instance { attributes, .. } = receiver.view() else {
            return None;
        };
        let map = attributes.as_map();
        if map.layout()?.id() != layout_id || map.has_undeclared() {
            return None;
        }
        plain_value(map.slot_vivify(slot)?)
    }

    /// `target.name`, when plain and the generated accessor's read the
    /// accessor lane holds for `target`'s layout (memoized in the kernel's
    /// accessor-slot `memo`, as the numeric kernel does).
    // Cost: O(1); a memo miss costs one lane probe.
    fn str_kernel_accessor_read(
        &mut self,
        kernel: &MethodKernel,
        memo: u16,
        target: &Value,
        name: Symbol,
    ) -> Option<Value> {
        let ValueView::Instance { attributes, .. } = target.view() else {
            return None;
        };
        let cell = kernel.accessor_slot(memo)?;
        let map = attributes.as_map();
        let layout_id = map.layout()?.id();
        let word = cell.load(Relaxed);
        if word != 0 && (word >> 32) as u32 == layout_id {
            if map.has_undeclared() {
                return None;
            }
            let slot = super::vm_accessor_lane::accessor_lane_slot_index(word as u32);
            return plain_value(map.slot_vivify(slot)?);
        }
        drop(map);
        if self.caches.accessor_lane.is_empty() {
            return None;
        }
        self.refresh_method_caches_for_generation();
        let entry = *self.caches.accessor_lane.get(&(layout_id, name))?;
        cell.store((u64::from(layout_id) << 32) | u64::from(entry), Relaxed);
        plain_value(&self.accessor_lane_read(target, layout_id, entry)?)
    }
}
