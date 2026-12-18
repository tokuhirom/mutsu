//! A method kernel's construction (`KOp::New`, ADR-19537 S5): a body that
//! ends in `C.new(k => e, ...)` -- the "method returns a new value object"
//! shape, `method shift($d) { Point.new(x => $.x + $d, y => $.y - $d) }` --
//! builds the object without a frame.
//!
//! The construction is the call site's own direct construction, replayed:
//! the class is what the body's `GetBareWord` memo answers now
//! (`push_bare_word_memo_hit`, the check the generic op makes before it
//! reuses the memo), and the object is built by the site's
//! `CtorKvSiteMemo` (`try_ctor_lane_kv_at_site` recorded it the first time
//! the body ran the construction) through `run_ctor_kernel_direct`, exactly
//! as that lane builds it. The kernel takes the memo only when it is
//! current for this class, these keys, the registry write generation and
//! the spec gate epoch, stores every argument as it is (`direct`), and the
//! class's construction runs no user code at all (`lazy_ok`: no BUILD,
//! TWEAK, custom `bless`, BUILD override or `is built(:bind)` attribute, no
//! replaced BUILDPLAN). Anything else bails, and the call runs its frame,
//! which records the memo for the next call.
//!
//! A construction is not a leaf (it allocates an object that outlives the
//! call), so it is admitted only as the kernel's last op: nothing after it
//! can bail and drop the built object, and the generic path builds exactly
//! one object too, so no `DESTROY` can count a difference. A kernel with a
//! construction has no jumps.

use super::vm_method_kernel_value::KV;
use super::*;

/// The most named arguments a kernel construction takes.
pub(super) const MAX_CTOR_ARGS: usize = 8;

/// One `C.new(k => e, ...)` of a kernel's body.
#[derive(Debug)]
pub(crate) struct KernelCtor {
    /// The body's constant naming the class (its `GetBareWord`).
    pub(super) name_idx: u32,
    /// The body op of the `.new` call: the construction site's key.
    pub(super) call_ip: u32,
    /// The named arguments' keys, in stack order.
    pub(super) keys: Box<[Symbol]>,
}

/// The keys of `body.ops[ip]` when it is `.new` on the value below its
/// arguments with every argument a named one, in stack order, at most
/// [`MAX_CTOR_ARGS`] of them.
// Cost: O(a), a = arguments.
pub(super) fn ctor_call(body: &CompiledCode, ip: usize) -> Option<Box<[Symbol]>> {
    let OpCode::CallMethodMut {
        name_idx,
        arity,
        target_slot: None,
        modifier_idx: None,
        quoted: false,
        named_spec_idx: Some(spec_idx),
        ..
    } = *body.ops.get(ip)?
    else {
        return None;
    };
    let spec = body.named_arg_specs.get(spec_idx as usize)?;
    (body.const_sym(name_idx) == crate::symbol::wk::new_method()
        && spec.keys.len() == arity as usize
        && spec.keys.len() <= MAX_CTOR_ARGS
        && spec
            .entries
            .iter()
            .enumerate()
            .all(|(k, e)| e.pos as usize == k))
    .then(|| spec.keys.clone().into_boxed_slice())
}

impl Interpreter {
    /// Build the object `ctor` of `body` constructs from `args` (the named
    /// values, in stack order), as its site's direct construction does now
    /// (module docs). `None`: the kernel bails.
    // Cost: O(a + n), a = arguments, n = attributes (the template clone).
    pub(super) fn kernel_construct(
        &mut self,
        body: &CompiledCode,
        ctor: &KernelCtor,
        args: &mut [KV],
    ) -> Option<Value> {
        // The gates the site's construction lane asks before its memo
        // (`try_ctor_lane_kv_at_site`).
        if self.caches.ctor_lane.is_empty() || self.accessor_ref().get() {
            return None;
        }
        // Read before the memo's latches are asked (`crate::spec_gate`).
        let spec_epoch = crate::spec_gate::snapshot_epoch();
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
        let slots = memo.direct.as_deref()?;
        match args.len() {
            0..=2 => Self::kernel_construct_from::<2>(class, &memo, slots, args),
            3..=4 => Self::kernel_construct_from::<4>(class, &memo, slots, args),
            _ => Self::kernel_construct_from::<MAX_CTOR_ARGS>(class, &memo, slots, args),
        }
    }

    /// [`Self::run_ctor_kernel_direct`] over `args` moved into an `N`-slot
    /// array (`N >= args.len()`), so a short argument list neither fills nor
    /// drops the longest one's slots.
    // Cost: O(a + n), a = arguments, n = attributes.
    fn kernel_construct_from<const N: usize>(
        class: Symbol,
        memo: &crate::runtime::CtorKvSiteMemo,
        slots: &[u32],
        args: &mut [KV],
    ) -> Option<Value> {
        let mut values: [Value; N] = std::array::from_fn(|_| Value::NIL);
        for (value, arg) in values.iter_mut().zip(args.iter_mut()) {
            *value = std::mem::replace(arg, KV::I(0)).into_value();
        }
        Self::run_ctor_kernel_direct(
            class,
            &memo.plan,
            &memo.kernel,
            slots,
            values.get(..args.len())?,
        )
    }
}
