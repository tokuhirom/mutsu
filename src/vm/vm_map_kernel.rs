//! Native kernels for `.map` callbacks (ADR-19288; campaign B, #19294).
//!
//! An inline map loop runs its callback's compiled body once per element
//! (`run_reuse_seeded`). When the callback is an implicit-topic block whose
//! body reads its topic only from its topic slot (`topic_env_free`), and the
//! body is a closed integer expression over that topic (`* * 2`,
//! `{ $_ + 1 }`), the sub-kernel lowering (`vm_kernel_admit::scan`,
//! `vm_kernel_compile::build`) compiles it unchanged to one native
//! `fn(ctx, topic) -> i64`. No call can be admitted: a `CallFunc` would be a
//! self-call to a sub kernel, which a callback is not.
//!
//! The loop calls the kernel for an element that is a plain `Int`. A bail
//! (an overflow or a zero divisor) or any other element runs the compiled
//! body for that element, as before, which raises the exception or promotes
//! to a big integer. The kernel touches only its own context: no `Value`, no
//! user code, nothing to undo.
//!
//! The compiled kernel is cached on the plan's chunk, in its `jit.kernel`
//! slot, which a recompiled callback body (never a routine) leaves unused.

use super::*;

/// The fewest elements the callback's loops must have seen before it is
/// compiled: one Cranelift compile costs about what a few hundred
/// interpreted callback runs do.
#[cfg(feature = "jit")]
const MIN_ELEMENTS_TO_COMPILE: usize = 256;

/// A compiled map callback with the context its runs share.
#[cfg(feature = "jit")]
pub(crate) struct MapKernel {
    entry: usize,
    ctx: super::vm_kernel_compile::KernelCtx,
}

#[cfg(not(feature = "jit"))]
pub(crate) struct MapKernel;

impl MapKernel {
    /// The kernel for the callback body `code` whose topic lives in
    /// `topic_slot`, compiling it once the loops over it have seen
    /// [`MIN_ELEMENTS_TO_COMPILE`] elements (`elements` is this loop's). `None` when kernels are
    /// off, a user infix operator exists (it could redefine the body's
    /// operators), or the body is not one a kernel can run.
    // Cost: O(1), plus one admission scan and compile per chunk.
    #[cfg(feature = "jit")]
    pub(crate) fn for_callback(
        code: &CompiledCode,
        topic_slot: usize,
        elements: usize,
        predicate: bool,
    ) -> Option<MapKernel> {
        use std::sync::atomic::Ordering::Relaxed;
        if !super::vm_kernel::kernels_enabled()
            || super::vm_jit::USER_INFIX_DECLS.load(Relaxed) != 0
        {
            return None;
        }
        let slot = &code.jit.kernel;
        if slot.disabled.load(Relaxed) {
            return None;
        }
        let info = match slot.info.get() {
            Some(info) => (*info)?,
            None => {
                // Counted across loops, so a lazy map pulled a chunk at a
                // time compiles once its chunks add up.
                let n = u32::try_from(elements).unwrap_or(u32::MAX);
                let seen = slot.calls.fetch_add(n, Relaxed).saturating_add(n);
                if (seen as usize) < MIN_ELEMENTS_TO_COMPILE {
                    return None;
                }
                let compiled =
                    super::vm_kernel_compile::compile_callback(code, topic_slot, predicate);
                (*slot.info.get_or_init(|| compiled))?
            }
        };
        // A comparison-valued body answers a predicate only: a `.map` of it
        // yields `Bool`s, which the kernel's 0/1 is not.
        if info.returns_bool && !predicate {
            return None;
        }
        Some(MapKernel {
            entry: info.entry,
            ctx: super::vm_kernel::fresh_kernel_ctx(),
        })
    }

    #[cfg(not(feature = "jit"))]
    pub(crate) fn for_callback(
        _code: &CompiledCode,
        _topic_slot: usize,
        _elements: usize,
        _predicate: bool,
    ) -> Option<MapKernel> {
        None
    }

    /// The callback's value for the element `topic`, when it is a plain
    /// `Int` and the kernel finishes; `None` runs the body for it instead.
    // Cost: O(n), n = the callback body's ops.
    #[inline]
    pub(crate) fn call(&mut self, topic: &Value) -> Option<Value> {
        self.run(topic).map(Value::int)
    }

    /// A predicate's truthiness for the element `topic` (an `Int` value is
    /// true when non-zero, a comparison when it holds), when it is a plain
    /// `Int` and the kernel finishes; `None` runs the body for it instead.
    // Cost: O(n), n = the callback body's ops.
    #[inline]
    pub(crate) fn test(&mut self, topic: &Value) -> Option<bool> {
        self.run(topic).map(|r| r != 0)
    }

    #[cfg(feature = "jit")]
    #[inline]
    fn run(&mut self, topic: &Value) -> Option<i64> {
        use super::vm_kernel_compile::KernelCtx;
        let x = topic.as_int()?;
        self.ctx.bail = 0;
        // SAFETY: `entry` is a finalized kernel compiled by `compile_callback`
        // for exactly one i64 parameter after the context pointer, returning
        // an i64 (`vm_kernel_compile::build`); the JIT module that owns the
        // code lives for the process. The kernel touches only `self.ctx`,
        // which outlives the call.
        let r = unsafe {
            std::mem::transmute::<usize, extern "C" fn(*mut KernelCtx, i64) -> i64>(self.entry)(
                &mut self.ctx,
                x,
            )
        };
        (self.ctx.bail == 0).then_some(r)
    }

    #[cfg(not(feature = "jit"))]
    fn run(&mut self, _topic: &Value) -> Option<i64> {
        None
    }
}
