//! The steps around the op-by-op compile of a specializing-tier body
//! (`vm_spec_body`, ADR-22739): the return spec it checks, and the jump
//! targets and call summary it fixes once every op is compiled.

use super::vm_spec_body::{SOp, SpecBody};
use super::vm_spec_body_loop::MAX_SPEC_LOOPS;
use super::vm_spec_body_shape::{SpecReturn, nominal_return_spec};
use super::*;

impl SpecBody {
    /// The compiled body of the slot-frame method `def` (declared by `owner`,
    /// compiled as `cc`) whose slot body is `body`, specialized for the
    /// arguments `args` (`compile_once`). A loop whose body does not compile
    /// is left to the frame (it continues the method from the loop op), and
    /// the rest compiles again without it.
    // Cost: O(n * l), n = body ops, l = loops left to the frame (at most
    // `MAX_SPEC_LOOPS`), once per plan.
    pub(super) fn compile(
        def: &crate::runtime::MethodDef,
        cc: &CompiledCode,
        body: &CompiledCode,
        owner: Symbol,
        args: &[Value],
    ) -> Option<Self> {
        let mut skip: Vec<usize> = Vec::new();
        loop {
            let mut in_loop = None;
            let compiled = Self::compile_once(def, (cc, body), owner, args, (&skip, &mut in_loop));
            match in_loop {
                Some(at) if compiled.is_none() && skip.len() < MAX_SPEC_LOOPS => skip.push(at),
                _ => return compiled,
            }
        }
    }
}

/// The return spec a compiled body checks for the method `def`; `None` when
/// its return type is outside what the tier checks.
// Cost: O(1).
pub(super) fn spec_return_of(def: &crate::runtime::MethodDef) -> Option<SpecReturn> {
    match def.return_type.as_deref() {
        None => Some(SpecReturn::Plain),
        Some("Nil") => Some(SpecReturn::Nil),
        Some(spec) if nominal_return_spec(spec) => Some(SpecReturn::Checked),
        Some(spec) => {
            if super::vm_spec_tier::spec_tier_why() {
                eprintln!("[mutsu spec-tier] declined: return type {spec}");
            }
            None
        }
    }
}

/// Points each jump at the compiled op its body-op target starts at;
/// `None` when a target folded away.
// Cost: O(j), j = jumps.
pub(super) fn patch_jumps(
    ops: &mut [SOp],
    jumps: &[(usize, usize)],
    start_of: &[Option<u16>],
) -> Option<()> {
    for &(at, t) in jumps {
        let to = start_of[t]?;
        ops[at] = match ops[at] {
            SOp::ForStart { l, .. } => SOp::ForStart { l, end: to },
            SOp::JumpIfFalse(_) => SOp::JumpIfFalse(to),
            SOp::JumpIfTrue(_) => SOp::JumpIfTrue(to),
            _ => SOp::Jump(to),
        };
    }
    Some(())
}

/// Whether a run of `ops` can reach an effect that leaves the body (a call,
/// a constructor, or an attribute container change).
// Cost: O(n), n = ops.
pub(super) fn ops_have_calls(ops: &[SOp]) -> bool {
    ops.iter().any(|s| {
        matches!(
            s,
            SOp::Call { .. }
                | SOp::CallValue { .. }
                | SOp::CallAttrCode { .. }
                | SOp::New { .. }
                | SOp::AttrPush(_)
                | SOp::AttrClear(_)
                | SOp::AttrHashAssign(_)
        )
    })
}
