//! The steps around the op-by-op compile of a specializing-tier body
//! (`vm_spec_body`, ADR-22739): the return spec it checks, and the jump
//! targets and call summary it fixes once every op is compiled.

use super::vm_spec_body::{SOp, SpecBody};
use super::vm_spec_body_loop::MAX_SPEC_LOOPS;
use super::vm_spec_body_shape::{SpecReturn, nominal_return_spec};
use super::vm_spec_ops::IndexFrom;
use super::*;

/// The body ops a compiled body covers, and the frame's variables it names.
#[derive(Debug, Clone)]
pub(super) struct SpecRegion {
    /// A loop of a frame that runs already (`vm_spec_osr`); else a routine's
    /// whole body, which names no variable of a frame.
    pub(super) running: bool,
    /// The first op (the loop's), and the op after the last.
    pub(super) at: usize,
    pub(super) end: usize,
    /// The slots of the frame's scalars, which are the body's first locals,
    /// and whether the loop may store into each.
    pub(super) held: Vec<(u32, bool)>,
    /// The slots of the variables that live in cells: its upvalues.
    pub(super) cells: Vec<u32>,
}

impl SpecRegion {
    /// The ops `at..end`, with no variable of the frame yet.
    // Cost: O(1).
    pub(super) fn new(running: bool, (at, end): (usize, usize)) -> Self {
        Self {
            running,
            at,
            end,
            held: Vec::new(),
            cells: Vec::new(),
        }
    }
}

impl SpecBody {
    /// The compiled body of the routine `target` (compiled as `cc`) whose
    /// frame runs `body`, specialized for the
    /// arguments `args` (`compile_once`). A loop whose body does not compile
    /// is left to the frame (it continues the method from the loop op), and
    /// the rest compiles again without it.
    // Cost: O(n * l), n = body ops, l = loops left to the frame (at most
    // `MAX_SPEC_LOOPS`), once per plan.
    pub(super) fn compile(
        target: super::vm_spec_target::SpecTarget<'_>,
        cc: &CompiledCode,
        body: &CompiledCode,
        args: &[Value],
    ) -> Option<Self> {
        let mut skip: Vec<usize> = Vec::new();
        let whole = SpecRegion::new(false, (0, body.ops.len()));
        loop {
            let mut in_loop = None;
            let skips = (&skip[..], &mut in_loop);
            let compiled = Self::compile_once(target, (cc, body), args, skips, &whole);
            match in_loop {
                Some(at) if compiled.is_none() && skip.len() < MAX_SPEC_LOOPS => skip.push(at),
                _ => return compiled,
            }
        }
    }
}

#[cfg(feature = "jit")]
impl SpecBody {
    /// The compiled body of the loop `region` of code `code`.
    // Cost: O(n), n = the loop's ops.
    pub(super) fn compile_region(
        target: super::vm_spec_target::SpecTarget<'_>,
        code: &CompiledCode,
        region: &SpecRegion,
    ) -> Option<Self> {
        let mut in_loop = None;
        let skips = (&[][..], &mut in_loop);
        Self::compile_once(target, (code, code), &[], skips, region)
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
///
/// The op at the end of a loop with no `RestoreForParam` starts with the
/// loop's `ForNext`: a jump from inside the loop goes there (`next`), and one
/// from outside (`if $c { while ... { } }` with a false `$c`) past it.
// Cost: O(j * l), j = jumps, l = loops.
pub(super) fn patch_jumps(
    ops: &mut [SOp],
    jumps: &[(usize, usize)],
    start_of: &[Option<u16>],
    loops: &[super::vm_spec_body_loop::SpecLoop],
) -> Option<()> {
    for &(at, t) in jumps {
        let ends = loops
            .iter()
            .filter(|lp| !lp.restore && lp.body_end as usize == t && at < usize::from(lp.first));
        let to = start_of[t]? + u16::try_from(ends.count()).ok()?;
        ops[at] = match ops[at] {
            SOp::ForStart { l, takes, .. } => SOp::ForStart { l, end: to, takes },
            SOp::JumpIfFalse(_) => SOp::JumpIfFalse(to),
            SOp::JumpIfTrue(_) => SOp::JumpIfTrue(to),
            SOp::JumpIfDefined(_) => SOp::JumpIfDefined(to),
            _ => SOp::Jump(to),
        };
    }
    Some(())
}

/// Turn each `Attr`, index push, `Index` run into an `AttrIndex` in the
/// place of the `Attr`. The other two ops stay, so no op moves, and a jump to
/// one of them still finds it.
// Cost: O(n), n = ops.
pub(super) fn fuse_attr_index(ops: &mut [SOp]) {
    for i in 0..ops.len().saturating_sub(2) {
        let (SOp::Attr(attr), SOp::Index) = (ops[i], ops[i + 2]) else {
            continue;
        };
        let from = match ops[i + 1] {
            SOp::LocalGet(k) => IndexFrom::Local(k),
            SOp::Const(c) => match u16::try_from(c) {
                Ok(c) => IndexFrom::Const(c),
                Err(_) => continue,
            },
            _ => continue,
        };
        ops[i] = SOp::AttrIndex { attr, from };
    }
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
                | SOp::CallSpread(_)
                | SOp::CallSub { .. }
                | SOp::CallImport { .. }
                | SOp::CallAttrCode { .. }
                | SOp::Try(_)
                | SOp::Fatalize { .. }
                | SOp::New { .. }
                | SOp::AttrPush(_)
                | SOp::AttrPushValue(_)
                | SOp::AttrTake(..)
                | SOp::AttrClear(_)
                | SOp::AttrHashAssign(_)
                | SOp::AttrArrayAssign(_)
                | SOp::HashRowStore(_)
                | SOp::ChainStore { .. }
                | SOp::AttrElemStore(_)
                | SOp::AttrHashStore(_)
                | SOp::AttrElemStep { .. }
                | SOp::AttrDelete(_)
                | SOp::CArrayStore(_)
                | SOp::FreePush(_)
                | SOp::FreeHashStore(_)
        )
    })
}

/// Whether a run of `ops` looks a routine or type name up, which starts from
/// the running package: the method's frame switches to the package of the
/// class that declares it, and so must the run.
// Cost: O(n), n = ops.
pub(super) fn ops_ask_names(ops: &[SOp]) -> bool {
    ops.iter().any(|s| {
        matches!(
            s,
            SOp::CallSub { .. }
                | SOp::CallImport { .. }
                | SOp::CallPure { .. }
                | SOp::MapDecl { .. }
                | SOp::MapValue { .. }
                | SOp::ValueArg(_)
                | SOp::New { .. }
                | SOp::Make { .. }
                | SOp::BareWord(_)
                | SOp::ImportWord { .. }
                | SOp::CArrayNew { .. }
                | SOp::TermType(_)
                | SOp::CArrayNewOf
                | SOp::NoOpImport { .. }
                | SOp::Reduce { .. }
                | SOp::PairOf { .. }
                | SOp::ListPair { .. }
                | SOp::RoCell(_)
                | SOp::TypeCheck { .. }
                | SOp::TypeMatch { .. }
        )
    })
}
