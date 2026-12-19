//! Helpers of the spec-body compiler (`vm_spec_body`): name and type-spec
//! tests and the stack effect of each op.

use super::vm_spec_body::SOp;
use super::*;
use crate::symbol::Symbol;

/// A zero-argument method name a built-in answers for every value
/// (`.defined`, `.sqrt`, `.VAR`): not a generated accessor.
// Cost: O(1).
pub(super) fn is_builtin_answer(name: Symbol) -> bool {
    crate::sym_in!(
        name,
        "sqrt" | "defined" | "VAR" | "WHAT" | "Bool" | "Str" | "gist"
    )
}

/// `(values taken, values given)` of `s`.
// Cost: O(1).
pub(super) fn stack_effect(s: SOp) -> (usize, usize) {
    match s {
        SOp::Const(_)
        | SOp::Nil
        | SOp::Param(_)
        | SOp::SelfValue
        | SOp::Attr(_)
        | SOp::LocalGet(_) => (0, 1),
        SOp::Accessor(..) | SOp::NoArrayShare | SOp::Decont | SOp::Not | SOp::PosArg => (1, 1),
        SOp::AttrStore(_)
        | SOp::LocalSet(_)
        | SOp::Pop
        | SOp::Sink
        | SOp::JumpIfFalse(_)
        | SOp::Ret => (1, 0),
        SOp::Arith(_) | SOp::NumCmp(_) | SOp::StrEq(_) => (2, 1),
        SOp::Call { arity, .. } => (usize::from(arity) + 1, 1),
        SOp::Dup => (1, 2),
        SOp::JumpIfTrue(_) => (1, 1),
        SOp::Jump(_) => (0, 0),
    }
}

/// The run-local index of the declared slot `slot`.
// Cost: O(k), k = declared locals (at most `MAX_SPEC_LOCALS`).
pub(super) fn local_index(declared: &[u32], slot: u32) -> Option<u8> {
    u8::try_from(declared.iter().position(|s| *s == slot)?).ok()
}

/// A `$` scalar's local name (stored without its sigil), not an aggregate,
/// a code variable or a twigilled name.
// Cost: O(1).
pub(super) fn plain_scalar_name(name: &str) -> bool {
    name.chars()
        .next()
        .is_some_and(|c| c.is_alphabetic() || c == '_')
}

/// A value of kind `k` passes or fails a nominal type check (a class, a core
/// type, a smiley) by its kind, or for an instance or type object by its
/// class, alone: no contents, wrapper or container to look into.
// Cost: O(1).
pub(super) fn kind_fixes_type_check(k: u32) -> bool {
    use crate::opcode::spec_profile as sp;
    matches!(
        k,
        sp::KIND_INT
            | sp::KIND_NUM
            | sp::KIND_STR
            | sp::KIND_BOOL
            | sp::KIND_RAT
            | sp::KIND_BIGINT
            | sp::KIND_NIL
    ) || (k != sp::KIND_MEGAMORPHIC && k & (sp::KIND_INSTANCE | sp::KIND_TYPE) != 0)
}

/// A return spec that names a type, maybe with a smiley (`Node:D`,
/// `Bool:D`, `Foo::Bar`): no coercion, parameterization, literal or `where`.
// Cost: O(len).
pub(super) fn nominal_return_spec(spec: &str) -> bool {
    spec.starts_with(|c: char| c.is_ascii_uppercase())
        && spec
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || matches!(c, ':' | '-' | '_'))
}

/// What a method's return spec (`--> T`) asks of a compiled body's result.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum SpecReturn {
    /// No return spec.
    Plain,
    /// `--> Nil`: the result is `Nil`, whatever the body's value.
    Nil,
    /// A nominal type, maybe with a smiley (`--> Node:D`): the frame's
    /// check (`finalize_planned_return`) passes the value unchanged or
    /// refuses it.
    Checked,
}

/// The `Call` op of the method call at body op `at`: its method name as the
/// call site keys it (`site_method_sym`, a private call's `!` included).
// Cost: O(1).
pub(super) fn call_op(
    body: &CompiledCode,
    at: usize,
    name_idx: u32,
    modifier_idx: Option<u32>,
    arity: u32,
) -> Option<SOp> {
    let method = super::vm_method_site_ic_late::site_method_sym(body, name_idx, modifier_idx)?;
    Some(SOp::Call {
        at: u16::try_from(at).ok()?,
        arity: u8::try_from(arity).ok()?,
        method,
    })
}

/// No op runs user code or makes a call: a pure leaf, which a call site may
/// run off its operand stack without preparing a call
/// (`try_method_site_ic_kernel`). Every op is listed, so an op that a later
/// slice adds must decide here.
// Cost: O(n), n = ops.
pub(super) fn ops_are_leaf(ops: &[SOp]) -> bool {
    ops.iter().all(|op| match op {
        SOp::Const(_)
        | SOp::Nil
        | SOp::Param(_)
        | SOp::SelfValue
        | SOp::Attr(_)
        | SOp::Accessor(..)
        | SOp::NoArrayShare
        | SOp::AttrStore(_)
        | SOp::LocalGet(_)
        | SOp::LocalSet(_)
        | SOp::Decont
        | SOp::Arith(_)
        | SOp::NumCmp(_)
        | SOp::StrEq(_)
        | SOp::Not
        | SOp::Dup
        | SOp::Pop
        | SOp::JumpIfFalse(_)
        | SOp::JumpIfTrue(_)
        | SOp::Jump(_)
        | SOp::Ret
        | SOp::PosArg
        | SOp::Sink => true,
        SOp::Call { .. } => false,
    })
}
