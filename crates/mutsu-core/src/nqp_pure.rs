//! The `nqp::` value ops that are pure functions of native `int`/`num`
//! operands — and the single implementation each of them has.
//!
//! # Why this module exists
//!
//! In NQP/Rakudo an `nqp::` value op is a `QAST::Op` node the QAST compiler
//! turns into ONE MoarVM instruction: `nqp::add_i($a, $b)` is an `add_i`
//! against two native registers and costs a machine add. mutsu reaches the
//! same answer through a call-shaped protocol — collect the operands into an
//! argument list, clear the pending callsite line, publish and restore the
//! multi-candidate literal mask, dispatch on the op's identity, then match its
//! NAME inside the owning table. [`crate::nqp_op_ids`] already
//! removed the worst of that (the name resolution and the walk down six
//! chained tables became a compile-time id), but what is left still costs
//! roughly 360 instructions before the op body runs, measured on a
//! `JSON::Fast` decode (#8900):
//!
//! | step | instructions per op |
//! |---|---:|
//! | `Interpreter::exec_nqp_op`'s argument-list prologue/epilogue | ~180 |
//! | `dispatch_nqp_op_by_id`'s id → name → table select | ~38 |
//! | the owning table's `match op { .. }` over its names | ~145 |
//!
//! For `nqp::iseq_i` — 1.5 million of the 2.5 million `nqp::` ops that a
//! 10-decode run of the ADR-0110 §8 benchmark executes are in this table —
//! the op body itself is an integer compare. The protocol is two orders of
//! magnitude more expensive than the operation.
//!
//! # What it does
//!
//! [`pure_op`] answers, from the op's compile-time id and with one array
//! load, whether the op is a pure function of native operands.
//! `runtime::nqp_pure::try_eval_native` then evaluates it **straight off the operand stack**:
//! no argument vector, no name, no table.
//!
//! # Why it cannot drift from the general path
//!
//! Two properties, both structural rather than maintained by hand:
//!
//! * **One implementation.** `runtime::nqp_pure::eval` holds each op's body, and
//!   `call_nqp_op`'s string-keyed arms call it too. There is no second copy of
//!   `add_i` to keep in step.
//! * **The direct path declines anything it has not proved.**
//!   `runtime::nqp_pure::try_eval_native` runs only when the call site's arity matches the op's
//!   own AND every operand is already exactly an `Int` (or, for a `_n` op, an
//!   `Int` or a `Num`) — a pure NaN-box tag probe. A `VarRef`, a
//!   `ContainerRef`, a `HashEntryRef`, a `Proxy` and a `Str` all fail that
//!   probe and keep the general path, which is where the unwrapping,
//!   container deref, `Proxy` FETCH and coercion live. So the direct path
//!   never has to reproduce any of them.

/// The operand representation an op reads.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Operand {
    /// `to_int` — the `_i` ops.
    Int,
    /// `to_f64` — the `_n` ops.
    Num,
}

/// An `nqp::` value op that is a pure function of its native operands.
///
/// "Pure" here is the strong sense the direct path needs: the body reads its
/// operands as numbers and returns a number, touching no interpreter state,
/// allocating nothing, dispatching nowhere, and raising nothing. That is what
/// lets `Interpreter::exec_nqp_op` skip the call-shaped
/// prologue: there is no candidate for the multi-dispatch literal mask to
/// rank, because nothing is dispatched. (The pending callsite line is a
/// different matter and is still cleared — see that function.) `nqp::div_i`
/// and `nqp::mod_i` are deliberately absent: they can raise a
/// division-by-zero error, so they are not total.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum NqpPure {
    AddI,
    SubI,
    MulI,
    NegI,
    AbsI,
    BitOrI,
    BitAndI,
    BitXorI,
    BitNegI,
    ShlI,
    ShrI,
    IsEqI,
    IsNeI,
    IsLtI,
    IsLeI,
    IsGtI,
    IsGeI,
    CmpI,
    NotI,
    AddN,
    SubN,
    MulN,
    DivN,
    NegN,
    AbsN,
    IsEqN,
    IsNeN,
    IsLtN,
    IsLeN,
    IsGtN,
    IsGeN,
    CmpN,
    IsNanOrInf,
}

/// Every variant, for the round-trip tests. Adding a variant without adding it
/// here fails `pure_op_round_trips`.
#[cfg(test)]
const ALL: [NqpPure; 33] = [
    NqpPure::AddI,
    NqpPure::SubI,
    NqpPure::MulI,
    NqpPure::NegI,
    NqpPure::AbsI,
    NqpPure::BitOrI,
    NqpPure::BitAndI,
    NqpPure::BitXorI,
    NqpPure::BitNegI,
    NqpPure::ShlI,
    NqpPure::ShrI,
    NqpPure::IsEqI,
    NqpPure::IsNeI,
    NqpPure::IsLtI,
    NqpPure::IsLeI,
    NqpPure::IsGtI,
    NqpPure::IsGeI,
    NqpPure::CmpI,
    NqpPure::NotI,
    NqpPure::AddN,
    NqpPure::SubN,
    NqpPure::MulN,
    NqpPure::DivN,
    NqpPure::NegN,
    NqpPure::AbsN,
    NqpPure::IsEqN,
    NqpPure::IsNeN,
    NqpPure::IsLtN,
    NqpPure::IsLeN,
    NqpPure::IsGtN,
    NqpPure::IsGeN,
    NqpPure::CmpN,
    NqpPure::IsNanOrInf,
];

impl NqpPure {
    /// The op's name without the `nqp::` prefix, as
    /// [`crate::nqp_op_ids`] spells it. The inverse of [`by_name`],
    /// and the only reason it exists is `pure_op_round_trips`: nothing at run
    /// time ever needs the name, which is the point of the whole change.
    #[cfg(test)]
    pub fn name(self) -> &'static str {
        match self {
            NqpPure::AddI => "add_i",
            NqpPure::SubI => "sub_i",
            NqpPure::MulI => "mul_i",
            NqpPure::NegI => "neg_i",
            NqpPure::AbsI => "abs_i",
            NqpPure::BitOrI => "bitor_i",
            NqpPure::BitAndI => "bitand_i",
            NqpPure::BitXorI => "bitxor_i",
            NqpPure::BitNegI => "bitneg_i",
            NqpPure::ShlI => "bitshiftl_i",
            NqpPure::ShrI => "bitshiftr_i",
            NqpPure::IsEqI => "iseq_i",
            NqpPure::IsNeI => "isne_i",
            NqpPure::IsLtI => "islt_i",
            NqpPure::IsLeI => "isle_i",
            NqpPure::IsGtI => "isgt_i",
            NqpPure::IsGeI => "isge_i",
            NqpPure::CmpI => "cmp_i",
            NqpPure::NotI => "not_i",
            NqpPure::AddN => "add_n",
            NqpPure::SubN => "sub_n",
            NqpPure::MulN => "mul_n",
            NqpPure::DivN => "div_n",
            NqpPure::NegN => "neg_n",
            NqpPure::AbsN => "abs_n",
            NqpPure::IsEqN => "iseq_n",
            NqpPure::IsNeN => "isne_n",
            NqpPure::IsLtN => "islt_n",
            NqpPure::IsLeN => "isle_n",
            NqpPure::IsGtN => "isgt_n",
            NqpPure::IsGeN => "isge_n",
            NqpPure::CmpN => "cmp_n",
            NqpPure::IsNanOrInf => "isnanorinf",
        }
    }

    /// How many operands the op reads. A call site that supplies a different
    /// number keeps the general path, which tolerates both a short list (the
    /// missing operand reads as 0) and a long one (the surplus is ignored).
    pub const fn arity(self) -> usize {
        match self {
            NqpPure::NegI
            | NqpPure::AbsI
            | NqpPure::BitNegI
            | NqpPure::NotI
            | NqpPure::NegN
            | NqpPure::AbsN
            | NqpPure::IsNanOrInf => 1,
            _ => 2,
        }
    }

    pub const fn operand(self) -> Operand {
        match self {
            NqpPure::AddN
            | NqpPure::SubN
            | NqpPure::MulN
            | NqpPure::DivN
            | NqpPure::NegN
            | NqpPure::AbsN
            | NqpPure::IsEqN
            | NqpPure::IsNeN
            | NqpPure::IsLtN
            | NqpPure::IsLeN
            | NqpPure::IsGtN
            | NqpPure::IsGeN
            | NqpPure::CmpN
            | NqpPure::IsNanOrInf => Operand::Num,
            _ => Operand::Int,
        }
    }
}

/// The op an id stands for, when it is one of these — one array load after the
/// table is built.
///
/// The table is derived from [`crate::nqp_op_ids`]'s own registry by
/// NAME, so an id can never name the wrong op here: ids are indices into that
/// registry and are not stable across edits to it, and this table is rebuilt
/// from it in the same process.
pub fn pure_op(id: u16) -> Option<NqpPure> {
    static TABLE: std::sync::OnceLock<Box<[Option<NqpPure>]>> = std::sync::OnceLock::new();
    let table = TABLE.get_or_init(|| {
        (0..crate::nqp_op_ids::nqp_op_count() as u16)
            .map(|id| by_name(crate::nqp_op_ids::nqp_op_name(id)))
            .collect()
    });
    table.get(id as usize).copied().flatten()
}

/// The pure op `name` (without the `nqp::` prefix) spells. The one name
/// table: TRIR's lowering and the JIT's inline whitelist are keyed on
/// [`NqpPure`], not on their own copies of these names.
pub fn by_name(name: &str) -> Option<NqpPure> {
    Some(match name {
        "add_i" => NqpPure::AddI,
        "sub_i" => NqpPure::SubI,
        "mul_i" => NqpPure::MulI,
        "neg_i" => NqpPure::NegI,
        "abs_i" => NqpPure::AbsI,
        "bitor_i" => NqpPure::BitOrI,
        "bitand_i" => NqpPure::BitAndI,
        "bitxor_i" => NqpPure::BitXorI,
        "bitneg_i" => NqpPure::BitNegI,
        "bitshiftl_i" => NqpPure::ShlI,
        "bitshiftr_i" => NqpPure::ShrI,
        "iseq_i" => NqpPure::IsEqI,
        "isne_i" => NqpPure::IsNeI,
        "islt_i" => NqpPure::IsLtI,
        "isle_i" => NqpPure::IsLeI,
        "isgt_i" => NqpPure::IsGtI,
        "isge_i" => NqpPure::IsGeI,
        "cmp_i" => NqpPure::CmpI,
        "not_i" => NqpPure::NotI,
        "add_n" => NqpPure::AddN,
        "sub_n" => NqpPure::SubN,
        "mul_n" => NqpPure::MulN,
        "div_n" => NqpPure::DivN,
        "neg_n" => NqpPure::NegN,
        "abs_n" => NqpPure::AbsN,
        "iseq_n" => NqpPure::IsEqN,
        "isne_n" => NqpPure::IsNeN,
        "islt_n" => NqpPure::IsLtN,
        "isle_n" => NqpPure::IsLeN,
        "isgt_n" => NqpPure::IsGtN,
        "isge_n" => NqpPure::IsGeN,
        "cmp_n" => NqpPure::CmpN,
        "isnanorinf" => NqpPure::IsNanOrInf,
        _ => return None,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Every variant is registered under a name the op-id registry knows, and
    /// `pure_op` finds it from that name's id. A variant whose name is missing
    /// from the registry would silently never take the direct path.
    #[test]
    fn pure_op_round_trips() {
        for op in ALL {
            let id = crate::nqp_op_ids::nqp_op_id(op.name())
                .unwrap_or_else(|| panic!("{} is not in the nqp op registry", op.name()));
            assert_eq!(pure_op(id), Some(op), "pure_op for {}", op.name());
        }
    }

    /// An op the direct path must never claim: `div_i` can raise, so it stays
    /// on the general path where the error is raised.
    #[test]
    fn partial_ops_are_not_pure() {
        for name in ["div_i", "mod_i", "add_I", "iseq_s", "chars", "atpos_i"] {
            if let Some(id) = crate::nqp_op_ids::nqp_op_id(name) {
                assert_eq!(pure_op(id), None, "{name} must not be a pure op");
            }
        }
    }
}
