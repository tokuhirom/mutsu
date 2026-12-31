//! Which tier a loop's op range compiles in, and when it moves up.
//!
//! A small range first compiles in the fast tier, as a small routine does
//! (`vm_jit::try_enter`): the speed tier's optimizer costs several million
//! instructions, which a loop of a few hundred iterations never earns back
//! (#19631). Once the range has run [`loop_upgrade_threshold`] iterations, or
//! half of [`jit_upgrade_threshold`] when its body makes calls with arguments,
//! it compiles again in the speed tier. A range whose final tier is the fast one
//! (a large body, or one that runs statements) compiles once.
//!
//! `JitRangeState::calls` counts the iterations throughout and holds
//! [`JIT_CALLS_SETTLED`] from the final compile on.

use super::vm_jit::{JIT_ENTRY_BAILOUT, jit_upgrade_threshold};
use super::vm_jit_call_count::{JIT_CALLS_SETTLED, count_call, count_calls};
use super::vm_jit_engine::{Tier, tier_for};
use crate::opcode::{CompiledCode, JitRangeState, OpCode};
use std::sync::atomic::Ordering;

/// What one entry of a range asks of its native body.
pub(super) enum RangeEntry {
    /// Run the native code at this address. `left` iterations (at least one)
    /// may pass before the range is asked again, so that it can move up;
    /// `None` once the code is final.
    Ready { addr: u64, left: Option<u32> },
    /// Not hot yet: run this iteration on the interpreter.
    Cold,
    /// Never: it failed to compile, or the JIT is off.
    Never,
}

/// The native body of `[start, end)` behind `st`, counting this iteration.
/// `ahead` is how many iterations are known to follow it (0 when nothing is):
/// a range that will reach its last tier anyway compiles there at once.
/// `compile` compiles the range in a tier and gives the code's address.
// Cost: O(1); O(b) at most twice to compile, b = the range's opcodes.
pub(super) fn enter(
    code: &CompiledCode,
    (start, end): (usize, usize),
    st: &JitRangeState,
    ahead: u64,
    compile: impl FnOnce(Tier) -> Option<u64>,
) -> RangeEntry {
    let addr = st.entry.load(Ordering::Acquire);
    if addr == JIT_ENTRY_BAILOUT {
        return RangeEntry::Never;
    }
    if addr == 0 && !crate::jit_flag::jit_enabled() {
        return RangeEntry::Never;
    }
    let Some(calls) = count_call(&st.calls) else {
        // Settled. An address still 0 is another thread's, about to be stored.
        return match addr {
            0 => RangeEntry::Cold,
            _ => RangeEntry::Ready { addr, left: None },
        };
    };
    // Read after `entry`, whose store comes last: code that is visible here has
    // its threshold visible too.
    let known = st.moves_up_at.load(Ordering::Relaxed);
    if addr != 0 && calls < known {
        return ready_until(addr, known, calls);
    }
    if addr == 0 && super::vm_jit_heat::still_cold(code, start, end, calls) {
        return RangeEntry::Cold;
    }
    let up = upgrade_threshold(code, start, end);
    st.moves_up_at.store(up, Ordering::Relaxed);
    let final_tier = final_tier(code, start, end);
    let tier = if u64::from(calls).saturating_add(ahead) < u64::from(up) {
        Tier::Fast
    } else {
        final_tier
    };
    let settles = tier == final_tier;
    if settles {
        st.calls.store(JIT_CALLS_SETTLED, Ordering::Relaxed);
    }
    match compile(tier) {
        Some(new) => {
            st.entry.store(new, Ordering::Release);
            crate::vm::vm_stats::record_jit_compile();
            if settles {
                RangeEntry::Ready {
                    addr: new,
                    left: None,
                }
            } else {
                ready_until(new, up, calls)
            }
        }
        None if addr == 0 => {
            st.entry.store(JIT_ENTRY_BAILOUT, Ordering::Release);
            RangeEntry::Never
        }
        // The fast-tier code stays.
        None => RangeEntry::Ready { addr, left: None },
    }
}

/// The iterations after which a range moves up: a tenth of the calls a routine
/// moves up at. `bench-class`, whose loops run a few thousand iterations, took
/// 310M instructions with the speed tier alone, 340M moving up after 10,000
/// iterations and 318M after 1,000.
// Cost: O(1).
fn loop_upgrade_threshold() -> u32 {
    jit_upgrade_threshold().div_ceil(10)
}

/// The iterations after which `[start, end)` moves up. Most of the time of a
/// body that calls routines goes to the callees, which its own tier does not
/// change: the speed tier saves such a body 300 to 1,900 instructions an
/// iteration and costs 4M to 13M once, so it pays off after 5,000 to 17,000
/// iterations. The low end is taken: `bench-class`, whose loop also runs small
/// methods that the speed tier inlines, loses 6% at 10,000.
// Cost: O(b), b = the range's opcodes.
fn upgrade_threshold(code: &CompiledCode, start: usize, end: usize) -> u32 {
    if code.ops[start..end].iter().any(calls_with_arguments) {
        jit_upgrade_threshold().div_ceil(2)
    } else {
        loop_upgrade_threshold()
    }
}

/// Whether `op` calls a routine or a method with arguments. (Without any it is
/// often an accessor, whose read compiles inline.)
// Cost: O(1).
fn calls_with_arguments(op: &OpCode) -> bool {
    matches!(
        op,
        OpCode::CallMethod { arity, .. }
        | OpCode::CallMethodMut { arity, .. }
        | OpCode::CallFunc { arity, .. } if *arity > 0
    )
}

/// Fast-tier code that `calls` iterations have been counted for, the one
/// about to run included.
// Cost: O(1).
fn ready_until(addr: u64, up: u32, calls: u32) -> RangeEntry {
    RangeEntry::Ready {
        addr,
        left: Some((up - calls).max(1)),
    }
}

/// Count `n` more iterations of a range, which a driver body ran natively.
// Cost: O(1).
pub(super) fn note_iterations(st: &JitRangeState, n: u64) {
    if n > 0 {
        count_calls(&st.calls, u32::try_from(n).unwrap_or(u32::MAX));
    }
}

/// The tier the range ends up in.
// Cost: O(b), b = the range's opcodes.
fn final_tier(code: &CompiledCode, start: usize, end: usize) -> Tier {
    // Around a statement that a shim runs (`vm_jit_compound_step`) the code is
    // mostly calls of shims, which the speed tier's optimizer cannot improve;
    // the statement's own body compiles in its own right once it is hot.
    if super::vm_jit_heat::runs_statements(code, start, end) {
        Tier::Fast
    } else {
        tier_for(end - start)
    }
}
