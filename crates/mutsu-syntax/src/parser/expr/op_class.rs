//! The operator-position classifier of ADR-19807, stage 1: a negative check
//! the expression levels ask before probing the text for their operators.
//!
//! After every operand, each of the precedence levels from `ternary` down to
//! the tightest infix level skips whitespace and probes the same position for
//! its own operator set: user-declared infixes (a walk over the lexical
//! scopes), compound assignments, comparison and meta operators, word
//! operators. Most operands end at a statement or bracket closer, where every
//! one of those probes fails. [`no_infix_at`] answers "can any infix operator,
//! of any level, start here?" from the first byte, so a level can stop
//! without running its probes. A level that asks it changes nothing else: its
//! probes would have failed, and a failed probe there ends the level the same
//! way.
//!
//! No built-in infix operator begins with `;`, `)`, `]`, `}` or `{` (a block
//! after `if $x`), and none tighter than item assignment begins with `,`
//! ([`no_tight_infix_at`]; `,=` is an assignment, `,` itself the comma
//! level). A user operator could (`sub infix:<)(>`), so declaring one turns
//! the check off for the rest of the process ([`note_user_infix_symbol`]).
//! Exactly `;`/`)`/`]`/`}`/`{`/`,` themselves are never matched as user
//! infixes (`is_syntax_conflicting_infix`), but a longer symbol starting with
//! one is.

use std::sync::atomic::{AtomicBool, Ordering};

/// Some user-declared infix symbol begins with a byte [`is_closer`] accepts.
/// Process-wide and never cleared: it only disables the shortcut.
static USER_INFIX_AT_CLOSER: AtomicBool = AtomicBool::new(false);

/// A byte that closes a statement or a bracket, or opens a block, which no
/// built-in infix operator begins with.
// Cost: O(1).
#[inline]
const fn is_closer(byte: u8) -> bool {
    matches!(byte, b';' | b')' | b']' | b'}' | b'{')
}

/// Some infix was declared. Process-wide and never cleared, as above.
static USER_INFIX: AtomicBool = AtomicBool::new(false);

/// Whether an infix was ever declared: `false` answers every question about
/// a declared operator without a walk over the scopes.
// Cost: O(1).
#[inline]
pub fn any_user_infix() -> bool {
    USER_INFIX.load(Ordering::Relaxed)
}

/// Record a user-declared `infix:<symbol>`.
// Cost: O(1).
pub fn note_user_infix_symbol(symbol: &str) {
    USER_INFIX.store(true, Ordering::Relaxed);
    if symbol
        .as_bytes()
        .first()
        .is_some_and(|&b| is_closer(b) || b == b',')
    {
        USER_INFIX_AT_CLOSER.store(true, Ordering::Relaxed);
    }
}

/// True when no infix operator of any precedence level can start at `r`,
/// the text after an operand and its whitespace: the end of the input, or a
/// closer no declared infix begins with.
// Cost: O(1).
#[inline]
pub fn no_infix_at(r: &str) -> bool {
    match r.as_bytes().first() {
        None => true,
        Some(&byte) => is_closer(byte) && !USER_INFIX_AT_CLOSER.load(Ordering::Relaxed),
    }
}

/// [`no_infix_at`] for a level tighter than item assignment, where a `,`
/// cannot start an operator either: it is the comma level's, and `,=` the
/// assignment level's.
// Cost: O(1).
#[inline]
pub fn no_tight_infix_at(r: &str) -> bool {
    match r.as_bytes().first() {
        None => true,
        Some(&byte) => {
            (is_closer(byte) || byte == b',') && !USER_INFIX_AT_CLOSER.load(Ordering::Relaxed)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn closers_and_the_end_admit_no_infix() {
        for r in ["", ";", "); x", "] + 1", "}\n", "{ say 1 }"] {
            assert!(no_infix_at(r), "{r:?}");
            assert!(no_tight_infix_at(r), "{r:?}");
        }
        for r in ["+ 1", "== 3", "and x", ".foo", "\u{d7} 2", "~ 'x'", "= 1"] {
            assert!(!no_infix_at(r), "{r:?}");
            assert!(!no_tight_infix_at(r), "{r:?}");
        }
        assert!(!no_infix_at(", 2"));
        assert!(no_tight_infix_at(", 2"));
    }
}
