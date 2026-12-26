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

use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};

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
    USER_INFIX_STARTS.note(symbol);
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

/// The first bytes of the operators of one category declared so far, in any
/// scope of the process. Bytes are only added, so a clear bit always means
/// that no declared operator starts with it.
pub struct DeclaredFirstBytes([AtomicU64; 4]);

/// The declared prefix operators.
pub static USER_PREFIX_STARTS: DeclaredFirstBytes = DeclaredFirstBytes::new();
/// The declared postfixes, and the openers of the declared postcircumfixes.
pub static USER_POSTFIX_STARTS: DeclaredFirstBytes = DeclaredFirstBytes::new();
/// The declared infixes.
pub static USER_INFIX_STARTS: DeclaredFirstBytes = DeclaredFirstBytes::new();

impl DeclaredFirstBytes {
    const fn new() -> Self {
        Self([const { AtomicU64::new(0) }; 4])
    }

    /// Record an operator spelled `symbol`. One without a spelling could
    /// start anywhere.
    // Cost: O(1).
    pub fn note(&self, symbol: &str) {
        match symbol.trim_start().as_bytes().first() {
            Some(&byte) => {
                self.0[usize::from(byte >> 6)].fetch_or(1 << (byte & 63), Ordering::Relaxed);
            }
            None => self
                .0
                .iter()
                .for_each(|word| word.store(u64::MAX, Ordering::Relaxed)),
        }
    }

    /// Whether a declared operator could start at `r`. `false` is certain;
    /// `true` only means the scopes have to be asked.
    // Cost: O(1).
    #[inline]
    pub fn may_start(&self, r: &str) -> bool {
        r.as_bytes().first().is_some_and(|&byte| {
            self.0[usize::from(byte >> 6)].load(Ordering::Relaxed) >> (byte & 63) & 1 != 0
        })
    }
}

/// True when no postfix can start at `r`, the text right after a term: the end
/// of the input, a closer or a comma, or a one-character arithmetic infix
/// glued to its operand (`$a*2`, `(1)-$b`). The second byte tells those from
/// `++`, `--`, `->`, `**` and the like, which the postfix loop has to look at.
// Cost: O(1).
#[inline]
pub fn no_postfix_at(r: &str) -> bool {
    let bytes = r.as_bytes();
    let none = match bytes.first() {
        None | Some(b';' | b')' | b']' | b'}' | b',') => true,
        Some(b'+' | b'-' | b'*' | b'/') => {
            matches!(
                bytes.get(1),
                Some(b'0'..=b'9' | b' ' | b'(' | b'$' | b'@' | b'%')
            )
        }
        _ => false,
    };
    none && !USER_POSTFIX_STARTS.may_start(r)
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

    #[test]
    fn closers_and_glued_arithmetic_admit_no_postfix() {
        for r in [
            "", ";", "), 1", "]", "} else", ", 2", "*2", "-(3)", "/ 4", "+$x",
        ] {
            assert!(no_postfix_at(r), "{r:?}");
        }
        for r in [
            "++", "--;", "->foo", "-> $x", "**2", ".abs", "[0]", "(1)", "<a>", "{a}", "i", "\\ .x",
            " .abs", ":exists", "\u{b2}", "\u{bb}.x", "!foo",
        ] {
            assert!(!no_postfix_at(r), "{r:?}");
        }
    }

    #[test]
    fn a_declared_first_byte_is_kept() {
        let starts = DeclaredFirstBytes::new();
        assert!(!starts.may_start("!x"));
        starts.note("!");
        starts.note("\u{221a}");
        assert!(starts.may_start("!x") && starts.may_start("\u{221a}4"));
        assert!(!starts.may_start("+x") && !starts.may_start("a") && !starts.may_start(""));
        starts.note("");
        assert!(starts.may_start("+x") && starts.may_start("a"));
    }
}
