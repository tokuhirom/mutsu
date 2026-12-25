//! Which `infix:<...>` names rakudo declares as a *routine*, and which it does
//! not.
//!
//! This is the classification [#8006](https://github.com/tokuhirom/mutsu/issues/8006)
//! asked for, and the half of it that lives outside
//! `crate::runtime::native_infix_dispatch`'s type tables. mutsu used to treat every
//! core infix as an extendable `multi`: a user candidate joined the operator's
//! candidate set, and when no user candidate matched, the builtin still
//! answered. That is right for the operators rakudo really does declare
//! ([ADR-0071](../../docs/adr/0071-native-operators-are-dispatch-candidates.md):
//! `multi infix:<+>(Q, Q)` leaves `1 + 2` working), and wrong for the ones it
//! does not declare at all.
//!
//! `infix:<cross>` is the case that surfaced it. rakudo has a core `sub cross`
//! list operator, but **no** `&infix:<cross>` — `(1,2) cross (3,4)` is
//! "Two terms in a row" there. mutsu spells it as an infix as a convenience,
//! reaching the core `sub` of the same *bare* name through
//! `call_infix_fallback`'s last-resort call. So declaring
//! `multi infix:<cross>(Q, Q)` installs a *fresh lexical routine* with nothing
//! behind it: a call its candidates do not accept is `X::Multi::NoMatch`, not a
//! silent fall-through to the list operator.
//!
//! The table below is vendored from rakudo itself — every `&infix:<...>` key of
//! the `CORE::` package, measured on rakudo 2026.07 with
//!
//! ```raku
//! CORE::.keys.grep(*.starts-with("&infix:"))
//! ```
//!
//! It is sorted in byte order so [`rakudo_declares_infix`] can binary-search it.
//! A name missing from it is one a user declaration shadows outright; that
//! includes the list-operator spellings mutsu adds (`cross`, `zip`,
//! `roundrobin`, `sum`, `flat`, ...) and every purely user-defined operator
//! (`infix:<@@>`), which is exactly right — rakudo has no core candidate for
//! those either.
//!
//! Operators that rakudo implements as *syntax* rather than as a routine
//! (`ff`/`fff`, the `R`/`X`/`Z`/hyper metaop modifiers) never reach this
//! classification: they have their own opcodes.

/// Every `&infix:<...>` rakudo's `CORE::` declares, in byte order.
const RAKUDO_CORE_INFIX_NAMES: &[&str] = &[
    "!=",
    "!~~",
    "%",
    "%%",
    "&",
    "&&",
    "(&)",
    "(+)",
    "(-)",
    "(.)",
    "(<)",
    "(<+)",
    "(<=)",
    "(==)",
    "(>)",
    "(>+)",
    "(>=)",
    "(^)",
    "(cont)",
    "(elem)",
    "(|)",
    "*",
    "**",
    "+",
    "+&",
    "+<",
    "+>",
    "+^",
    "+|",
    ",",
    "-",
    "..",
    "...",
    "...^",
    "..^",
    "/",
    "//",
    "<",
    "<=",
    "<=>",
    "=",
    "=:=",
    "==",
    "===",
    "=>",
    "=~",
    "=~=",
    ">",
    ">=",
    "?&",
    "?^",
    "?|",
    "X",
    "Z",
    "^",
    "^..",
    "^...",
    "^...^",
    "^..^",
    "^^",
    "^…",
    "^…^",
    "after",
    "and",
    "andthen",
    "before",
    "but",
    "cmp",
    "coll",
    "div",
    "does",
    "eq",
    "eqv",
    "gcd",
    "ge",
    "gt",
    "lcm",
    "le",
    "leg",
    "lt",
    "max",
    "min",
    "minmax",
    "mod",
    "ne",
    "notandthen",
    "o",
    "or",
    "orelse",
    "unicmp",
    "x",
    "xor",
    "xx",
    "|",
    "||",
    "~",
    "~&",
    "~<",
    "~>",
    "~^",
    "~|",
    "~~",
    "×",
    "÷",
    "…",
    "…^",
    "⇒",
    "∈",
    "∉",
    "∊",
    "∋",
    "∌",
    "∍",
    "−",
    "∖",
    "∘",
    "∩",
    "∪",
    "≅",
    "≠",
    "≡",
    "≢",
    "≤",
    "≥",
    "≼",
    "≽",
    "⊂",
    "⊃",
    "⊄",
    "⊅",
    "⊆",
    "⊇",
    "⊈",
    "⊉",
    "⊍",
    "⊎",
    "⊖",
    "⚛+=",
    "⚛-=",
    "⚛=",
    "⚛−=",
    "⩵",
    "⩶",
];

/// Does rakudo declare `&infix:<op>`? `op` is the bare operator name, without
/// the `infix:<...>` wrapper.
///
/// `false` means the operator has no core candidate set: whatever mutsu answers
/// for it natively is a convenience over a core routine of another name, so a
/// user `infix:<op>` declaration replaces it outright.
pub fn rakudo_declares_infix(op: &str) -> bool {
    RAKUDO_CORE_INFIX_NAMES.binary_search(&op).is_ok()
}

/// Whether a user routine named `name` (`infix:<...>`) may answer for an
/// operator the compiler emits its own op for: a core operator, one of its
/// Unicode or meta spellings (`×`, `Z+`), or its negated or assigning form
/// (`!eq`, `+=`). `false` proves that no compiled operator reaches the routine
/// (`infix:<+++>`, `infix:<foo>`): only a call by that new name does.
// Cost: O(log k + m), k = the core infix names, m = the bytes of `name`.
pub fn infix_routine_may_answer_core_op(name: &str) -> bool {
    let Some(op) = name
        .strip_prefix("infix:<")
        .and_then(|rest| rest.strip_suffix('>'))
    else {
        return true;
    };
    let core = |op: &str| rakudo_declares_infix(op) || crate::op_names::is_builtin_infix(op);
    let negated = op.strip_prefix('!').unwrap_or(op);
    let assigned = negated.strip_suffix('=').unwrap_or(negated);
    core(op) || core(negated) || core(assigned)
}

/// The longest symbolic (non-word) operator rakudo declares as an infix that
/// `input` starts with (`<=>` before `<=`, `=~=` before `=~`). The plain `=`
/// and the atomic `⚛` assignments are not metaoperator bases and never match.
// Cost: O(log k + m), k = the number of core infix names, m = those that share
// `input`'s first byte. The parser asks this after every term.
pub fn longest_core_symbolic_infix(input: &str) -> Option<&'static str> {
    // A name `input` starts with has `input`'s first character, so that one
    // character settles whether the name is a word or an atomic operator.
    let first = input.chars().next()?;
    if first.is_alphanumeric() || first == '_' || first == '\u{269B}' {
        return None;
    }
    let byte = input.as_bytes()[0];
    let from = RAKUDO_CORE_INFIX_NAMES.partition_point(|op| op.as_bytes()[0] < byte);
    RAKUDO_CORE_INFIX_NAMES[from..]
        .iter()
        .copied()
        .take_while(|op| op.as_bytes()[0] == byte)
        .filter(|op| *op != "=" && input.starts_with(op))
        .max_by_key(|op| op.len())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn core_infix_name_table_is_sorted_for_binary_search() {
        assert!(
            RAKUDO_CORE_INFIX_NAMES.windows(2).all(|w| w[0] < w[1]),
            "RAKUDO_CORE_INFIX_NAMES must be sorted in byte order and free of duplicates"
        );
    }

    /// The lookup agrees with a scan of the whole table.
    #[test]
    fn the_longest_symbolic_infix_is_the_one_a_full_scan_finds() {
        let scan = |input: &str| {
            RAKUDO_CORE_INFIX_NAMES
                .iter()
                .copied()
                .filter(|op| {
                    !op.starts_with(|c: char| c.is_alphanumeric() || c == '_')
                        && *op != "="
                        && !op.starts_with('\u{269B}')
                        && input.starts_with(op)
                })
                .max_by_key(|op| op.len())
        };
        let tails = ["", " 2", "=", "=~=", ">", "x", "\u{2264}"];
        let others = ["", "3", "_", ")", "\u{e9}", "\u{269B}=", "\u{1F600}"];
        for op in RAKUDO_CORE_INFIX_NAMES.iter().copied().chain(others) {
            for tail in tails {
                let input = format!("{op}{tail}");
                assert_eq!(longest_core_symbolic_infix(&input), scan(&input), "{input}");
            }
        }
    }

    #[test]
    fn operators_rakudo_declares_are_found() {
        for op in [
            "+", "-", "*", "~", "cmp", "minmax", "min", "max", "X", "Z", "eqv", "but",
        ] {
            assert!(rakudo_declares_infix(op), "rakudo declares infix:<{op}>");
        }
    }

    #[test]
    fn only_a_new_operator_name_leaves_the_core_operators_alone() {
        for name in [
            "infix:<+>",
            "infix:<×>",
            "infix:<+=>",
            "infix:<!eq>",
            "infix:<Z+>",
            "infix:<eq>",
            "infix:<=>",
            "infix:<<=>",
            "infix:<cmp>",
            "infix:«+»",
        ] {
            assert!(infix_routine_may_answer_core_op(name), "{name}");
        }
        for name in [
            "infix:<+++>",
            "infix:<foo>",
            "infix:<plus>",
            "infix:<~~~>",
            "infix:<=+=>",
        ] {
            assert!(!infix_routine_may_answer_core_op(name), "{name}");
        }
    }

    #[test]
    fn list_operator_spellings_are_not_core_infixes() {
        // `raku -e 'say (1,2) cross (3,4)'` is a syntax error: these are core
        // `sub`s, and mutsu's infix spelling of them is its own convenience.
        for op in [
            "cross",
            "zip",
            "roundrobin",
            "sum",
            "flat",
            "unique",
            "squish",
            "@@",
        ] {
            assert!(
                !rakudo_declares_infix(op),
                "rakudo has no infix:<{op}> routine"
            );
        }
    }
}
