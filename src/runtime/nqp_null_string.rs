//! What a string op of `nqp::` says about a null operand.

use super::*;

/// How MoarVM names the operation that `op` runs on its operand `at`, when
/// that operand is a string. `None` for a string that may be null and for an
/// operand of another kind.
// Cost: O(1).
fn string_operand(op: &str, at: usize) -> Option<&'static str> {
    Some(match (op, at) {
        ("chars", 0) => "chars",
        ("codes", 0) => "codes",
        ("concat", 0 | 1) => "concatenate",
        ("substr" | "replace", 0) => "substring",
        ("index", 0) => "index search target",
        ("index", 1) => "index search term",
        ("indexic", 1) => "index ignore case search term",
        ("rindex", 0) => "rindex search target",
        ("rindex", 1) => "rindex search term",
        ("iseq_s" | "isne_s", 0 | 1) => "equal",
        ("islt_s" | "isle_s" | "isgt_s" | "isge_s" | "cmp_s", 0 | 1) => "compare",
        ("eqat", 0 | 1) => "equal_at",
        ("ordat" | "ord" | "getcp_s", 0) => "grapheme_at",
        ("x", 0) => "repeat",
        ("split", 0) => "split separator",
        ("split", 1) => "split input",
        ("findcclass", 1) => "find_cclass",
        ("uc", 0) => "uc",
        ("lc", 0) => "lc",
        ("tc", 0) => "tc",
        ("fc", 0) => "fc",
        ("flip", 0) => "flip",
        ("escape", 0) => "escape",
        _ => return None,
    })
}

/// The error of the op `op` when a string among `args` is `nqp::null_s`.
// Cost: O(k), k = `args`.
#[inline]
pub(super) fn null_string_refusal(op: &str, args: &[Value]) -> Option<RuntimeError> {
    let at = args.iter().position(|arg| {
        arg.is_package_value() && super::box_native::is_null_string("a str", arg)
    })?;
    let operation = string_operand(op, at)?;
    Some(RuntimeError::new(format!(
        "{operation} requires a concrete string, but got null"
    )))
}
