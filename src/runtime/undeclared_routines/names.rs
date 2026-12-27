//! Name helpers and static tables for the undeclared-routine check.

/// A declared name with its sigil and twigil removed.
pub(crate) fn bare_name(name: &str) -> &str {
    let bare = name.strip_prefix('\\').unwrap_or(name);
    bare.strip_prefix(['$', '@', '%', '&'])
        .unwrap_or(bare)
        .trim_start_matches(['!', '.', '*', '^', ':'])
}

/// The bare term a `term:<x>` routine declares.
pub(super) fn term_name(bare: &str) -> Option<&str> {
    bare.strip_prefix("term:<")
        .and_then(|s| s.strip_suffix('>'))
}

/// The category and the symbol of an operator's name (`infix:<foo>`).
// Cost: O(1), the categories are fixed.
pub(super) fn operator_parts(name: &str) -> Option<(&str, &str)> {
    [
        "infix",
        "prefix",
        "postfix",
        "circumfix",
        "postcircumfix",
        "term",
        "trait_mod",
    ]
        .into_iter()
        .find_map(|category| {
            let symbol = name
                .strip_prefix(category)?
                .strip_prefix(":<")?
                .strip_suffix('>')?;
            Some((category, symbol))
        })
}

/// Whether the unit's own declarations are not needed to explain `&name` for
/// the operator `name`: rakudo's setting has it, or it is spelled as a meta
/// operator, whose base may be any operator in scope (`&infix:<R->`,
/// `&infix:<Zfoo>`, `&prefix:<[+]>`).
// Cost: O(log n + l), n = the setting's routines, l = length of the name.
pub(super) fn is_known_operator(name: &str) -> bool {
    use crate::runtime::setting_routine_names::is_setting_routine;
    let Some((category, symbol)) = operator_parts(name) else {
        return false;
    };
    if is_setting_routine(name) || is_setting_routine(&format!("{category}:«{symbol}»")) {
        return true;
    }
    let hyper = ['«', '»'].iter().any(|mark| symbol.contains(*mark))
        || symbol.contains("<<")
        || symbol.contains(">>");
    let meta_infix = category == "infix"
        && symbol.chars().nth(1).is_some()
        && (symbol.starts_with(['R', 'X', 'Z', 'S', '!']) || symbol.ends_with('='))
        && !matches!(symbol, ":=" | "::=" | ".=");
    hyper || meta_infix || symbol.starts_with('[') && category != "circumfix"
}

/// Whether a declared variable name is a sigilless term (`my \x`, `constant x`).
pub(super) fn is_term_decl(name: &str) -> bool {
    let bare = name.strip_prefix('\\').unwrap_or(name);
    !bare.is_empty() && !bare.starts_with(['$', '@', '%', '&'])
}

/// Core *term* constants: names that resolve to a value in CORE but are not
/// routines. Calling one of them is not the same error as calling a name
/// nobody declared — the symbol exists, it just does not exist under the `&`
/// sigil — so rakudo answers `X::Undeclared` naming `&e` ("Variable '&e' is
/// not declared") where an entirely unknown `zzz()` gets the CHECK-time
/// `X::Undeclared::Symbols`. The two classes are unrelated (`X::Comp` is a
/// role, not a superclass), so `throws-like 'e()', X::Undeclared` sees the
/// difference.
///
/// `now`, `time` and `rand` are deliberately absent: they are real routines.
pub(crate) const CORE_TERM_CONSTANTS: &[&str] =
    &["e", "i", "pi", "tau", "Inf", "NaN", "True", "False"];

/// Native (lowercase) type names that may appear in call position as
/// coercions/constructors (`int8(...)`) without being routine declarations.
pub(super) const NATIVE_TYPE_NAMES: &[&str] = &[
    "int",
    "int8",
    "int16",
    "int32",
    "int64",
    "uint",
    "uint8",
    "uint16",
    "uint32",
    "uint64",
    "num",
    "num32",
    "num64",
    "str",
    "bool",
    "byte",
    "atomicint",
    "complex",
    "size_t",
    "ssize_t",
    "long",
    "ulong",
    "longlong",
    "ulonglong",
    "buf8",
    "buf16",
    "buf32",
    "buf64",
    "blob8",
    "blob16",
    "blob32",
    "blob64",
    "utf8",
    "array",
];

/// Callables the compiler special-cases into dedicated opcodes, so they never
/// reach the runtime function-dispatch tables (`is_builtin_function` /
/// `EVAL_KNOWN_ROUTINE_NAMES` don't list them all).
pub(super) const COMPILER_SPECIAL_CALL_NAMES: &[&str] = &[
    "cas",
    "atomic-assign",
    "atomic-fetch",
    "atomic-fetch-add",
    "atomic-add-fetch",
    "atomic-fetch-sub",
    "atomic-sub-fetch",
    "atomic-fetch-inc",
    "atomic-inc-fetch",
    "atomic-fetch-dec",
    "atomic-dec-fetch",
    "done",
    "temp",
];
