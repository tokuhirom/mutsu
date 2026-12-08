//! Memoized base names for interned routine registry keys.

use crate::symbol::Symbol;

/// The base name of an interned registry key, derived once for that symbol.
/// Registry scans revisit the same keys on each module load, so callers that
/// already hold a `Symbol` should use this instead of scanning its text again.
// Cost: O(1) on a hit; O(n) once per symbol, n = key bytes.
pub(crate) fn function_key_base_sym(key: Symbol) -> Symbol {
    static BASE: crate::symbol::SymbolSymMemo = crate::symbol::SymbolSymMemo::new();
    BASE.get_with(key, |text| {
        let base = super::dispatch_resolve::function_key_base_name(text);
        if base.len() == text.len() {
            key
        } else {
            Symbol::intern(base)
        }
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn interned_key_base_matches_text_for_operator_and_package_shapes() {
        for key in [
            "foo",
            "GLOBAL::foo/2:Int",
            "GLOBAL::infix:</>/2",
            "A::B::term:<Foo::Bar>/1",
            "::foo",
            "",
        ] {
            let symbol = Symbol::intern(key);
            let expected = super::super::dispatch_resolve::function_key_base_name(key);
            assert_eq!(function_key_base_sym(symbol).as_str(), expected);
            assert_eq!(function_key_base_sym(symbol).as_str(), expected);
        }
    }
}
