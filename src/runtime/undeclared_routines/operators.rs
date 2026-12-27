//! Operator routines by name (`&infix:<+>`): which ones the setting has, and
//! which operator a metaoperator is made of.

use crate::builtins::rakudo_core_sub_names::CORE_SUB_NAMES;

/// The layers of metaoperators that are looked into: a name with more is
/// taken as an operator, for nobody writes it.
const MAX_LAYERS: u8 = 8;

/// The category and the symbol of an operator's name, in the spelling the
/// parser gives it (`infix:<<=>` is the operator `<=`) or rakudo's
/// (`infix:«<=»`).
// Cost: O(n), n = length of the name.
fn split(name: &str) -> Option<(&str, &str)> {
    let (category, symbol) = name.split_once(':')?;
    let symbol = match symbol.strip_prefix('«') {
        Some(symbol) => symbol.strip_suffix('»')?,
        None => symbol.strip_prefix('<')?.strip_suffix('>')?,
    };
    matches!(
        category,
        "infix" | "prefix" | "postfix" | "circumfix" | "postcircumfix" | "term" | "trait_mod"
    )
    .then_some((category, symbol))
}

/// Whether nothing can be behind `&name` unless a program declares an operator
/// of that very name: it is no operator of the setting, and no metaoperator
/// of whatever other operator there may be.
// Cost: as `is_made_of`.
pub(crate) fn needs_declaration(name: &str) -> bool {
    is_operator(name) && !is_made_of(name, &|base| base != name || in_setting(base))
}

/// Whether `name` is the name of an operator's routine (`infix:<+>`).
// Cost: O(n), n = length of the name.
pub(super) fn is_operator(name: &str) -> bool {
    split(name).is_some()
}

/// Whether `name` is an operator of the setting, or a metaoperator of one.
// Cost: as `is_made_of`.
pub(super) fn is_core_operator(name: &str) -> bool {
    is_operator(name) && is_made_of(name, &in_setting)
}

// Cost: O(log s), s = the setting's subs.
fn in_setting(name: &str) -> bool {
    name == "prefix:<//>" && crate::parser::current_language_version_starts_with("6.e")
        || CORE_SUB_NAMES.binary_search(&written(name)).is_ok()
}

/// Whether `name` is `known`, or a metaoperator of a known operator: rakudo
/// makes the routine of `&infix:<R->`, `&infix:<!eq>`, `&infix:<+=>` or
/// `&prefix:<[+]>` where it is named.
// Cost: O(2^MAX_LAYERS) calls of `known` at most; one or two for most names.
pub(super) fn is_made_of(name: &str, known: &dyn Fn(&str) -> bool) -> bool {
    made_of(name, known, MAX_LAYERS)
}

fn made_of(name: &str, known: &dyn Fn(&str) -> bool, layers: u8) -> bool {
    if known(name) || layers == 0 {
        return true;
    }
    let infix = |symbol: &str| {
        !symbol.is_empty() && made_of(&["infix:<", symbol, ">"].concat(), known, layers - 1)
    };
    match split(name) {
        Some(("infix", symbol)) => {
            // A hyper operator is not looked into.
            symbol.starts_with(['»', '«']) && symbol.ends_with(['»', '«'])
                || symbol.starts_with(">>") && symbol.len() > 2
                || symbol.starts_with("<<") && symbol.len() > 2
                || symbol.strip_prefix(['R', 'Z', 'X', 'S']).is_some_and(|base| {
                    infix(base) || bracketed(base).is_some_and(infix)
                })
                || symbol
                    .strip_prefix('!')
                    .is_some_and(|base| {
                        !base.starts_with('!')
                            && (infix(base) || bracketed(base).is_some_and(infix))
                    })
                // `+==` is no assignment by `+=`, `<==` is a feed and `.=` is
                // no routine.
                || symbol.strip_suffix('=').filter(|base| !matches!(*base, "<=" | ".")).is_some_and(|base| {
                    infix(base)
                        && (!base.ends_with('=') || known(&["infix:<", base, ">"].concat()))
                })
        }
        Some(("prefix", symbol)) => {
            symbol.ends_with(['»', '«'])
                || symbol.ends_with("<<")
                || bracketed(symbol)
                    .is_some_and(|base| infix(base) || base.strip_prefix('\\').is_some_and(infix))
        }
        Some(("postfix", symbol)) => symbol.starts_with(['»', '«']) || symbol.starts_with(">>"),
        _ => false,
    }
}

/// What is in the brackets of `[+]`.
// Cost: O(1).
fn bracketed(symbol: &str) -> Option<&str> {
    symbol.strip_prefix('[')?.strip_suffix(']')
}

/// `name` as rakudo writes it in a message: `infix:«<=»`, `infix:<+>`.
// Cost: O(n), n = length of the name.
pub(crate) fn written(name: &str) -> std::borrow::Cow<'_, str> {
    match split(name) {
        Some((category, symbol)) if symbol.contains(['<', '>']) => {
            [category, ":«", symbol, "»"].concat().into()
        }
        _ => name.into(),
    }
}

#[cfg(test)]
mod tests {
    use super::{is_core_operator, is_made_of, written};

    #[test]
    fn a_metaoperator_is_known_by_its_operator() {
        for name in [
            "infix:<+>", "infix:<<=>", "infix:<R->", "infix:<RZ+>", "infix:<X[+]>", "infix:<!eq>",
            "infix:<+=>", "infix:<!%%=>", "infix:<![!%%]>", "prefix:<[+]>", "prefix:<[\\+]>", "prefix:<[R-]>",
            "infix:<»+«>", "prefix:<-«>", "term:<now>", "postcircumfix:<[ ]>",
        ] {
            assert!(is_core_operator(name), "{name}");
        }
        for name in [
            "infix:<nosuch>", "infix:<ff>", "infix:<.=>", "trait_mod:<foo>", "infix:<:=>", "infix:<!!==>", "infix:<[+]>",
            "infix:<+==>", "infix:<<==>", "infix:<Rnosuch>", "prefix:<[nosuch]>", "postfix:<!>", "term:<pi>", "say",
        ] {
            assert!(!is_core_operator(name), "{name}");
        }
        assert!(is_made_of("infix:<Rxy>", &|name| name == "infix:<xy>"));
        let long = format!("infix:<{}+{}>", "R".repeat(60), "=".repeat(60));
        assert!(is_core_operator(&long));
    }

    #[test]
    fn angles_in_a_symbol_are_written_in_guillemets() {
        assert_eq!(written("infix:<<=:=>"), "infix:«<=:=»");
        assert_eq!(written("infix:<+>"), "infix:<+>");
    }
}
