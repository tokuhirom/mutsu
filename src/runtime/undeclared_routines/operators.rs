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

/// Whether the routine of the metaoperator `name` takes a capture: rakudo
/// makes one of `|args` for `&infix:<R+>`, `&infix:<!eq>`, `&infix:<»+«>` and
/// `&prefix:<[+]>`, not for `&infix:<+=>` or `&prefix:<-«>`. A declared
/// operator whose name only starts that way is the caller's to rule out.
// Cost: as `bases`.
pub(crate) fn takes_any_arguments(name: &str) -> bool {
    match split(name) {
        Some(("infix", symbol)) => {
            !in_setting(name)
                && (symbol.starts_with(['R', 'Z', 'X', 'S', '!', '»', '«'])
                    || symbol.starts_with(">>")
                    || symbol.starts_with("<<"))
                && !bases(name).is_empty()
        }
        Some(("prefix", symbol)) => bracketed(symbol).is_some(),
        _ => false,
    }
}

/// The operators `name` can be made of, itself not included: `infix:<xy>` of
/// `infix:<RZxy>`, `prefix:<[xy]>` and `infix:<»xy»>`, `prefix:<neg>` of
/// `prefix:<neg«>`. Which of them exist is not looked at, so a name that only
/// starts like a metaoperator has some too.
// Cost: O(n * l), n = length of the name, l = its layers of metaoperators.
pub(crate) fn bases(name: &str) -> Vec<String> {
    const HYPER: [&str; 4] = ["»", "«", ">>", "<<"];
    let mut found = Vec::new();
    let Some((mut category, mut symbol)) = split(name) else {
        return found;
    };
    loop {
        let inner = match category {
            "infix" => symbol
                .strip_prefix(['R', 'Z', 'X', 'S', '!'])
                .or_else(|| bracketed(symbol))
                .or_else(|| {
                    let inner = HYPER.iter().find_map(|mark| symbol.strip_prefix(mark))?;
                    HYPER.iter().find_map(|mark| inner.strip_suffix(mark))
                })
                .or_else(|| symbol.strip_suffix('=')),
            "prefix" => match bracketed(symbol) {
                Some(base) => {
                    category = "infix";
                    Some(base.strip_prefix('\\').unwrap_or(base))
                }
                None => HYPER.iter().find_map(|mark| symbol.strip_suffix(mark)),
            },
            "postfix" => HYPER.iter().find_map(|mark| symbol.strip_prefix(mark)),
            _ => None,
        };
        match inner {
            Some(inner) if !inner.is_empty() => symbol = inner,
            _ => return found,
        }
        found.push([category, ":<", symbol, ">"].concat());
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
