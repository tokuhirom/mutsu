//! The runtime side of a slang activation list: `$?LANG`'s language object,
//! the flat value form its `activations` attribute holds, and a `use`
//! argument read from a value (ADR-21905 slice 6b). The parser names only the
//! plain data (`slang_link::SlangUseSpec`); the host builds the objects.

use crate::ast::HostValue;
use crate::slang_link::{COMP_LANG_CLASS, LANG_ACTIVATIONS_ATTR, SlangUseArg, SlangUseSpec};
use crate::symbol::Symbol;
use crate::value::HostValueExt;
use crate::value::{Value, ValueView};

/// The runtime side of [`SlangUseArg`] (ADR-21905 slice 8: the syntax crate
/// cannot carry these inherent methods).
pub(crate) trait SlangUseArgExt: Sized {
    fn from_value(value: &Value) -> Option<Self>;
}

impl SlangUseArgExt for SlangUseArg {
    /// The argument for a value, or `None` when it is not a plain string,
    /// number or boolean.
    // Cost: O(n), n = length of a string value.
    fn from_value(value: &Value) -> Option<Self> {
        Some(match value.view() {
            ValueView::Str(s) => SlangUseArg::Str(s.to_string()),
            ValueView::Int(n) => SlangUseArg::Int(n),
            ValueView::Num(f) => SlangUseArg::Num(f),
            ValueView::Bool(b) => SlangUseArg::Bool(b),
            _ => return None,
        })
    }
}

/// The language object `$?LANG` is where `activations` are in force: what the
/// host factory makes for the parser.
// Cost: O(a), a = activations and their arguments.
pub(crate) fn comp_lang_object(activations: &[SlangUseSpec]) -> HostValue {
    let mut attrs = std::collections::HashMap::new();
    attrs.insert(
        LANG_ACTIVATIONS_ATTR.to_string(),
        Value::array(encode_slang_activations(activations)),
    );
    HostValue::new(Value::make_instance(Symbol::intern(COMP_LANG_CLASS), attrs))
}

/// The flat literal form of an activation list: per activation the module
/// name and its argument count (`-1` for none), then per argument a tag
/// (`s`/`i`/`n`/`b`, or `r` for a routine) and its value (a routine's name and
/// declaration text).
// Cost: O(a), a = activations and their arguments.
pub(crate) fn encode_slang_activations(activations: &[SlangUseSpec]) -> Vec<Value> {
    let mut out = Vec::new();
    for (module, args) in activations {
        out.push(Value::str(module.clone()));
        out.push(Value::int(args.as_ref().map_or(-1, |a| a.len() as i64)));
        for arg in args.iter().flatten() {
            match arg {
                SlangUseArg::Str(s) => out.extend([Value::str_from("s"), Value::str(s.clone())]),
                SlangUseArg::Int(n) => out.extend([Value::str_from("i"), Value::int(*n)]),
                SlangUseArg::Num(f) => out.extend([Value::str_from("n"), Value::num(*f)]),
                SlangUseArg::Bool(b) => out.extend([Value::str_from("b"), Value::truth(*b)]),
                SlangUseArg::Routine { name, source } => out.extend([
                    Value::str_from("r"),
                    Value::str(name.clone()),
                    Value::str(source.clone()),
                ]),
            }
        }
    }
    out
}

/// The activation list [`encode_slang_activations`] flattened, or as much of
/// it as is well formed.
// Cost: O(v), v = values.
pub(crate) fn decode_slang_activations(values: &[Value]) -> Vec<SlangUseSpec> {
    let mut out = Vec::new();
    let mut it = values.iter().map(Value::view);
    while let Some(ValueView::Str(module)) = it.next() {
        let Some(ValueView::Int(count)) = it.next() else {
            break;
        };
        let mut args = (count >= 0).then(Vec::new);
        for _ in 0..count.max(0) {
            let arg = match (it.next(), it.next()) {
                (Some(ValueView::Str(tag)), Some(value)) => match (tag.as_str(), value) {
                    ("s", ValueView::Str(s)) => SlangUseArg::Str(s.to_string()),
                    ("i", ValueView::Int(n)) => SlangUseArg::Int(n),
                    ("n", ValueView::Num(f)) => SlangUseArg::Num(f),
                    ("b", ValueView::Bool(b)) => SlangUseArg::Bool(b),
                    ("r", ValueView::Str(name)) => match it.next() {
                        Some(ValueView::Str(source)) => SlangUseArg::Routine {
                            name: name.to_string(),
                            source: source.to_string(),
                        },
                        _ => return out,
                    },
                    _ => return out,
                },
                _ => return out,
            };
            if let Some(args) = args.as_mut() {
                args.push(arg);
            }
        }
        out.push((module.to_string(), args));
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn activation_lists_round_trip() {
        let list = vec![
            ("Slang::A".to_string(), None),
            (
                "Slang::B".to_string(),
                Some(vec![
                    SlangUseArg::Str("x".to_string()),
                    SlangUseArg::Int(3),
                    SlangUseArg::Bool(true),
                    SlangUseArg::Routine {
                        name: "f".to_string(),
                        source: "sub f { }".to_string(),
                    },
                ]),
            ),
            ("Slang::C".to_string(), Some(Vec::new())),
        ];
        assert_eq!(
            decode_slang_activations(&encode_slang_activations(&list)),
            list
        );
    }
}
