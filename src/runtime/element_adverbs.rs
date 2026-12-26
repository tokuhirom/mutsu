//! The adverbs `:k`, `:kv`, `:p` and `:v` of `grep` and `first`, which say what
//! to answer for a match, and the `X::Adverb` a wrong set of them is.

use crate::runtime::methods_collection_ops::GrepAdverb;
use crate::value::{RuntimeError, Value, ValueView};

/// The arguments of a `grep` or `first`, taken apart.
pub(crate) struct ElementArgs {
    pub(crate) positional: Vec<Value>,
    /// `Err` holds the refusal of the adverbs: `grep` throws it, `first` fails
    /// with it.
    pub(crate) form: Result<GrepAdverb, RuntimeError>,
    /// `:end`, which only `first` knows.
    pub(crate) end: bool,
}

/// Take the arguments of `what` (`grep` or `first`) on a `source` apart.
// Cost: O(a), a = arguments; plus the length of the message of a refusal.
pub(crate) fn read_element_args(what: &str, source: &str, args: &[Value]) -> ElementArgs {
    let mut positional = Vec::with_capacity(args.len());
    let mut forms: Vec<(&'static str, bool)> = Vec::new();
    let mut unexpected: Vec<String> = Vec::new();
    let mut end = false;
    for arg in args {
        let ValueView::Pair(key, value) = arg.view() else {
            positional.push(arg.clone());
            continue;
        };
        match ["k", "kv", "p", "v"].into_iter().find(|name| key == *name) {
            Some(name) => {
                forms.retain(|(known, _)| *known != name);
                forms.push((name, value.truthy()));
            }
            None if key == "end" && what == "first" => end = value.truthy(),
            None => unexpected.push(key.to_string()),
        }
    }
    let form = match forms.as_slice() {
        [] if unexpected.is_empty() => Ok(GrepAdverb::V),
        [("v", false)] if unexpected.is_empty() => Err(if what == "first" {
            RuntimeError::new("Specified a negated :v adverb")
        } else {
            refused_adverbs(what, source, vec!["v".to_string()], Vec::new())
        }),
        [(name, chosen)] if unexpected.is_empty() => Ok(match *name {
            "k" if *chosen => GrepAdverb::K,
            "kv" if *chosen => GrepAdverb::Kv,
            "p" if *chosen => GrepAdverb::P,
            _ => GrepAdverb::V,
        }),
        _ => {
            let what = if end { "first :end" } else { what };
            let names = forms.iter().map(|(name, _)| name.to_string()).collect();
            Err(refused_adverbs(what, source, unexpected, names))
        }
    };
    ElementArgs {
        positional,
        form,
        end,
    }
}

/// The `X::Adverb` of the names `unexpected`, which `what` does not know, and
/// `nogo`, which it does not take together.
// Cost: O(n log n) in the names, plus the message's length.
fn refused_adverbs(
    what: &str,
    source: &str,
    mut unexpected: Vec<String>,
    mut nogo: Vec<String>,
) -> RuntimeError {
    unexpected.sort();
    nogo.sort();
    let quoted = |names: &[String]| {
        let names: Vec<String> = names.iter().map(|name| format!("'{name}'")).collect();
        names.join(", ")
    };
    let mut parts = Vec::new();
    match unexpected.as_slice() {
        [] => {}
        [name] => parts.push(format!("Unexpected adverb '{name}'")),
        names => parts.push(format!(
            "{} unexpected adverbs ({})",
            names.len(),
            quoted(names)
        )),
    }
    if !nogo.is_empty() {
        let first = if parts.is_empty() { 'U' } else { 'u' };
        parts.push(format!(
            "{first}nsupported combination of adverbs ({})",
            quoted(&nogo)
        ));
    }
    let message = crate::word_wrap::naive_word_wrap(
        &format!("{} passed to {what} on '{source}'.", parts.join(" and ")),
        72,
    );
    let list = |names: Vec<String>| Value::array(names.into_iter().map(Value::str).collect());
    let attrs = std::collections::HashMap::from([
        ("what".to_string(), Value::str(what.to_string())),
        ("source".to_string(), Value::str(source.to_string())),
        ("unexpected".to_string(), list(unexpected)),
        ("nogo".to_string(), list(nogo)),
        ("message".to_string(), Value::str(message.clone())),
    ]);
    let mut err = RuntimeError::new(message);
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::Adverb"),
        attrs,
    )));
    err
}
