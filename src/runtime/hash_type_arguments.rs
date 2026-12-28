//! The type arguments `Hash.^parameterize` takes, as rakudo reads them.

use crate::ast::hash_type_arguments::{default_of, is_plain_key};
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value, ValueView};

/// The arguments `Hash[...]` and `Hash.^parameterize(...)` name their type
/// with. No argument at all is the plain `Hash`, which `Hash[Mu,Str(),Any]` is.
// Cost: O(a + n), a = arguments, n = the length of their names.
pub(crate) fn canonical_hash_arguments(mut args: Vec<Value>) -> Result<Vec<Value>, RuntimeError> {
    if args.len() > 3 {
        return Err(RuntimeError::new(format!(
            "Too many positionals passed; expected 3 to 5 arguments but got {}",
            args.len() + 2
        )));
    }
    if let Some(key) = args.get_mut(1)
        && let Some(keys) = dimension_keys(key)
    {
        *key = keys;
    }
    let named = |arg: Option<&Value>, name: &str| {
        arg.and_then(Value::package_symbol)
            .is_some_and(|symbol| symbol.as_str() == name)
    };
    let plain_key = args
        .get(1)
        .and_then(Value::package_symbol)
        .is_some_and(|key| is_plain_key(key.as_str()));
    let default = if args.len() == 3 { args.pop() } else { None };
    if let Some(default) = default {
        let own = args
            .first()
            .and_then(Value::package_symbol)
            .is_some_and(|of| named(Some(&default), default_of(of.as_str())));
        if plain_key && named(args.first(), "Mu") && named(Some(&default), "Any") {
            return Ok(Vec::new());
        }
        if !own {
            // A value stands for its type in the name.
            args.push(match default.view() {
                ValueView::Package(_) | ValueView::ParametricRole { .. } => default,
                _ => Value::package(Symbol::intern(&crate::value::types::what_type_name(
                    &default,
                ))),
            });
            return Ok(args);
        }
    }
    if plain_key {
        args.truncate(1);
    }
    Ok(args)
}

/// The key types of a hash of several dimensions, `(Str,Int)`, spelled as the
/// type of `my %h{Str;Int}` spells them. `None` when `key` is no list of types.
// Cost: O(k), k = the length of the types' names.
fn dimension_keys(key: &Value) -> Option<Value> {
    let key = key.deref_container();
    let items = key.as_list_items()?;
    let names = items
        .iter()
        .map(|item| Some(item.deref_container().package_symbol()?.as_str()))
        .collect::<Option<Vec<_>>>()?;
    (!names.is_empty()).then(|| Value::package(Symbol::intern(&format!("({})", names.join(",")))))
}
