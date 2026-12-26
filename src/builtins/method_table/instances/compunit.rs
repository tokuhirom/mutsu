//! `CompUnit`'s and `CompUnit::Handle`'s rows (ADR-11276 §9.117, #11002).
//!
//! Each class has an opaque dispatch shape (`DispatchShape::is_opaque`), so
//! every call entry reaches the rows through the table. A `CompUnit` (from a repository's `need`,
//! `load` or `resolve`) carries its accessors as attributes; a handle of a
//! loaded unit carries the unit's name (`unit-name`) and, for an
//! `Installation` repository, the symbols the unit loaded
//! (`globalish-symbols`), kept hidden until `merge-symbols`.

use super::super::{Handler, MethodRow, Named, RowFlags};
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

type Answer = Option<Result<Value, RuntimeError>>;

/// A row of `$owner` reached through its owner.
macro_rules! row {
    ($owner:literal, $name:literal, $handler:expr) => {
        MethodRow {
            owner: $owner,
            name: $name,
            arity: 0,
            handler: $handler,
            flags: RowFlags::NONE,
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    row!(
        "CompUnit::Handle",
        "export-package",
        Handler::Interp(export_package)
    ),
    row!(
        "CompUnit::Handle",
        "export-how-package",
        Handler::Interp(export_how_package)
    ),
    row!(
        "CompUnit::Handle",
        "globalish-package",
        Handler::Interp(globalish_package)
    ),
    row!("CompUnit::Handle", "unit", Handler::Interp(unit_pad)),
    row!(
        "CompUnit::Handle",
        "export-sub",
        Handler::Interp(export_sub)
    ),
    row!("CompUnit", "short-name", Handler::Narrow(short_name)),
    row!("CompUnit", "Str", Handler::Narrow(short_name)),
    row!("CompUnit", "gist", Handler::Narrow(short_name)),
    row!("CompUnit", "version", Handler::Narrow(version)),
    row!("CompUnit", "api", Handler::Narrow(api)),
    row!("CompUnit", "auth", Handler::Narrow(auth)),
    row!("CompUnit", "from", Handler::Narrow(from)),
    row!("CompUnit", "repo", Handler::Narrow(repo)),
    row!("CompUnit", "repo-id", Handler::Narrow(repo_id)),
    row!("CompUnit", "distribution", Handler::Narrow(distribution)),
    row!("CompUnit", "precompiled", Handler::Narrow(precompiled)),
    // `CompUnit.unit` is its handle's pad (`$!handle.unit`).
    row!("CompUnit", "unit", Handler::Interp(compunit_unit)),
    // A new `CompUnit::Handle` each call: an identity of its own.
    MethodRow {
        owner: "CompUnit",
        name: "handle",
        arity: 0,
        handler: Handler::Narrow(handle),
        flags: RowFlags::RANDOM,
        named: &[],
    },
];

/// The attribute `key` of the instance, `None` inside when it was not set.
// Cost: O(1).
fn attr(target: &Value, key: &str) -> Option<Option<Value>> {
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    Some(attributes.as_map().get(key).cloned())
}

/// `.short-name`, and `.Str`/`.gist`, which render it.
// Cost: O(1).
fn short_name(target: &Value, _args: &[Value]) -> Answer {
    Some(Ok(attr(target, "short-name")?.unwrap_or(Value::NIL)))
}

/// `.version`: the `Version` type object when the unit has none.
// Cost: O(1).
fn version(target: &Value, _args: &[Value]) -> Answer {
    Some(Ok(
        attr(target, "version")?.unwrap_or_else(|| Value::package(crate::sym!("Version")))
    ))
}

/// `.api`: the `Version` type object when the unit has none.
// Cost: O(1).
fn api(target: &Value, _args: &[Value]) -> Answer {
    Some(Ok(
        attr(target, "api")?.unwrap_or_else(|| Value::package(crate::sym!("Version")))
    ))
}

/// `.auth`: the `Str` type object when the unit has none.
// Cost: O(1).
fn auth(target: &Value, _args: &[Value]) -> Answer {
    Some(Ok(
        attr(target, "auth")?.unwrap_or_else(|| Value::package(crate::sym!("Str")))
    ))
}

/// `.from`: the language the unit is written in, `Perl6` by default.
// Cost: O(1).
fn from(target: &Value, _args: &[Value]) -> Answer {
    Some(Ok(
        attr(target, "from")?.unwrap_or_else(|| Value::str_from("Perl6"))
    ))
}

/// `.repo`.
// Cost: O(1).
fn repo(target: &Value, _args: &[Value]) -> Answer {
    Some(Ok(attr(target, "repo")?.unwrap_or(Value::NIL)))
}

/// `.repo-id`.
// Cost: O(1).
fn repo_id(target: &Value, _args: &[Value]) -> Answer {
    Some(Ok(attr(target, "repo-id")?.unwrap_or(Value::NIL)))
}

/// `.distribution`.
// Cost: O(1).
fn distribution(target: &Value, _args: &[Value]) -> Answer {
    Some(Ok(attr(target, "distribution")?.unwrap_or(Value::NIL)))
}

/// `.precompiled`.
// Cost: O(1).
fn precompiled(target: &Value, _args: &[Value]) -> Answer {
    Some(Ok(attr(target, "precompiled")?.unwrap_or(Value::FALSE)))
}

/// `.handle`: the handle a loaded unit carries; otherwise one naming the unit
/// (for `export-package`) and carrying the symbols it loaded, so they can later
/// be merged into `GLOBAL` through `merge-symbols`.
// Cost: O(1).
fn handle(target: &Value, _args: &[Value]) -> Answer {
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    let attributes = attributes.as_map();
    if let Some(handle) = attributes.get("handle") {
        return Some(Ok(handle.clone()));
    }
    let mut handle_attrs = std::collections::HashMap::new();
    if let Some(syms) = attributes.get("globalish-symbols") {
        handle_attrs.insert("globalish-symbols".to_string(), syms.clone());
    }
    // A second unit of one module name has a unit name of its own.
    if let Some(name) = attributes
        .get("unit-name")
        .or_else(|| attributes.get("short-name"))
    {
        handle_attrs.insert("unit-name".to_string(), name.clone());
    }
    Some(Ok(Value::make_instance(
        crate::sym!("CompUnit::Handle"),
        handle_attrs,
    )))
}

/// The unit of a handle built over a `Stash` (`CompUnit::Handle.from-unit`).
// Cost: O(1).
fn stash_unit(target: &Value) -> Option<Value> {
    let unit = attr(target, "unit")??;
    match unit.view() {
        ValueView::Instance { class_name, .. } if class_name.as_str() == "Stash" => Some(unit),
        _ => None,
    }
}

/// The `.WHO` of the package a stash unit binds under `key` (`EXPORT`,
/// `EXPORTHOW`), `Nil` when it binds none.
// Cost: O(s), s = symbols in that package.
fn stash_unit_package_who(interp: &mut Interpreter, unit: &Value, key: &str) -> Value {
    let entry = Interpreter::stash_entries(unit)
        .into_iter()
        .find_map(|(k, v)| (k == key).then(|| v.deref_container()));
    match entry {
        Some(package) => match package.view() {
            ValueView::Package(name) => interp.package_stash_value(name.as_str()),
            _ => Value::NIL,
        },
        None => Value::NIL,
    }
}

/// `CompUnit::Handle.export-package`: the unit's `EXPORT` stash, a `Stash` of
/// the `EXPORT::<tag>` packages.
// Cost: O(s), s = symbols in the unit's `EXPORT` package.
fn export_package(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Answer {
    if let Some(unit) = stash_unit(target) {
        return Some(Ok(stash_unit_package_who(interp, &unit, "EXPORT")));
    }
    let unit = attr(target, "unit-name")?.map(|v| v.to_string_value())?;
    Some(Ok(interp.package_stash_value(&format!("{unit}::EXPORT"))))
}

/// `CompUnit::Handle.export-how-package`: the unit's `EXPORTHOW` stash (its
/// `DECLARE` / `SUPERSEDE` packages), or `Nil` when the unit declares none.
// Cost: O(s), s = symbols in the unit's `EXPORTHOW` package.
fn export_how_package(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Answer {
    if let Some(unit) = stash_unit(target) {
        return Some(Ok(stash_unit_package_who(interp, &unit, "EXPORTHOW")));
    }
    let unit = attr(target, "unit-name")?.map(|v| v.to_string_value())?;
    Some(Ok(interp
        .exporthow_stash_of_unit(&unit)
        .unwrap_or(Value::NIL)))
}

/// `CompUnit::Handle.globalish-package`: the package the unit's symbols were
/// loaded into (`Interpreter::make_globalish_package`).
// Cost: O(1).
fn globalish_package(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Answer {
    // A unit built over a stash contributes the stash itself.
    if let Some(unit) = stash_unit(target) {
        return Some(Ok(unit));
    }
    if let Some(Some(unit)) = attr(target, "unit-name")
        && let Some(globalish) = interp.second_unit_globalish(&unit.to_string_value())
    {
        return Some(Ok(globalish));
    }
    let symbols = attr(target, "globalish-symbols")?;
    // The loaded units' merged stash lists their routines (ADR-21203).
    interp.materialize_all_pending();
    let package = interp.make_globalish_package(symbols.as_ref());
    let package = if symbols.is_none() {
        interp.first_unit_globalish(package)
    } else {
        package
    };
    // A file-system unit's GLOBAL is the program's: the stash also names the
    // unit, so merging it publishes that unit's symbols (`merge_module_globalish`).
    if symbols.is_none()
        && let Some(Some(unit)) = attr(target, "unit-name")
        && let ValueView::Instance { attributes, .. } = package.view()
    {
        attributes.insert("globalish-module", unit);
    }
    Some(Ok(package))
}

/// `CompUnit::Handle.unit`: the unit's lexical pad. A handle built over a pad
/// (`CompUnit::Handle.new($pad)`) answers that pad; the handle of a loaded unit
/// answers the pad built for it (`Interpreter::loaded_unit_pad`).
// Cost: O(1) once built; the first ask is `loaded_unit_pad`'s.
fn unit_pad(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Answer {
    if let Some(Some(pad)) = attr(target, "unit") {
        // The pad is a lexpad (`nqp::iterator` / `nqp::atkey` take it); a
        // `Hash` a unit was built over answers a lexpad of its entries.
        return Some(Ok(match pad.view() {
            ValueView::Hash(data) => Interpreter::lexical_pad_value(data.map.clone()),
            _ => pad,
        }));
    }
    let unit = attr(target, "unit-name")?.map(|v| v.to_string_value())?;
    Some(Ok(interp.loaded_unit_pad(&unit)))
}

/// `CompUnit::Handle.export-sub`: the unit's `sub EXPORT` hook, `Nil` when it
/// declares none. A handle over a pad answers the pad's `&EXPORT`.
// Cost: O(1).
fn export_sub(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Answer {
    if let Some(unit) = stash_unit(target) {
        let hook = Interpreter::stash_entries(&unit)
            .into_iter()
            .find_map(|(k, v)| (k == "&EXPORT").then_some(v));
        return Some(Ok(hook.unwrap_or(Value::NIL)));
    }
    if let Some(Some(pad)) = attr(target, "unit") {
        return Some(Ok(pad.hash_get_str("&EXPORT").unwrap_or(Value::NIL)));
    }
    let unit = attr(target, "unit-name")?.map(|v| v.to_string_value())?;
    // The hook the unit's body declared, kept by the load.
    let hooks = interp
        .module
        .world
        .module_export_hooks
        .read()
        .get(&unit)
        .cloned();
    Some(Ok(match hooks.as_deref() {
        None | Some([]) => Value::NIL,
        Some([hook]) => interp.sub_value_from_function_def((**hook).clone()),
        Some(candidates) => interp.sub_value_from_multi_candidates("EXPORT", candidates.to_vec()),
    }))
}

/// `CompUnit.unit`: the pad of the unit's handle (`CompUnit::Util::unit-to-hash`
/// is handed a `CompUnit` and asks it directly).
// Cost: as `unit_pad`.
fn compunit_unit(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    named: Named<'_>,
) -> Answer {
    let handle = handle(target, args)?.ok()?;
    unit_pad(interp, &handle, args, named)
}
