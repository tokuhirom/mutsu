//! The rows of the objects the runtime mints (ADR-11276 §9.160):
//! `Routine::WrapHandle`, `HyperConfiguration`, `CallFrame` and
//! `Pod::Block::Declarator`.
//!
//! Each has an opaque dispatch shape (`DispatchShape::is_opaque`), as
//! `WalkList` does (§9.140), so every call entry reaches the rows through the
//! table.

use super::{Handler, MethodRow, RowFlags};
use crate::builtins::method_table::Named;
use crate::builtins::methods_0arg::raku_repr::raku_value;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

type Answer = Option<Result<Value, RuntimeError>>;

// Cost: O(1), one attribute lookup.
macro_rules! frame_accessor {
    ($name:literal) => {
        MethodRow {
            owner: "CallFrame",
            name: $name,
            arity: 0,
            handler: Handler::Narrow(|target, _| attribute(target, $name)),
            flags: RowFlags::NONE,
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    frame_accessor!("annotations"),
    frame_accessor!("code"),
    frame_accessor!("file"),
    frame_accessor!("line"),
    frame_accessor!("my"),
    MethodRow {
        owner: "Routine::WrapHandle",
        name: "restore",
        arity: 0,
        handler: Handler::Interp(|interp, target, _, _| restore(interp, target)),
        flags: RowFlags::NONE,
        named: &[],
    },
    // `HyperConfiguration.new(:batch, :degree)` (#18709): rakudo's default
    // constructor over `has int $.batch; has Int $.degree`.
    MethodRow {
        owner: "HyperConfiguration",
        name: "new",
        arity: 0,
        handler: Handler::Named(hyper_configuration_new),
        flags: RowFlags::OWNER_ONLY
            .or(RowFlags::TYPE_OBJECT_OK)
            .or(RowFlags::CLASS_METHOD),
        named: &["batch", "degree"],
    },
    MethodRow {
        owner: "HyperConfiguration",
        name: "batch",
        arity: 0,
        handler: Handler::Narrow(|target, _| attribute(target, "batch")),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "HyperConfiguration",
        name: "degree",
        arity: 0,
        handler: Handler::Narrow(|target, _| attribute(target, "degree")),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "Pod::Block::Declarator",
        name: "_add_leading",
        arity: 1,
        handler: Handler::Narrow(|target, args| add_declarator_text(target, "leading", &args[0])),
        flags: RowFlags::ANY_ARGS
            .or(RowFlags::OBJECT_ARGS)
            .or(RowFlags::EFFECTS),
        named: &[],
    },
    // A declarator block *is* its documentation text: Rakudo's `gist` is the
    // `#|` leading and `#=` trailing comments, newline-joined, as its `Str`
    // (`say &foo.WHY` prints the doc).
    MethodRow {
        owner: "Pod::Block::Declarator",
        name: "gist",
        arity: 0,
        handler: Handler::Narrow(|target, _| Some(Ok(Value::str(target.to_string_value())))),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "Pod::Block::Declarator",
        name: "raku",
        arity: 0,
        handler: Handler::Interp(|interp, target, _, _| declarator_raku(interp, target)),
        flags: RowFlags::NONE,
        named: &[],
    },
    MethodRow {
        owner: "Pod::Block::Declarator",
        name: "_add_trailing",
        arity: 1,
        handler: Handler::Narrow(|target, args| add_declarator_text(target, "trailing", &args[0])),
        flags: RowFlags::ANY_ARGS
            .or(RowFlags::OBJECT_ARGS)
            .or(RowFlags::EFFECTS),
        named: &[],
    },
];

/// `Pod::Block::Declarator.raku`. Rakudo keeps the comments in private lists,
/// which this shows: `.leading` and `.trailing` answer their joined text, and
/// `.contents` is computed from them.
// Cost: O(w + n), w = rendering the declaration, n = chars of the comments.
fn declarator_raku(interp: &mut Interpreter, target: &Value) -> Answer {
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    let read = |name: &str| attributes.as_map().get(name).cloned();
    let quoted = |name: &str| match read(name).as_ref().map(Value::view) {
        Some(ValueView::Str(text)) => Some(raku_value(&Value::str(text.to_string()))),
        _ => None,
    };
    let declared = read("WHEREFORE").unwrap_or_else(|| Value::package(crate::sym!("Any")));
    let declared = match interp.call_method_with_values(declared, "raku", Vec::new()) {
        Ok(text) => text.to_string_value(),
        Err(error) => return Some(Err(error)),
    };
    let leading = quoted("leading").unwrap_or_default();
    let trailing = quoted("trailing").map_or_else(String::new, |text| format!("[{text}],"));
    let config = read("config")
        .filter(|config| matches!(config.view(), ValueView::Hash(..)))
        .map_or_else(|| "{}".to_string(), |config| raku_value(&config));
    Some(Ok(Value::str(format!(
        "Pod::Block::Declarator.new(WHEREFORE => {declared}, leading => [{leading}], \
         trailing => [{trailing}], config => {config}, contents => [])"
    ))))
}

// Cost: O(w), w = wrappers in the chain.
fn restore(interp: &mut Interpreter, target: &Value) -> Answer {
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    let attributes = attributes.to_map();
    Some(interp.wrap_handle_restore(&attributes))
}

/// `HyperConfiguration.new`: an unset `batch` is the native int's `0` and an
/// unset `degree` the `Int` type object, as rakudo's default constructor
/// leaves them.
// Cost: O(1).
fn hyper_configuration_new(_target: &Value, _: &[Value], named: Named<'_>) -> Answer {
    let mut attrs = std::collections::HashMap::new();
    let batch = named.get("batch").map(|b| Value::int(b.to_f64() as i64));
    attrs.insert("batch".to_string(), batch.unwrap_or(Value::int(0)));
    let degree = named.get("degree").cloned();
    attrs.insert(
        "degree".to_string(),
        degree.unwrap_or_else(|| Value::package(crate::sym!("Int"))),
    );
    Some(Ok(Value::make_instance(
        crate::sym!("HyperConfiguration"),
        attrs,
    )))
}

/// The receiver's attribute `name`; `None` (the ordinary dispatch) when unset.
// Cost: O(1).
fn attribute(target: &Value, name: &str) -> Answer {
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    attributes.as_map().get(name).cloned().map(Ok)
}

/// `Pod::Block::Declarator._add_leading` / `._add_trailing`: Rakudo builds a
/// declarator pod block by appending each `#|` / `#=` comment through them,
/// space-joining the pieces; they are also the public way to build one by
/// hand for `.^set_why` (`Type/Metamodel/Documenting.rakudoc`). The
/// attribute cell is interior-mutable, so the append is visible through every
/// alias of the block (`my Pod::Block::Declarator $pod .= new;
/// $pod._add_leading(...); $pod`).
// Cost: O(n), n = chars of the accumulated text.
fn add_declarator_text(target: &Value, key: &str, addition: &Value) -> Answer {
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    let appended = {
        let map = attributes.as_map();
        // Only a non-empty Str counts as accumulated text: a fresh
        // `Pod::Block::Declarator.new` leaves the slot holding the `Any` type
        // object, which would otherwise stringify into the result.
        let prev = match map.get(key).map(Value::view) {
            Some(ValueView::Str(s)) => s.to_string(),
            _ => String::new(),
        };
        let added = addition.to_string_value();
        if prev.is_empty() {
            added
        } else {
            format!("{prev} {added}")
        }
    };
    attributes.insert(key, Value::str(appended.clone()));
    // `contents` is the rendered text `.Str`/`.gist` read (`value/display.rs`):
    // leading and trailing joined by a newline, an absent half contributing
    // nothing.
    let contents = {
        let map = attributes.as_map();
        let part = |k: &str| match map.get(k).map(Value::view) {
            Some(ValueView::Str(s)) if !s.is_empty() => Some(s.to_string()),
            _ => None,
        };
        match (part("leading"), part("trailing")) {
            (Some(l), Some(t)) => format!("{l}\n{t}"),
            (Some(l), None) => l,
            (None, Some(t)) => t,
            (None, None) => String::new(),
        }
    };
    attributes.insert("contents", Value::real_array(vec![Value::str(contents)]));
    // Rakudo hands back the raw `@!leading` / `@!trailing` array. mutsu stores
    // the joined text (the shape `.leading` itself reports), so the
    // accumulated string is returned; every documented idiom uses the call in
    // sink context.
    Some(Ok(Value::str(appended)))
}
