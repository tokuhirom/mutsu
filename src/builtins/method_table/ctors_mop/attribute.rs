//! `Attribute`'s rows (ADR-11276 §9.121): the methods of the metaobject
//! `.^attributes` and a trait handler's `$attr` answer, which Rakudo declares
//! on `Attribute`.
//!
//! An `Attribute` is an instance whose attributes are the declaration's facts
//! (`name`, `type`, `is_rw`, `__mutsu_attr_owner`, ...). The class has no
//! dispatch shape; the rows are reached through their owner
//! (`RowFlags::OWNER_ONLY`, `invoke_owner`) from the instance dispatch, where the
//! arms that answered them by name were (`dispatch_instance_and_fallback`). The
//! methods that need the interpreter (the registry's build overrides, the
//! class table) are `Interpreter` methods in `runtime/methods_attribute_meta.rs`.

use super::super::{Handler, MethodRow, Named, RowFlags};
use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::{InstanceAttrs, RuntimeError, Value, ValueView};

type Answer = Option<Result<Value, RuntimeError>>;

/// A row of `Attribute` taking `$arity` positional arguments.
macro_rules! row {
    ($name:literal, $arity:literal, $handler:expr) => {
        MethodRow {
            owner: "Attribute",
            name: $name,
            arity: $arity,
            handler: $handler,
            flags: if $arity == 0 {
                RowFlags::NONE
            } else {
                // The arguments are user objects (`get_value($obj)`).
                RowFlags::ANY_ARGS.or(RowFlags::OBJECT_ARGS)
            },
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    row!("name", 0, Handler::Narrow(name)),
    row!("type", 0, Handler::Narrow(type_row)),
    row!("has_accessor", 0, Handler::Narrow(has_accessor)),
    row!("rw", 0, Handler::Narrow(rw)),
    row!("readonly", 0, Handler::Narrow(readonly)),
    row!("required", 0, Handler::Narrow(required)),
    row!("package", 0, Handler::Narrow(package)),
    row!("gist", 0, Handler::Narrow(gist)),
    row!("Str", 0, Handler::Narrow(str_row)),
    row!("container", 0, Handler::Interp(container)),
    row!("auto_viv_container", 0, Handler::Interp(auto_viv_container)),
    row!("original", 0, Handler::Narrow(original)),
    row!("inlined", 0, Handler::Interp(inlined)),
    row!("box_target", 0, Handler::Interp(box_target)),
    row!("positional_delegate", 0, Handler::Narrow(no_delegate)),
    row!("associative_delegate", 0, Handler::Narrow(no_delegate)),
    row!("DEPRECATED", 0, Handler::Narrow(deprecated)),
    row!("set_rw", 0, Handler::Interp(set_rw)),
    row!("build", 0, Handler::Interp(build)),
    row!("set_build", 1, Handler::Interp(set_build)),
    row!("get_value", 1, Handler::Interp(get_value)),
    row!("set_value", 2, Handler::Interp(set_value)),
    MethodRow {
        owner: "Attribute",
        name: "compose",
        arity: 1,
        handler: Handler::Interp(compose),
        flags: RowFlags::ANY_ARGS.or(RowFlags::OBJECT_ARGS),
        named: &["compiler_services"],
    },
];

/// Runs `f` on the metaobject's facts; `None` for a receiver that is no
/// instance.
// Cost: O(1) plus `f`'s.
fn with_meta<R>(target: &Value, f: impl FnOnce(&InstanceAttrs) -> R) -> Option<R> {
    match target.view() {
        ValueView::Instance { attributes, .. } => Some(f(&attributes)),
        _ => None,
    }
}

/// The fact `key`, or `default` when it is not recorded.
// Cost: O(1).
fn fact(target: &Value, key: &str, default: Value) -> Option<Result<Value, RuntimeError>> {
    with_meta(target, |meta| {
        Ok(meta.as_map().get(key).cloned().unwrap_or(default))
    })
}

/// The fact `key` as a string, empty when it is not recorded.
// Cost: O(1).
fn fact_str(meta: &InstanceAttrs, key: &str) -> Option<String> {
    meta.as_map().get(key).map(|v| v.to_string_value())
}

fn mu() -> Value {
    Value::package(crate::sym!("Mu"))
}

/// `Attribute.name`: the attribute's name with its sigil and twigil.
// Cost: O(1).
fn name(target: &Value, _args: &[Value]) -> Answer {
    fact(target, "name", Value::NIL)
}

/// `DEPRECATED` of an attribute declared `is DEPRECATED`: the message the
/// trait was given (empty for a bare trait). Rakudo mixes a role with this
/// method into the attribute; an attribute without the trait declines, so the
/// call finds no method.
// Cost: O(1).
fn deprecated(target: &Value, _args: &[Value]) -> Answer {
    with_meta(target, |meta| {
        meta.as_map().get(crate::sym!("DEPRECATED")).cloned()
    })?
    .map(Ok)
}

/// `Attribute.type`: the declared type constraint, `Mu` when there is none.
// Cost: O(1).
fn type_row(target: &Value, _args: &[Value]) -> Answer {
    fact(target, "type", mu())
}

/// `Attribute.has_accessor`: whether the attribute is public (`$.x`).
// Cost: O(1).
fn has_accessor(target: &Value, _args: &[Value]) -> Answer {
    fact(target, "has_accessor", Value::FALSE)
}

/// `Attribute.rw`: whether the attribute is `is rw`.
// Cost: O(1).
fn rw(target: &Value, _args: &[Value]) -> Answer {
    fact(target, "is_rw", Value::FALSE)
}

/// `Attribute.readonly`: the negation of [`rw`].
// Cost: O(1).
fn readonly(target: &Value, _args: &[Value]) -> Answer {
    with_meta(target, |meta| {
        let is_rw = meta
            .as_map()
            .get(crate::sym!("is_rw"))
            .is_some_and(|v| v.truthy());
        Ok(Value::truth(!is_rw))
    })
}

/// `Attribute.required`: `Mu` (not required), `1` (bare `is required`), or the
/// reason string (`is required("reason")`).
// Cost: O(1).
fn required(target: &Value, _args: &[Value]) -> Answer {
    fact(target, "required", mu())
}

/// `Attribute.package`: the type object of the class that declares it.
// Cost: O(1).
fn package(target: &Value, _args: &[Value]) -> Answer {
    with_meta(target, |meta| {
        // `Attribute.new(:package(Foo))` records the type object itself: hand it
        // back as is (its string form is the coercion-looking `(Foo)`).
        if let Some(owner) = meta.as_map().get(crate::sym!("__mutsu_attr_owner"))
            && matches!(owner.view(), ValueView::Package(_))
        {
            return Ok(owner.clone());
        }
        // An attribute a role contributes to a run-time mixin (`42 but R`) is
        // owned by the mixin's anonymous class (`Int+{R}`), which is what
        // `.package` names; the owner key stays the role for lookups.
        let owner = fact_str(meta, "__mutsu_attr_package")
            .or_else(|| fact_str(meta, "__mutsu_attr_owner"))
            .unwrap_or_else(|| "Any".to_string());
        Ok(Value::package(Symbol::intern(&owner)))
    })
}

/// The type object [`package`] answers for an attribute metaobject: the class
/// that declares it (`Attribute.new(:package(Foo))` records `Foo` itself).
// Cost: O(1).
pub(crate) fn attribute_package(target: &Value) -> Option<Value> {
    package(target, &[]).and_then(Result::ok)
}

/// `Attribute.original`: the attribute a generic one was instantiated from.
/// mutsu makes no instantiated copies, so it is the attribute itself.
// Cost: O(1).
fn original(target: &Value, _args: &[Value]) -> Answer {
    with_meta(target, |_| Ok(target.clone()))
}

/// `Attribute.positional_delegate` and `.associative_delegate`: whether the
/// bootstrap forwards `[...]`/`{...}` of the type to it, which no program can
/// ask for.
// Cost: O(1).
fn no_delegate(target: &Value, _args: &[Value]) -> Answer {
    with_meta(target, |_| Ok(Value::int(0)))
}

/// The type that declares the attribute and the attribute's bare name.
// Cost: O(n), n = bytes of the names.
fn declaration(target: &Value) -> Option<(String, String)> {
    with_meta(target, |meta| {
        (
            fact_str(meta, "__mutsu_attr_owner").unwrap_or_default(),
            fact_str(meta, "__mutsu_attr_name").unwrap_or_default(),
        )
    })
}

/// `Attribute.inlined`: 1 for an attribute declared with `HAS`.
// Cost: O(1).
fn inlined(i: &mut Interpreter, target: &Value, _args: &[Value], _named: Named<'_>) -> Answer {
    let (owner, name) = declaration(target)?;
    let registry = i.types.registry();
    let inlined = registry
        .classes
        .get(&owner)
        .is_some_and(|def| def.embedded_attributes.contains(&name));
    Some(Ok(Value::int(inlined.into())))
}

/// `Attribute.box_target`: 1 for an attribute declared `is box_target`.
// Cost: O(1).
fn box_target(i: &mut Interpreter, target: &Value, _args: &[Value], _named: Named<'_>) -> Answer {
    let (owner, name) = declaration(target)?;
    let registry = i.types.registry();
    let is_target = registry
        .box_target_attrs
        .get(&owner)
        .is_some_and(|attr| *attr == name);
    Some(Ok(Value::int(is_target.into())))
}

/// `Attribute.gist`: the type and the name (`Int $!x`).
// Cost: O(1).
fn gist(target: &Value, _args: &[Value]) -> Answer {
    with_meta(target, |meta| {
        let type_name = meta
            .as_map()
            .get(crate::sym!("type"))
            .map(|v| match v.view() {
                ValueView::Package(name) => {
                    crate::value::user_facing_type_name(name.as_str()).into_owned()
                }
                _ => v.to_string_value(),
            })
            .unwrap_or_else(|| "Mu".to_string());
        let name = fact_str(meta, "name").unwrap_or_default();
        Ok(Value::str(format!("{} {}", type_name, name)))
    })
}

/// `Attribute.Str`: the name.
// Cost: O(1).
fn str_row(target: &Value, _args: &[Value]) -> Answer {
    with_meta(target, |meta| {
        Ok(Value::str(fact_str(meta, "name").unwrap_or_default()))
    })
}

/// `Attribute.container`: the container every instance's attribute starts as a
/// copy of, holding the `is default` value or the type object. It is one
/// container per attribute, so `$a.container =:= $a.container`, and a role a
/// custom `trait_mod:<is>` mixes into its `.VAR` is recorded against the
/// attribute (`TypeState::attribute_container_descriptor`).
// Cost: as `auto_viv_container` on the first call for an attribute; O(1) after.
fn container(i: &mut Interpreter, target: &Value, args: &[Value], named: Named<'_>) -> Answer {
    let (owner, name) = with_meta(target, |meta| {
        (
            fact_str(meta, "__mutsu_attr_owner").unwrap_or_default(),
            fact_str(meta, "__mutsu_attr_name")
                .or_else(|| fact_str(meta, "name"))
                .unwrap_or_default(),
        )
    })?;
    if let Some(container) = i.types.attribute_container(&owner, &name) {
        return Some(Ok(container));
    }
    let container = match auto_viv_container(i, target, args, named)? {
        Ok(container) => container,
        Err(error) => return Some(Err(error)),
    };
    i.types
        .remember_attribute_container(owner, name, container.clone());
    Some(Ok(container))
}

/// `Attribute.auto_viv_container`: a fresh container of the attribute's
/// kind, as an instance's attribute starts out: a Scalar holding the type's
/// default for `$`, an empty `Array[T]`/`Hash[T]` carrying the declared element
/// type for `@`/`%`.
// Cost: O(a), a = the owner's attributes (`seed_attr_value`) for `@`/`%`; O(1) for `$`.
fn auto_viv_container(
    i: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Answer {
    with_meta(target, |meta| {
        let sigil = fact_str(meta, "sigil").unwrap_or_else(|| "$".to_string());
        Ok(match sigil.as_str() {
            "@" | "%" => {
                let owner = fact_str(meta, "__mutsu_attr_owner").unwrap_or_default();
                let bare = fact_str(meta, "name")
                    .unwrap_or_default()
                    .trim_start_matches(['$', '@', '%', '&', '!', '.'])
                    .to_string();
                let sigil_char = sigil.chars().next().unwrap_or('@');
                let constraints = i.collect_attribute_type_constraints(&owner);
                i.seed_attr_value(&owner, &bare, sigil_char, &constraints)
            }
            _ => {
                let owner = fact_str(meta, "__mutsu_attr_owner").unwrap_or_default();
                let bare = fact_str(meta, "name")
                    .unwrap_or_default()
                    .trim_start_matches(['$', '@', '%', '&', '!', '.'])
                    .to_string();
                let default = match meta.as_map().get(crate::sym!("type")).map(Value::view) {
                    Some(ValueView::Package(name)) if name != crate::sym!("Mu") => {
                        Value::package(name)
                    }
                    Some(ValueView::Package(name))
                        if i.get_attr_type_constraint(&owner, &bare).is_some() =>
                    {
                        Value::package(name)
                    }
                    // An untyped `&` attribute starts out as the Callable type object.
                    _ if sigil == "&" => Value::package(crate::sym!("Callable")),
                    _ => Value::package(crate::sym!("Any")),
                };
                // `is default(...)` is what the container starts with; a
                // definedness smiley is no part of the type object.
                let default = i
                    .class_attribute_default_with_role_fallback(&owner, &bare)
                    .unwrap_or_else(|| coercion_target(i, without_smiley(default)));
                let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(default));
                // The container carries the attribute's type, so a store into
                // it (`$!val = $value`) type-checks like `$obj.attr = $value`.
                // The attribute's `where` clause rides on the cell as well
                // (Rakudo's descriptor carries the whole constraint).
                let of = match meta.as_map().get(crate::sym!("type")).map(Value::view) {
                    Some(ValueView::Package(name)) if !crate::sym_in!(name, "Mu" | "Any") => {
                        Some(name.as_str().to_string())
                    }
                    _ => None,
                };
                match i.class_attr_where_constraint(&owner, &bare, '$') {
                    Some((pred, scope)) => crate::value::register_container_where(
                        &cell,
                        of.as_deref().unwrap_or("Any"),
                        Some(&format!("$!{bare}")),
                        crate::value::CellWhere {
                            pred,
                            package: scope.package,
                            unit: scope.unit,
                        },
                    ),
                    None => {
                        if let Some(of) = &of {
                            crate::value::register_container_constraint_named(
                                &cell,
                                of,
                                &format!("$!{bare}"),
                            );
                        }
                    }
                }
                Value::container_ref(cell)
            }
        })
    })
}

/// The type object `Int` for the coercion type `Int(Str)`: what a container
/// declared with one starts with. Any other value as it is.
// Cost: O(n), n = length of the type's name.
fn coercion_target(i: &Interpreter, value: Value) -> Value {
    match value.view() {
        ValueView::Package(name) if i.types.coercion_of(name.as_str()).is_some() => {
            i.nominal_element_type_object(name.as_str())
        }
        _ => value,
    }
}

/// The type object `Str` for `Str:D`; any other value as it is.
// Cost: O(n), n = length of the type's name.
fn without_smiley(value: Value) -> Value {
    if let ValueView::Package(name) = value.view()
        && let Some(base) = [":D", ":U", ":_"]
            .iter()
            .find_map(|smiley| name.as_str().strip_suffix(smiley))
    {
        return Value::package(crate::symbol::Symbol::intern(base));
    }
    value
}

/// `Attribute.set_rw`: marks the attribute read-write. The generated accessor
/// for a `has $.x is rw` is already rw; for an attribute that a custom
/// `trait_mod:<is>` makes rw, the mark makes `.rw`/`.readonly` report it.
// Cost: O(1).
fn set_rw(_i: &mut Interpreter, target: &Value, _args: &[Value], _named: Named<'_>) -> Answer {
    with_meta(target, |meta| {
        meta.insert("is_rw".to_string(), Value::TRUE);
        Ok(target.clone())
    })
}

/// `Attribute.build`: what builds the attribute's value.
// Cost: O(1).
fn build(i: &mut Interpreter, target: &Value, _args: &[Value], _named: Named<'_>) -> Answer {
    with_meta(target, |meta| Ok(i.types.attribute_meta_build(meta)))
}

/// `Attribute.set_build(&build)`.
// Cost: O(1) amortized.
fn set_build(i: &mut Interpreter, target: &Value, args: &[Value], _named: Named<'_>) -> Answer {
    with_meta(target, |meta| {
        i.attribute_meta_set_build(target, meta, &args[0])
    })
}

/// `Attribute.get_value($obj)`.
// Cost: O(1); the first read of a slot also O(m), m = classes in the MRO.
fn get_value(i: &mut Interpreter, target: &Value, args: &[Value], _named: Named<'_>) -> Answer {
    let (value, new_cell) = match with_meta(target, |meta| {
        i.types.attribute_meta_get_value(meta, &args[0])
    })? {
        Ok(read) => read,
        Err(error) => return Some(Err(error)),
    };
    // The container just made of the slot takes the attribute's type and
    // default along, so a store through it is checked and `Nil` resets it.
    if new_cell && let ValueView::ContainerRef(cell) = value.view() {
        let owner = with_meta(target, |meta| fact_str(meta, "__mutsu_attr_owner"))??;
        let name = with_meta(target, |meta| fact_str(meta, "__mutsu_attr_name"))??;
        i.describe_attr_cell(&cell, &owner, &name);
    }
    Some(Ok(value))
}

/// `Attribute.compose($package)`: the accessor becomes a method of the type.
// Cost: O(n), n = attributes of the class that are not composed yet.
fn compose(i: &mut Interpreter, target: &Value, args: &[Value], _named: Named<'_>) -> Answer {
    let name = with_meta(target, |meta| fact_str(meta, "name"))??;
    let owner = i.mop_receiver_owner(&args[0]);
    i.compose_attribute(
        &owner,
        name.trim_start_matches(['$', '@', '%', '&', '!', '.']),
    );
    Some(Ok(Value::NIL))
}

/// `Attribute.set_value($obj, $value)`.
// Cost: O(1).
fn set_value(i: &mut Interpreter, target: &Value, args: &[Value], _named: Named<'_>) -> Answer {
    // `set_value` BINDS its value argument (`Mu \value`): a scalar variable
    // naming a container (`Mu $v is raw`, an aliased parameter) is bound as
    // that container, so later writes through the attribute reach it.
    // The VM promotes a named scalar source to a shared cell before this row
    // runs. An Array/Hash read from a Scalar is bound through that same cell,
    // so writes through either the attribute or the source reach the other.
    // A `$`-variable `:=`-bound straight to an Array/Hash or to a value
    // (`my $x := Array.new`, a raw parameter) has no Scalar: rakudo binds the
    // aggregate itself, so `get_value(...).VAR` is the Array (AttrX::Mooish's
    // `unbind-proxy`). Only an aggregate that came out of a Scalar — itemized
    // — gets one.
    let source_cell = i
        .container_of_arg_source(1)
        .filter(|cell| match cell.view() {
            ValueView::ContainerRef(c) => !Interpreter::cell_binds_a_non_scalar(&c),
            _ => true,
        });
    let bound = source_cell.unwrap_or_else(|| {
        let itemized_aggregate = match args[1].view() {
            ValueView::Array(_, kind) => kind.is_itemized(),
            ValueView::Hash(_) => args[1].hash_is_itemized(),
            _ => false,
        };
        if i.dispatch.arg_source_is_scalar_var(1) && itemized_aggregate {
            Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(
                args[1].clone(),
            )))
        } else {
            args[1].clone()
        }
    });
    // An `@` or `%` attribute bound to an Array or Hash that is its own
    // container holds that, and not the cell a term naming it is kept in.
    let aggregate = with_meta(target, |meta| {
        fact_str(meta, "sigil").map(|sigil| sigil == "@" || sigil == "%")
    })?;
    let own_container = (aggregate == Some(true) && bound.is_container_ref())
        .then(|| bound.deref_container())
        .filter(|held| match held.view() {
            ValueView::Array(_, kind) => !kind.is_itemized(),
            ValueView::Hash(_) => !held.hash_is_itemized(),
            _ => false,
        });
    let bound = own_container.unwrap_or(bound);
    with_meta(target, |meta| {
        i.attribute_meta_set_value(meta, &args[0], &bound)
    })
}
