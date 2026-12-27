//! `Mu.BUILDALL`, `Mu.POPULATE`, `Mu.clone` and `Mu.new` (ADR-11276 slice 4, §9.47, §9.48), and
//! the base answers `Mu` gives `defined`, `Bool`, `so`, `not`, `WHICH`, `WHERE`, `gist`, `Str`,
//! `raku` (§9.56) and `perl` (§9.152), and the output methods `say`, `print`, `put` and `note` (§9.57).
//!
//! Rakudo declares both on `Mu`, so a user `BUILDALL`/`POPULATE` (OO::Monitors
//! installs one through its HOW's `add_method`) that defers with
//! `callsame`/`nextsame` ends at them. `bless` allocates the object and calls
//! the class's own `POPULATE` (`build_through_user_populate`); the base
//! candidate is the native build, into that object. The rows are reached as the base of a
//! deferral by [`crate::builtins::method_table::invoke_base`], the receiver first.
//!
//! `clone` is the native attribute-copying clone of an instance with the call's
//! `:attr(v)` twiddles applied (`Interpreter::native_instance_clone_value`, the
//! implementation the direct `.clone` call shares); the receiver is the only
//! positional, and a receiver that is not an instance declines.
//!
//! `new` is `Mu.new(*%attrinit)`, the last candidate of a user `new` override
//! (`Interpreter::mu_new_base`): the nearest builtin ancestor's native
//! constructor, then the named-arguments-only check, then `bless`. It is the
//! base of a deferral only; a plain `Foo.new(...)` still reaches the per-type
//! constructors (`methods_object_dispatch_new.rs`), which are not rows yet.

use crate::builtins::method_table::{Handler, MethodRow, RowFlags};
use crate::runtime::Interpreter;
use crate::value::{Value, ValueView};

macro_rules! base_row {
    ($name:literal, $handler:expr) => {
        MethodRow {
            owner: "Mu",
            name: $name,
            arity: 1,
            handler: Handler::Interp($handler),
            flags: RowFlags::OWNER_ONLY.or(RowFlags::DEFERRAL_BASE),
            named: &[],
        }
    };
}

/// Whether the receiver is a type object (`Mu:U`), which `Mu`'s definedness
/// methods answer `False` for.
fn is_type_object(target: &Value) -> bool {
    matches!(target.view(), ValueView::Package(_))
}

/// The name a type object renders as.
fn type_object_name(target: &Value) -> String {
    match target.view() {
        ValueView::Package(name) => {
            crate::value::user_facing_type_name(&name.resolve()).into_owned()
        }
        _ => String::new(),
    }
}

/// The native build of `target` from its `%attrinit`, answering the object.
// Cost: as `buildall_from_attrinit`.
fn build_base(
    interp: &mut Interpreter,
    target: &Value,
    attrinit: Option<&Value>,
) -> Result<Value, crate::value::RuntimeError> {
    if interp.is_prebuilt(target) {
        return Ok(target.clone());
    }
    attrinit
        .and_then(|init| super::ctor_late::buildall_from_attrinit(interp, target, init))
        .unwrap_or_else(|| Ok(target.clone()))
}

pub(super) static ROWS: &[MethodRow] = &[
    // `Mu.defined` and `Mu.Bool`: a type object is neither, anything else is both.
    // Cost: O(1).
    base_row!("defined", |_interp, target, _args, _named| Some(Ok(
        Value::truth(!is_type_object(target))
    ))),
    base_row!("Bool", |_interp, target, _args, _named| Some(Ok(
        Value::truth(!is_type_object(target))
    ))),
    // `Mu.Numeric` and `Mu.Int`: a type object warns and is `0`; an instance with no
    // `Numeric` of its own is `X::Multi::NoMatch` (`Interpreter::mu_numeric_coercion`).
    // Cost: O(1).
    base_row!("Numeric", |interp, target, _args, _named| Some(
        interp.mu_numeric_coercion(target, "Numeric")
    )),
    base_row!("Int", |interp, target, _args, _named| Some(
        interp.mu_numeric_coercion(target, "Int")
    )),
    // `Mu.so` and `Mu.not` ask the receiver's own `Bool`, so a user override is seen.
    // Cost: O(1) plus the receiver's `Bool`.
    base_row!("so", |interp, target, _args, _named| Some(
        interp
            .call_method_with_values(target.clone(), "Bool", Vec::new())
            .map(|v| Value::truth(v.truthy()))
    )),
    base_row!("not", |interp, target, _args, _named| Some(
        interp
            .call_method_with_values(target.clone(), "Bool", Vec::new())
            .map(|v| Value::truth(!v.truthy()))
    )),
    // `Mu.WHAT`, `Mu.HOW` and `Mu.WHO` for a user override's `callsame`
    // (ADR-22082 D4): the receiver's own type, meta-object and stash.
    // Cost: as `Interpreter::dispatch_what` / `dispatch_how` / `dispatch_who`.
    base_row!("WHAT", |interp, target, _args, _named| {
        Some(interp.dispatch_what(target, Vec::new()))
    }),
    base_row!("HOW", |interp, target, _args, _named| {
        Some(interp.dispatch_how(target, &[]))
    }),
    base_row!("WHO", |interp, target, _args, _named| {
        Some(interp.dispatch_who(target))
    }),
    // `Mu.WHICH` and `Mu.WHERE`: `Mu`'s own arity-0 rows (`mu_identity`), not
    // the receiver's, which an override or a subclass's row may answer.
    // Cost: O(1).
    base_row!("WHICH", |_interp, target, _args, _named| {
        Some(super::mu_identity::which(target, &[]))
    }),
    base_row!("WHERE", |interp, target, _args, _named| {
        super::mu_identity::where_in(
            interp,
            target,
            &[],
            crate::builtins::method_table::Named::NONE,
        )
    }),
    // `Mu.gist`: `(Name)` for a type object, else the receiver's own `raku`.
    // Cost: O(1) plus the receiver's `raku`.
    base_row!("gist", |interp, target, _args, _named| {
        if is_type_object(target) {
            return Some(Ok(crate::runtime::Interpreter::mu_gist_late(target)));
        }
        Some(interp.call_method_with_values(target.clone(), "raku", Vec::new()))
    }),
    // `Mu.Str` and `Mu.raku` of a type object: no value, and the type's name.
    // Cost: O(1).
    base_row!("Str", |_interp, target, _args, _named| {
        if is_type_object(target) {
            return Some(Ok(Value::str(String::new())));
        }
        Some(Ok(Value::str(target.to_string_value())))
    }),
    base_row!("raku", |interp, target, args, _named| {
        if is_type_object(target) {
            return Some(Ok(Value::str(type_object_name(target))));
        }
        interp.default_instance_repr(target, "raku", &args[1..])
    }),
    // `Mu.perl` is `self.raku` (§9.152): the receiver's own `raku`, a user one
    // included. Reached only as the base of a user `perl`'s deferral: every other
    // call to `perl` is resolved to `raku` at the call entries.
    // Cost: one method call, the receiver's `raku`.
    base_row!("perl", |interp, target, _args, _named| {
        Some(interp.call_method_with_values(target.clone(), "raku", Vec::new()))
    }),
    // `Mu.Stringy` is `self.Str` (§9.222): the receiver's own `Str`, a user
    // one included, so `$o.Mu::Stringy` of a class with a `Str` answers it.
    // Cost: one method call, the receiver's `Str`.
    base_row!("Stringy", |interp, target, _args, _named| {
        Some(interp.call_method_with_values(target.clone(), "Str", Vec::new()))
    }),
    // `Mu.say`, `Mu.print`, `Mu.put` and `Mu.note`: write the receiver's `gist` or
    // `Str` to `$*OUT` (`$*ERR` for `note`) -- what a user `method say { ...
    // callsame }` reaches. An `IO::CatHandle` has write methods of its own and
    // declines.
    // Cost: O(n), n = chars rendered and written.
    base_row!("say", |interp, target, _args, _named| {
        (!Interpreter::is_io_cathandle(target)).then(|| interp.dispatch_say(target))
    }),
    base_row!("print", |interp, target, _args, _named| {
        (!Interpreter::is_io_cathandle(target)).then(|| interp.dispatch_print(target))
    }),
    base_row!("put", |interp, target, _args, _named| {
        (!Interpreter::is_io_cathandle(target)).then(|| interp.dispatch_put(target))
    }),
    base_row!("note", |interp, target, _args, _named| {
        (!Interpreter::is_io_cathandle(target)).then(|| interp.dispatch_note(target))
    }),
    // `Mu.CREATE`, the last candidate of a user `CREATE` (§9.223): the same
    // allocation the plain call's late row makes.
    // Cost: as `Interpreter::mu_create`.
    base_row!("CREATE", |interp, target, _args, _named| interp
        .mu_create(target)),
    // `Mu.BUILDALL(@autovivs, %attrinit)` and `Mu.POPULATE(%attrinit)` as the
    // base of a user method's `callsame`: the native build into the receiver,
    // which `bless` only allocated -- or built already, for the payload of a
    // built-in ancestor (`Interpreter::is_prebuilt`).
    // Cost: O(d) for a prebuilt object, d = such builds in flight; otherwise as
    // `buildall_from_attrinit`.
    base_row!("BUILDALL", |interp, target, args, _named| Some(build_base(
        interp,
        target,
        args.get(2)
    ))),
    // (Its arity counts the receiver, which a base gets as an argument, and so
    // tells it from the row of a plain call.)
    MethodRow {
        arity: 2,
        ..base_row!("POPULATE", |interp, target, args, _named| Some(build_base(
            interp,
            target,
            args.get(1)
        )))
    },
    MethodRow {
        owner: "Mu",
        name: "clone",
        arity: 1,
        handler: Handler::Interp(|interp, target, args, _named| {
            interp.native_instance_clone_value(target, &args[1..])
        }),
        // Rakudo's `*%twiddles`: every named argument sets an attribute.
        flags: RowFlags::OWNER_ONLY
            .or(RowFlags::DEFERRAL_BASE)
            .or(RowFlags::ANY_NAMED),
        named: &[],
    },
    MethodRow {
        owner: "Mu",
        name: "new",
        arity: 1,
        handler: Handler::Interp(|interp, target, args, _named| {
            interp.mu_new_base(target.clone(), args[1..].to_vec())
        }),
        flags: RowFlags::OWNER_ONLY
            .or(RowFlags::DEFERRAL_BASE)
            .or(RowFlags::RAW_NAMED),
        named: &[],
    },
];
