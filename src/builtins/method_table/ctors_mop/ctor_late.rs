//! Late rows of the constructors and of `Failure.handled` (ADR-11276 §9.141).
//! They were the by-name match of `dispatch_new_and_constructors`.
//!
//! - `Range.new($min, $max)`;
//! - `Capture.from-args(|args)`;
//! - `IO::ArgFiles.new(@files)`;
//! - `Failure.handled`, read or set;
//! - `new-from-pairs` of the `Set`/`Mix` kinds (`Bag`'s rows are in
//!   `any_coerce_late`);
//! - `Mu`'s `new`, `bless` and `CREATE`, which every other receiver reaches;
//! - `Str.COERCE`, which a user class inheriting `Str` reaches.
//!
//! Each is `OWNER_ONLY`. `call_method_with_values` reaches them by walking
//! the receiver's MRO for a late row, after the by-name cascades declined.
//! `Range.new` and `IO::ArgFiles.new` answer their own type object only (and
//! `Range.new` a range); a subclass is `Mu.new`'s.

use crate::builtins::method_table::{Handler, MethodRow, Named, RowFlags};
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

type Answer = Option<Result<Value, RuntimeError>>;

const CTOR: RowFlags = RowFlags::OWNER_ONLY
    .or(RowFlags::ANY_ARGS)
    .or(RowFlags::SLURPY)
    .or(RowFlags::ANY_NAMED)
    .or(RowFlags::JUNCTION_ARGS)
    .or(RowFlags::TYPE_OBJECT_OK);
const RAW_CTOR: RowFlags = CTOR.or(RowFlags::RAW_NAMED);

macro_rules! late {
    ($owner:literal, $name:literal, $handler:ident) => {
        late!($owner, $name, $handler, CTOR)
    };
    ($owner:literal, $name:literal, $handler:ident, $flags:expr) => {
        MethodRow {
            owner: $owner,
            name: $name,
            arity: 0,
            handler: Handler::Interp($handler),
            flags: $flags,
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    late!("Range", "new", range_new),
    late!("Capture", "from-args", capture_from_args),
    late!("IO::ArgFiles", "new", argfiles_new),
    MethodRow {
        owner: "Failure",
        name: "handled",
        arity: 0,
        handler: Handler::Interp(handled),
        flags: RowFlags::OWNER_ONLY
            .or(RowFlags::ANY_ARGS)
            .or(RowFlags::SLURPY),
        named: &[],
    },
    late!("Set", "new-from-pairs", new_from_pairs),
    late!("SetHash", "new-from-pairs", new_from_pairs),
    late!("Mix", "new-from-pairs", new_from_pairs),
    late!("MixHash", "new-from-pairs", new_from_pairs),
    // Rakudo declares `new` on each of these classes; the answer is `Mu.new`'s
    // (`dispatch_new` builds the built-in value or the user subclass).
    late!("Array", "new", new, RAW_CTOR),
    late!("Backtrace", "new", new, RAW_CTOR),
    late!("Bag", "new", new, RAW_CTOR),
    late!("BagHash", "new", new, RAW_CTOR),
    late!("Complex", "new", new, RAW_CTOR),
    late!("Date", "new", new, RAW_CTOR),
    late!("DateTime", "new", new, RAW_CTOR),
    late!("Duration", "new", new, RAW_CTOR),
    late!("IO::Path", "new", new, RAW_CTOR),
    late!("Instant", "new", new, RAW_CTOR),
    late!("Int", "new", new, RAW_CTOR),
    late!("List", "new", new, RAW_CTOR),
    late!("Map", "new", new, RAW_CTOR),
    late!("Mix", "new", new, RAW_CTOR),
    late!("MixHash", "new", new, RAW_CTOR),
    late!("Num", "new", new, RAW_CTOR),
    late!("Pair", "new", new, RAW_CTOR),
    late!("Rat", "new", new, RAW_CTOR),
    late!("Seq", "new", new, RAW_CTOR),
    late!("Set", "new", new, RAW_CTOR),
    late!("SetHash", "new", new, RAW_CTOR),
    late!("Signature", "new", new, RAW_CTOR),
    late!("Semaphore", "new", new, RAW_CTOR),
    late!("Mu", "new", new, RAW_CTOR),
    late!("Mu", "bless", bless, RAW_CTOR),
    // `Str.COERCE`, the only built-in `COERCE` Rakudo declares (§9.226).
    MethodRow {
        owner: "Str",
        name: "COERCE",
        arity: 1,
        handler: Handler::Interp(str_coerce),
        flags: RowFlags::OWNER_ONLY
            .or(RowFlags::TYPE_OBJECT_OK)
            .or(RowFlags::ANY_ARGS),
        named: &[],
    },
    // `Mu.CREATE`: a bare allocation, no arguments (§9.223).
    MethodRow {
        owner: "Mu",
        name: "CREATE",
        arity: 0,
        handler: Handler::Interp(create),
        flags: RowFlags::OWNER_ONLY.or(RowFlags::TYPE_OBJECT_OK),
        named: &[],
    },
    // `$obj.BUILDALL(@autovivs, %attrinit)` on a `.CREATE`d instance, the
    // step of a hand-written `bless` (§9.229).
    MethodRow {
        owner: "Mu",
        name: "BUILDALL",
        arity: 2,
        handler: Handler::Interp(buildall),
        flags: RowFlags::OWNER_ONLY
            .or(RowFlags::ANY_ARGS)
            .or(RowFlags::OBJECT_ARGS),
        named: &[],
    },
    // `$obj.POPULATE(%attrinit)`, what `Mu.bless` calls on the allocated object.
    MethodRow {
        owner: "Mu",
        name: "POPULATE",
        arity: 1,
        handler: Handler::Interp(populate),
        flags: RowFlags::OWNER_ONLY
            .or(RowFlags::TYPE_OBJECT_OK)
            .or(RowFlags::ANY_ARGS)
            .or(RowFlags::OBJECT_ARGS),
        named: &[],
    },
];

/// Whether `method` names one of the rows above: the constructors
/// (`new`, `bless`, `CREATE`, `COERCE`, `new-from-pairs`) and `Failure.handled`, which
/// the dispatcher's last resort walks the receiver's MRO for.
// Cost: O(r), r = the rows above.
pub(crate) fn is_constructor_name(method: &str) -> bool {
    ROWS.iter().any(|row| row.name == method)
}

/// The call's arguments, named ones after the positional ones.
// Cost: O(a), a = arguments of the call.
fn joined(args: &[Value], named: Named<'_>) -> Vec<Value> {
    let mut all = Vec::with_capacity(args.len() + named.pairs().len());
    all.extend(args.iter().cloned());
    all.extend(named.pairs().iter().cloned());
    all
}

/// Whether `target` is the type object `name` itself.
// Cost: O(1).
fn is_type(target: &Value, name: &str) -> bool {
    matches!(target.view(), ValueView::Package(n) if n.as_str() == name)
}

// Cost: O(a), a = arguments of the call.
fn range_new(i: &mut Interpreter, t: &Value, args: &[Value], named: Named<'_>) -> Answer {
    (is_type(t, "Range") || t.is_range()).then(|| i.range_new_late(&joined(args, named)))
}

/// `Capture.from-args(|args)`: the arguments of the call.
// Cost: O(a), a = arguments of the call.
fn capture_from_args(_: &mut Interpreter, _: &Value, args: &[Value], named: Named<'_>) -> Answer {
    let named = named.pairs().iter().filter_map(|pair| match pair.view() {
        ValueView::Pair(name, value) => Some((name.to_string(), value.clone())),
        _ => None,
    });
    Some(Ok(Value::capture(args.to_vec(), named.collect())))
}

// Cost: O(f), f = files named.
fn argfiles_new(i: &mut Interpreter, t: &Value, args: &[Value], named: Named<'_>) -> Answer {
    is_type(t, "IO::ArgFiles").then(|| i.argfiles_new_late(&joined(args, named)))
}

// Cost: O(1).
fn handled(_: &mut Interpreter, t: &Value, args: &[Value], _: Named<'_>) -> Answer {
    if !crate::value::failure_class::is_failure_value(t) {
        return None;
    }
    Interpreter::failure_handled_late(t, args).map(Ok)
}

// Cost: O(p), p = pairs given.
fn new_from_pairs(i: &mut Interpreter, t: &Value, args: &[Value], _: Named<'_>) -> Answer {
    // A pair written as a named argument (`a => 3`) is one, and is ignored.
    Some(i.dispatch_new_from_pairs(t, args.to_vec()))
}

// Cost: O(a) plus the class's construction (BUILD/TWEAK chain).
fn new(i: &mut Interpreter, t: &Value, args: &[Value], named: Named<'_>) -> Answer {
    Some(i.dispatch_new(t.clone(), joined(args, named)))
}

/// `Str.COERCE($value)`: the receiver's class carrying the value as its
/// string. `Str` itself answers a `Str` argument as it is; a user class that
/// inherits `Str` (`class CM is Str {}`) is built with its own construction
/// and the string boxed into it, as `CM($value)` does
/// (`Interpreter::coerce_into_builtin_inheriting_class`). A class whose
/// built-in scalar ancestor is not `Str` has no `COERCE` (Rakudo declares
/// none on `Int`, `Num`, ...), and its MRO does not reach this row.
// Cost: O(a) for the class's construction, a = its attributes, plus the
// argument's string coercion.
fn str_coerce(i: &mut Interpreter, t: &Value, args: &[Value], _: Named<'_>) -> Answer {
    let value = args.first()?;
    let class_name = i.mop_receiver_owner(t);
    if class_name == "Str" {
        // TODO: Rakudo's `Str.COERCE(Str:D)` takes a string only (a non-string
        // dies unboxing it); a non-`Str` argument declines here for now.
        return matches!(value.view(), ValueView::Str(_)).then(|| Ok(value.clone()));
    }
    // A class's own `COERCE` wins: the call goes on to it (the late walk runs
    // ahead of the user method resolution that answers it).
    if i.types.class_has_user_method(&class_name, "COERCE") {
        return None;
    }
    i.coerce_into_builtin_inheriting_class(&class_name, value)
}

// Cost: as `Interpreter::mu_create`.
fn create(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    i.mu_create(t)
}

/// `Mu.BUILDALL(@autovivs, %attrinit)`: initialise the instance's
/// attributes from `%attrinit` as `bless` does, in place, and answer the
/// instance. A type object, or a second argument that is no hash, declines.
// Cost: O(a) plus the class's construction (BUILD/TWEAK chain), a = the
// entries of `%attrinit`.
fn buildall(i: &mut Interpreter, t: &Value, args: &[Value], _: Named<'_>) -> Answer {
    buildall_from_attrinit(i, t, &args[1])
}

/// The build `Mu.POPULATE` and `Mu.BUILDALL` perform: fill the receiver from
/// the `%attrinit` hash `init`. Shared by the plain calls and the deferral base
/// a user method's `callsame` ends at (`mu_base.rs`). A receiver that is no instance, or an `init` that is no
/// hash, declines.
// Cost: O(a) plus the class's construction (BUILD/TWEAK chain), a = the
// entries of `init`.
pub(crate) fn buildall_from_attrinit(i: &mut Interpreter, t: &Value, init: &Value) -> Answer {
    let ValueView::Instance { class_name, .. } = t.view() else {
        return None;
    };
    let ValueView::Hash(init) = init.view() else {
        return None;
    };
    let named: Vec<Value> = init
        .iter()
        .map(|(k, v)| Value::pair(k.to_string(), v.clone()))
        .collect();
    Some(i.populate_object(class_name, t, named))
}

/// `Mu.POPULATE(%attrinit)` called by name: the build `bless` performs, into
/// the receiver. A type object answers itself.
// Cost: as `buildall_from_attrinit`.
fn populate(i: &mut Interpreter, t: &Value, args: &[Value], _: Named<'_>) -> Answer {
    if matches!(t.view(), ValueView::Package(_)) {
        return Some(Ok(t.clone()));
    }
    buildall_from_attrinit(i, t, &args[0])
}

// Cost: O(a) plus the class's construction (BUILD/TWEAK chain).
fn bless(i: &mut Interpreter, t: &Value, args: &[Value], named: Named<'_>) -> Answer {
    Some(i.dispatch_bless_call(t, joined(args, named)))
}
