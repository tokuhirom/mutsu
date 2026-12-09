//! Late rows of the constructors and of `Failure.handled` (ADR-11276 §9.141).
//! They were the by-name match of `dispatch_new_and_constructors`.
//!
//! - `Range.new($min, $max)`;
//! - `IO::ArgFiles.new(@files)`;
//! - `Failure.handled`, read or set;
//! - `new-from-pairs` of the `Set`/`Mix` kinds (`Bag`'s rows are in
//!   `any_coerce_late`);
//! - `Mu`'s `new`, `bless` and `CREATE`, which every other receiver reaches.
//!
//! Each is `OWNER_ONLY`. `call_method_with_values` reaches them by walking
//! the receiver's MRO for a late row, after the by-name cascades declined.
//! `Range.new` and `IO::ArgFiles.new` answer their own type object only; a
//! subclass is `Mu.new`'s.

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
    // `Mu.CREATE`: a bare allocation, no arguments (§9.223).
    MethodRow {
        owner: "Mu",
        name: "CREATE",
        arity: 0,
        handler: Handler::Interp(create),
        flags: RowFlags::OWNER_ONLY.or(RowFlags::TYPE_OBJECT_OK),
        named: &[],
    },
];

/// Whether `method` names one of the rows above: the constructors
/// (`new`, `bless`, `CREATE`, `new-from-pairs`) and `Failure.handled`, which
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
fn range_new(_: &mut Interpreter, t: &Value, args: &[Value], named: Named<'_>) -> Answer {
    is_type(t, "Range").then(|| Interpreter::range_new_late(&joined(args, named)))
}

// Cost: O(f), f = files named.
fn argfiles_new(i: &mut Interpreter, t: &Value, args: &[Value], named: Named<'_>) -> Answer {
    is_type(t, "IO::ArgFiles").then(|| Ok(i.argfiles_new_late(&joined(args, named))))
}

// Cost: O(1).
fn handled(_: &mut Interpreter, t: &Value, args: &[Value], _: Named<'_>) -> Answer {
    if !crate::value::failure_class::is_failure_value(t) {
        return None;
    }
    Interpreter::failure_handled_late(t, args).map(Ok)
}

// Cost: O(p), p = pairs given.
fn new_from_pairs(i: &mut Interpreter, t: &Value, args: &[Value], named: Named<'_>) -> Answer {
    Some(i.dispatch_new_from_pairs(t, joined(args, named)))
}

// Cost: O(a) plus the class's construction (BUILD/TWEAK chain).
fn new(i: &mut Interpreter, t: &Value, args: &[Value], named: Named<'_>) -> Answer {
    Some(i.dispatch_new(t.clone(), joined(args, named)))
}

// Cost: as `Interpreter::mu_create`.
fn create(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    i.mu_create(t)
}

// Cost: O(a) plus the class's construction (BUILD/TWEAK chain).
fn bless(i: &mut Interpreter, t: &Value, args: &[Value], named: Named<'_>) -> Answer {
    Some(i.dispatch_bless_call(t, joined(args, named)))
}
