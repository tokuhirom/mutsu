mod dispatch_0arg;
pub(crate) use dispatch_0arg::epoch_nanos;
mod dispatch_1arg;
mod dispatch_2arg;
mod dispatch_3arg;
mod dispatch_variadic;
pub(crate) mod flat;
mod junction;
mod math;
mod rusage;
mod sprintf_fmt;
pub(crate) use rusage::process_rusage;
mod uniparse;

use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value, ValueView};
use dispatch_0arg::native_function_0arg;
pub(crate) use dispatch_1arg::is_cool_numeric_function;
use dispatch_1arg::native_function_1arg;
use dispatch_2arg::native_function_2arg;
use dispatch_3arg::native_function_3arg;
use dispatch_variadic::native_function_variadic;
use sprintf_fmt::native_sprintf;

pub(crate) use crate::value::flat::{deitemize_flat_operand, flat_val};
pub(crate) use flat::{is_join_lazy, join_flat, join_items_threading_junctions};
pub(crate) use junction::build_junction;
pub(crate) use uniparse::uniparse_impl;

// ── Built-in function dispatch ───────────────────────────────────────
/// Try to dispatch a built-in function call.
pub(crate) fn native_function(
    name_sym: Symbol,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    let _region = crate::profile::enter(crate::profile::Region::NativeBuiltin);
    // A plain-variable argument reaches a call site wrapped in a `VarRef` so an
    // `is rw` parameter can bind the caller's container. Nothing in this table
    // binds rw — every handler here is pure Rust over values — and none of them
    // knows the wrapper, so a `VarRef` that survives to here silently falls into
    // the handler's catch-all arm: `abs($n)` answered `0` and `is-prime($n)`
    // answered `False`. `normalize_call_args_for_target` strips the wrapper for
    // an unregistered name, but deliberately keeps it when a user routine of the
    // same name is registered — so declaring any `multi sub abs(...)` (or, as
    // Math::NumberTheory does, `multi sub is-prime(Complex:D)`) left every
    // fall-through-to-core call with a wrapped argument. Strip it here, at the
    // one door into the table, rather than at each of its callers.
    //
    // The wrapper of a free variable owned by a package or class body (`class
    // M { my $m = <a b>; method t { elems($m) } }`) carries that store's
    // shared cell, not the value (`exec_wrap_var_ref_op`), so read through the
    // cell too: a raw `ContainerRef` is one opaque item to every handler, and
    // `elems($m)` answered 1, `sort($m)` Nil, `any($m)` a one-element junction.
    // An earlier strip (`normalize_call_args_for_target`) can leave that bare
    // cell behind, so a `ContainerRef` argument is read through as well.
    let unwrapped: Option<Vec<Value>> = args
        .iter()
        .any(|a| a.is_varref() || a.is_container_ref())
        .then(|| {
            args.iter()
                .map(|a| a.unwrap_varref().clone().into_deref())
                .collect()
        });
    let args: &[Value] = unwrapped.as_deref().unwrap_or(args);
    let name = name_sym.as_str();
    let bound = crate::builtins::parameters::bind_arguments(name, args);
    let args: &[Value] = bound.as_deref().unwrap_or(args);
    // Junction constructors are pure value assembly (no autothreading: the
    // constructor wraps its arguments). Route every arity here.
    if matches!(name, "any" | "all" | "one" | "none") {
        // The one operand is a list still to run: the interpreter runs it.
        if let [only] = args
            && matches!(only.view(), ValueView::LazyList(_))
        {
            return None;
        }
        return Some(Ok(build_junction(name, args.to_vec())));
    }
    // Always-variadic functions: route regardless of arity.
    // zip:with needs interpreter access (for calling the combiner), so return None
    // when a :with Pair is present to fall through to the interpreter.
    if name == "sum" {
        return native_function_variadic(name, args);
    }
    // chrs(*@codes) is variadic; route every arity through the variadic arm so
    // chrs(72,105) etc. are reachable (not just the 4+ arg path).
    if name == "chrs" {
        return native_function_variadic(name, args);
    }
    // pack/unpack take a template plus a variable item list; route every arity.
    if name == "pack" || name == "unpack" {
        return native_function_variadic(name, args);
    }
    if name == "zip" {
        if args
            .iter()
            .any(|a| matches!(a.view(), ValueView::Pair(k, _) if k == "with"))
        {
            return None;
        }
        return native_function_variadic(name, args);
    }
    // `next(LABEL)` / `last(LABEL)` / `redo(LABEL)` and the `next |c` slip:
    // the routine forms of loop control. They never return a value.
    // Cost: O(1).
    if let Some(control) = match name {
        "next" => Some(crate::value::Control::Next),
        "last" => Some(crate::value::Control::Last),
        "redo" => Some(crate::value::Control::Redo),
        _ => None,
    } {
        return Some(Err(crate::builtins::label::loop_control_call(
            control, args,
        )));
    }
    // `pick($n, +values)` / `roll($n, +values)`: past the count, every
    // argument is one element (`pick(*, 1, 2, 3)`); the single-argument form
    // (`pick(2, @list)`) keeps the one-arg rule in the 2-arg arm. No value
    // (`pick(2, |@empty)`) is an empty list.
    // Cost: O(k), k = number of value arguments.
    if matches!(name, "pick" | "roll") && (args.len() > 2 || args.len() == 1) {
        return native_function_2arg(name, &args[0], &Value::array(args[1..].to_vec()));
    }
    if name == "split" {
        return crate::builtins::split::native_split_function(args);
    }
    if name == "sprintf" || name == "zprintf" {
        return native_sprintf(args, name == "zprintf");
    }
    match args.len() {
        0 => native_function_0arg(name),
        1 => native_function_1arg(name, &args[0]),
        2 => native_function_2arg(name, &args[0], &args[1]),
        3 => native_function_3arg(name, &args[0], &args[1], &args[2]),
        _ => native_function_variadic(name, args),
    }
}
