//! `Str.subst-mutate` and `Str.substr-rw` (ADR-11276 §9.23): the two `Str`
//! methods that write the variable they were called on.
//!
//! Both need a binding. A string is immutable, so `subst-mutate` replaces the
//! value held under the name (`ReceiverPlace::assign`, which writes both halves
//! of the VM's dual store), and `substr-rw` hands back a write-through `Proxy`
//! that splices into the variable. A receiver with no name, a package-qualified
//! name or a receiver that is not a plain `Str` declines and takes the
//! cascades, as the arms they replace did.

use crate::builtins::method_table::{Handler, MethodRow, Named, ReceiverPlace, RowFlags};
use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value, ValueView};

/// `subst-mutate` takes the pattern, the replacement and the `.subst` adverbs
/// (`:g`, `:i`, `:x`, ...), which are the pattern's own named arguments, so the
/// row binds every named argument; the row is slurpy from zero so a call with
/// too few positionals reaches `.subst`'s own error. `substr-rw` takes the
/// window's offset and length.
pub(super) static ROWS: &[MethodRow] = &[
    MethodRow {
        owner: "Str",
        name: "subst-mutate",
        arity: 0,
        handler: Handler::Mut(subst_mutate_row),
        flags: RowFlags::SLURPY.or(RowFlags::ANY_NAMED),
        named: &[],
    },
    MethodRow {
        owner: "Str",
        name: "substr-rw",
        arity: 0,
        handler: Handler::Mut(substr_rw_row),
        flags: RowFlags::SLURPY,
        named: &[],
    },
    // `Cool.subst-mutate` (6.c, deprecated in 6.d but still there) works on the
    // invocant's `.Str` and stores the result back as that `Str`; a `Str`
    // receiver reaches `Str`'s row first.
    MethodRow {
        owner: "Cool",
        name: "subst-mutate",
        arity: 0,
        handler: Handler::Mut(cool_subst_mutate_row),
        flags: RowFlags::SLURPY.or(RowFlags::ANY_NAMED),
        named: &[],
    },
    // `Cool` declares `substr-rw` too; a `Str` receiver reaches `Str`'s row first.
    MethodRow {
        owner: "Cool",
        name: "substr-rw",
        arity: 0,
        handler: Handler::Mut(substr_rw_row),
        flags: RowFlags::SLURPY,
        named: &[],
    },
];

/// `$s.subst-mutate(pattern, replacement, ...)` substitutes in place (like
/// `s///`) and returns the value `s///` would set in `$/`: a Match for a
/// single hit, `Nil` when nothing matched, or a List of
/// Matches under `:g`. Reuses the `.subst` machinery for the new string and the
/// `.match` machinery for the return, then writes the new string back to the
/// variable.
// Cost: O(n + r), n = chars of the string, r = chars of the replacement, plus
// the cost of the match (the string is rebuilt, as Rakudo's strings are
// immutable too).
fn subst_mutate_row(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    if !matches!(place.value().view(), ValueView::Str(_)) {
        return None;
    }
    // `Str.subst-mutate` binds its invocant as a writable container: a
    // receiver with no binding and no location (a literal, a read-only
    // accessor's value) matches no candidate.
    let writable = match place.name() {
        Some(name) => !interp.name_is_readonly_binding(name),
        None => place.receiver_cell().is_some(),
    };
    if !writable {
        return Some(Err(
            crate::runtime::methods_signature_errors::builtin_method_needs_mutable(
                place.value(),
                "subst-mutate",
                args,
            ),
        ));
    }
    let target = place.value().clone();
    // `.subst` and `.match` read the adverbs among their arguments.
    let mut all = args.to_vec();
    all.extend_from_slice(named.pairs());
    Some(subst_mutate(interp, place, target, &all, true))
}

/// `$cool.subst-mutate(...)` on a `Cool` that is no `Str` (an `IO::Path`, an
/// `Int`): rakudo's `Cool.subst-mutate` substitutes in the invocant's `.Str`
/// and leaves that `Str` in the variable when something matched; a miss
/// leaves the invocant as it was.
// Cost: see `subst_mutate_row`, plus the invocant's stringification.
fn cool_subst_mutate_row(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    if matches!(place.value().view(), ValueView::Str(_))
        || (place.name().is_none() && place.receiver_cell().is_none())
    {
        return None;
    }
    if place
        .name()
        .is_some_and(|name| interp.name_is_readonly_binding(name))
    {
        return Some(Err(
            crate::runtime::methods_signature_errors::builtin_method_needs_mutable(
                place.value(),
                "subst-mutate",
                args,
            ),
        ));
    }
    let target = Value::str(place.value().to_string_value());
    let mut all = args.to_vec();
    all.extend_from_slice(named.pairs());
    Some(subst_mutate(interp, place, target, &all, false))
}

/// The body of [`subst_mutate_row`]. The new string is stored back always for
/// a `Str` (`store_on_miss`), and only on a match for another `Cool`.
// Cost: see `subst_mutate_row`.
fn subst_mutate(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    target: Value,
    args: &[Value],
    store_on_miss: bool,
) -> Result<Value, RuntimeError> {
    if crate::runtime::methods_string_subst_overlap::wants_overlapping_matches(args) {
        let (new_text, found) = interp.subst_overlapping(&target, args)?;
        if store_on_miss || found.truthy() {
            store_receiver(interp, place, Value::str(new_text))?;
        }
        return Ok(found);
    }
    let new_str = crate::runtime::runtime_init::surface_regex_error(
        interp.dispatch_subst(target.clone(), args),
    )?;
    // `.match` takes the pattern + adverbs but not the replacement (the 2nd
    // positional), so drop the replacement when building its args.
    let mut match_args: Vec<Value> = Vec::new();
    let mut positional_seen = 0;
    for arg in args {
        if arg.is_string_pair_value() {
            match_args.push(arg.clone());
        } else {
            positional_seen += 1;
            if positional_seen != 2 {
                match_args.push(arg.clone());
            }
        }
    }
    let pattern = args
        .iter()
        .find(|arg| !matches!(arg.view(), ValueView::Pair(..)))
        .map(|arg| arg.deref_container().clone().without_regex_roles());
    let published = pattern.is_some_and(|pattern| {
        matches!(
            pattern.view(),
            ValueView::Str(_)
                | ValueView::Regex(_)
                | ValueView::RegexWithAdverbs(_)
                | ValueView::Routine { is_regex: true, .. }
        )
    });
    let ret = if published {
        // `dispatch_subst` left the matches in `$/`. A second match would run
        // the code blocks of a regex again, and a literal through the regex
        // engine could accept a codepoint inside a grapheme. A failed literal
        // `s///` leaves `$/` as `Any`; the method answers `Nil`.
        match interp.env().get("/").map(Value::deref_container) {
            Some(m) if !m.is_nil() && !matches!(m.view(), ValueView::Package(_)) => {
                m.into_descalarized().deitemize_element()
            }
            _ => Value::NIL,
        }
    } else {
        // Rakudo answers `Nil` for a miss (`:g`/`:x` answer an empty list),
        // which is exactly what `.match` returns.
        interp.dispatch_match_method(target, &match_args)?
    };
    if store_on_miss || ret.truthy() {
        store_receiver(interp, place, new_str)?;
    }
    Ok(ret)
}

/// Store the string `new_str` where the invocant of `subst-mutate` is held.
// Cost: O(1), plus the container's constraint check.
fn store_receiver(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    new_str: Value,
) -> Result<(), RuntimeError> {
    match place.receiver_cell() {
        // An element or an `is rw` attribute reached as a location
        // (`@a[0].subst-mutate`, `$o.s.subst-mutate`): a store that
        // obeys the container's constraint like any assignment to it.
        Some(cell) => {
            if let Some(Err(err)) = interp.assign_lvalue_container(cell, new_str) {
                return Err(err);
            }
        }
        None => place.assign(interp, new_str),
    }
    Ok(())
}

pub(crate) use crate::compile_shared::writes_receiver_value;

/// `$s.substr-rw(...)` outside an assignment: hand back the same write-through
/// `Proxy` the sub form `substr-rw($s, ...)` returns, so a bound
/// `my $r := $s.substr-rw(1, 1); $r = "Y"` splices into `$s` (#9200). The
/// string is held by a plain (not package-qualified) variable, an element or an
/// `is rw` attribute; one that no container holds is refused.
// Cost: O(n), n = chars of the receiver (the Proxy's range is resolved against
// it once).
fn substr_rw_row(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    // A `Str` or a `but`-mixed one (`"abc" but R`, whose roles may add an
    // `AT-POS` that calls `SELF.substr-rw`). A number is read as its text.
    let is_str = match place.value().descalarize().view() {
        ValueView::Int(_) | ValueView::BigInt(_) | ValueView::Num(_) | ValueView::Rat(..) => true,
        ValueView::Str(_) => true,
        // A List a `$` holds is read as its text too.
        ValueView::Array(..) => true,
        ValueView::Mixin(inner, _) => matches!(inner.view(), ValueView::Str(_)),
        _ => false,
    };
    if !is_str {
        return None;
    }
    if let Some(cell) = place.receiver_cell() {
        // An element or an `is rw` attribute: the Proxy aliases its cell.
        if cell.is_container_ref() {
            return Some(interp.make_substr_rw_proxy(cell.clone(), args));
        }
        return None;
    }
    let Some(name) = place.name().map(str::to_string) else {
        // A literal, or what a routine returned: nothing to write into.
        return Some(Err(RuntimeError::requires_writeable_container("substr-rw")));
    };
    if crate::qualified::is_qualified(Symbol::intern(&name)) {
        return None;
    }
    // The Proxy aliases the variable's shared cell, so both of its closures are
    // shared compiled bodies and none names the variable (#14572). A call that
    // did not come through the VM has no chunk to box the variable in.
    let code = place.code()?;
    if name.starts_with(['@', '%', '&']) {
        return None;
    }
    let mut cell =
        interp.capture_rw_arg_cell(code, &name, place.value().descalarize().clone(), None);
    if !cell.is_container_ref() {
        // Not a local of this frame: a captured outer scalar.
        cell = interp.capture_outer_scalar_cell(&name)?;
    }
    Some(interp.make_substr_rw_proxy(cell, args))
}
