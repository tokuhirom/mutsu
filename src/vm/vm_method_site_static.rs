//! The method-site lane's static checks, decided once per call site.
//!
//! `site_lane_answer` used to ask on every call a handful of questions whose
//! answers depend only on the call site, never on the values it is called
//! with:
//! - whether any built-in row is named by the method at this arity;
//! - whether the site is a `map`/`grep`/`first` on an `@` variable (left to
//!   the rw-writeback dispatch);
//! - whether the receiver variable is an `@!`/`%!` attribute, whose container
//!   a mutating method may have to be stored back into (a method that only
//!   reads it has nothing to store);
//! - whether every argument source is positional;
//! - for an inline receiver, whether the name is one the full path treats
//!   specially (`perl`, `throw`, ...);
//! - whether an element producer's list (`@a.sort`) goes where its element
//!   containers matter, which only the full path hands out.
//!
//! Together these cost ~250 instructions per call (a constant-pool string
//! compare per name, an argument-descriptor walk). They are a pure function of
//! the chunk, so they are now computed once per chunk into
//! [`CompiledCode::method_site_static`] and read as one indexed load
//! (ADR-18357 stage 3). The dynamic questions (pending writebacks, a user
//! `find_method`, the receiver's shape, the registry generation, the
//! arguments' types) are still asked per call.

use super::*;
use crate::builtins::method_table;

/// The most arguments a lane-answered call takes (the lane copies them into a
/// buffer this long).
pub(super) const MAX_LANE_ARITY: usize = 2;

/// Names an inline-receiver `CallMethod` always leaves to the full path.
const INLINE_RECEIVER_FULL_PATH: [&str; 5] =
    ["perl", "throw", "of", "package_at_key", "ASSIGN-KEY"];

/// Whether `name` called on `@!x` or `%!h` may leave the attribute a container
/// to take back: it writes the aggregate, hands out the containers of its
/// elements (`ELEMENT_PRODUCERS`), or asks for the variable itself.
// Cost: O(|name|).
fn attribute_takes_back(name: &str) -> bool {
    super::vm_element_producers::ELEMENT_PRODUCERS.contains(&name)
        || matches!(
            name,
            "push"
                | "pop"
                | "shift"
                | "unshift"
                | "append"
                | "prepend"
                | "splice"
                | "STORE"
                | "VAR"
        )
        || ["ASSIGN-", "BIND-", "DELETE-"]
            .iter()
            .any(|prefix| name.starts_with(prefix))
}

/// Whether the static half of the lane admits the method call at
/// `code.ops[ip]` (see the module doc). `false` for any other op.
// Cost: O(1) after the first call per chunk (a `OnceLock` acquire and an
// indexed load); the first call is O(o + a), o = ops, a = argument
// descriptors' entries.
#[inline]
pub(super) fn method_site_static_ok(code: &CompiledCode, ip: usize) -> bool {
    code.method_site_static
        .get_or_init(|| {
            (0..code.ops.len())
                .map(|i| compute_method_site_static(code, i))
                .collect()
        })
        .get(ip)
        .copied()
        .unwrap_or(false)
}

// Cost: O(a), a = the site's argument descriptor entries.
fn compute_method_site_static(code: &CompiledCode, ip: usize) -> bool {
    let (name_idx, arity, target_name_idx, arg_sources_idx) = match code.ops[ip] {
        OpCode::CallMethodMut {
            name_idx,
            arity,
            target_name_idx,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx,
            ..
        } => (name_idx, arity, Some(target_name_idx), arg_sources_idx),
        OpCode::CallMethod {
            name_idx,
            arity,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx,
        } => (name_idx, arity, None, arg_sources_idx),
        _ => return false,
    };
    let arity = arity as usize;
    let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
    arity <= MAX_LANE_ARITY
        // Most calls name a method no row has.
        && method_table::names_a_row(code.const_sym(name_idx), arity)
        // A callback that binds `$_` rw writes back into the named array
        // (`@a.map({ $_++ })`), or a Pair value into the named hash
        // (`%h.map({ .value = 1 })`, #21876): the rw dispatch must see the
        // call (ADR-11276 §9.60). An inline receiver has no name to write
        // back to: its row maps over the element containers itself.
        && !(matches!(name, "map" | "grep" | "first")
            && target_name_idx.is_some_and(|t| crate::vm::vm_value_helpers::const_str(code, t).starts_with(['@', '%'])))
        // A property of the receiver variable, not of the method.
        && !(target_name_idx
            .is_some_and(|t| crate::vm::vm_var_assign_computed_attr::is_array_hash_attr_twigil(crate::vm::vm_value_helpers::const_str(code, t)))
            && attribute_takes_back(name)
            && !(arity == 0
                && matches!(name, "sort" | "reverse")
                && (only_values_read(code, ip) || copied_into_array(code, ip)))
            // With a comparator it answers values (`vm_callback_row_lane`).
            && !(arity == 1 && name == "sort"))
        && (target_name_idx.is_some() || !INLINE_RECEIVER_FULL_PATH.contains(&name))
        && (arity != 0
            || !matches!(name, "sort" | "reverse" | "Seq")
            || only_values_read(code, ip)
            || copied_into_array(code, ip))
        && (arity == 0
            || arg_sources_idx.is_none_or(|idx| site_args_are_positional(code, idx)))
}

/// Whether the instruction after the call at `ip` reads only the values of the
/// list it answers (`@a.sort.join(",")`, `say @a.reverse`). Anything else may
/// write through its element containers (`@a.sort.map({ $_ = 9 })`).
// Cost: O(1).
fn only_values_read(code: &CompiledCode, ip: usize) -> bool {
    let reader = match code.ops.get(ip + 1) {
        Some(OpCode::Say(_) | OpCode::Put(_) | OpCode::Print(_)) => return true,
        // The argument of `.join(",")`.
        Some(OpCode::LoadConst(_)) => ip + 2,
        _ => ip + 1,
    };
    let Some(OpCode::CallMethod { name_idx, .. }) = code.ops.get(reader) else {
        return false;
    };
    matches!(
        crate::vm::vm_value_helpers::const_str(code, *name_idx),
        "join" | "elems" | "sum" | "Str" | "gist" | "raku" | "Int" | "Bool" | "fmt"
    )
}

/// Whether the list the call at `ip` answers goes straight into an `@`
/// variable, which stores the values in containers of its own (#24442):
/// `my @b = @a.reverse`, `my Int @b = @a.sort`, `@!b = @a.sort`. A `:=` has a `MarkBindContext`
/// between the call and the store, so it is not matched.
// Cost: O(1).
fn copied_into_array(code: &CompiledCode, ip: usize) -> bool {
    let store = match code.ops.get(ip + 1) {
        Some(OpCode::CheckReadOnly(..) | OpCode::TypeCheck(..)) => ip + 2,
        _ => ip + 1,
    };
    match code.ops.get(store) {
        Some(OpCode::SetLocalDecl { slot, .. } | OpCode::SetLocal(slot)) => code
            .locals
            .get(*slot as usize)
            .is_some_and(|name| name.starts_with('@')),
        // A variable of an enclosing scope, or an attribute.
        Some(OpCode::SetGlobal(name_idx, _)) => {
            crate::vm::vm_value_helpers::const_str(code, *name_idx).starts_with('@')
        }
        _ => false,
    }
}

/// Whether a call site's argument-source descriptor (see
/// `Compiler::add_arg_sources_constant`) names only positional arguments: no
/// named argument (`FALSE`, or an array led by it) and no `|` spread
/// (`TRUE`). A named argument reaches the stack as a `Pair`, which
/// `plain_args` refuses anyway; the spread is refused because it changes the
/// argument count at run time.
// Cost: O(a), a = arguments of the site.
fn site_args_are_positional(code: &CompiledCode, idx: u32) -> bool {
    let ValueView::Array(items, ..) = code.constants[idx as usize].view() else {
        return false;
    };
    items.iter().all(|item| {
        matches!(
            item.view(),
            ValueView::Nil | ValueView::Str(_) | ValueView::Pair(..)
        )
    })
}
