//! ADR-0067, the argument producer: does a named routine bind its Nth
//! positional argument to the *caller's container*?
//!
//! This is the gate behind [`crate::opcode::OpCode::MarkRwArgRefContext`]. The
//! consuming side of argument position was never broken — the binder already
//! accepts a bare `ContainerRef` argument as a writable lvalue
//! (`binding_signature.rs`) — what was missing is a producer: an attribute
//! accessor read compiles to a value copy in argument position, so
//! `sub g($y is rw) { $y = 9 }; g($c.v)` died with "expects a writable
//! container" while raku wrote `9`, and the `is raw` twin
//! (`sub f(\x) is raw { x }; f($c.v) = 9`) silently dropped the write.
//!
//! The question is a property of the *declaration*, exactly as
//! [`crate::runtime::Interpreter::routine_is_rw_capable`] is, so it is answered
//! from `ParamDef` rather than from anything about the argument value. It reads
//! the same `ParamDef::binds_caller_container` predicate the binder itself uses
//! to decide whether to install the shared cell, so the gate and the consumer
//! cannot disagree about what "binds a container" means.

use crate::compiled_lazy::RoutineBodySlot;
use super::*;

impl Interpreter {
    /// Whether any registered candidate named `name` declares a parameter at
    /// positional index `positional` that binds the caller's container
    /// (`is rw`, `is raw`, or a sigil-less `\x`).
    ///
    /// Deliberately over-approximating across a `multi`'s candidates: which one
    /// a call lands on depends on argument *types*, and the arguments are still
    /// being evaluated when this runs. Over-approximating is the safe direction
    /// because the consumer is narrow — `try_fast_accessor_read`'s `want_ref`
    /// branch hands back a container only for a zero-argument read of a public
    /// `is rw` scalar attribute accessor, and every other dispatch ignores the
    /// flag — so a spurious `true` costs one attribute promotion, while a
    /// spurious `false` would silently switch the feature off.
    pub(crate) fn named_routine_binds_container_at(
        &mut self,
        name: &str,
        positional: usize,
    ) -> bool {
        let keys = self.fn_keys_for_base(name);
        self.types.keys_bind_container_at(&keys, positional)
    }

    /// [`Self::named_routine_binds_container_at`] for a caller that already
    /// holds the callee name's `Symbol`. `MarkRwArgRefContext` carries the name
    /// as a string constant, so `CompiledCode::const_sym` hands the symbol over
    /// and the `&str` form's `to_string()` + re-intern both disappear (#7766).
    pub(crate) fn named_routine_binds_container_at_sym(
        &mut self,
        name: &str,
        name_sym: crate::symbol::Symbol,
        positional: usize,
    ) -> bool {
        let keys = self.fn_keys_for_base_sym(name, name_sym);
        self.types.keys_bind_container_at(&keys, positional)
    }

    /// [`Self::named_routine_binds_container_at_sym`] that tells "no routine
    /// of this name is registered" (`None`) apart from "none binds a
    /// container" (`Some(false)`), for a caller with a fallback of its own —
    /// `RwArgCallee::Named`, which then asks the lexical `&name`.
    pub(crate) fn registered_routine_binds_container_at_sym(
        &mut self,
        name: &str,
        name_sym: crate::symbol::Symbol,
        positional: usize,
    ) -> Option<bool> {
        let keys = self.fn_keys_for_base_sym(name, name_sym);
        if keys.is_empty() {
            return None;
        }
        Some(self.types.keys_bind_container_at(&keys, positional))
    }

    /// Whether any registered candidate of the routine `name` takes a native
    /// type (`byte`, `int`, `uint8`, ...) as its `positional`-th positional
    /// parameter (ADR-15309: a `Buf` element argument is a native container
    /// for exactly such a callee).
    // Cost: O(c), c = registered candidates of the name.
    pub(crate) fn routine_takes_native_at(
        &mut self,
        name: &str,
        name_sym: crate::symbol::Symbol,
        positional: usize,
    ) -> bool {
        if positional == crate::opcode::RWARG_POSITIONAL_UNKNOWN as usize {
            return false;
        }
        let keys = self.fn_keys_for_base_sym(name, name_sym);
        let registry = self.types.routines();
        keys.iter().any(|k| {
            registry.functions.get(k).is_some_and(|def| {
                def.param_defs
                    .iter()
                    .filter(|p| !p.named)
                    .nth(positional)
                    .and_then(|p| p.type_constraint.as_deref())
                    .is_some_and(|tc| {
                        let base = crate::runtime::types::strip_type_smiley(tc).0;
                        crate::native_types::native_family(base).is_some()
                    })
            })
        })
    }

}

/// Whether a call of `def` binds the container of its `positional`-th
/// positional argument, or of a named argument for
/// [`crate::opcode::RWARG_NAMED`].
// Cost: O(p), p = parameters.
pub(crate) fn routine_binds_container_at(
    def: &crate::ast::FunctionDef,
    positional: usize,
) -> bool {
    (if positional == crate::opcode::RWARG_NAMED as usize {
        named_binds_container(&def.param_defs)
    } else {
        positional_binds_container_at(def.param_defs.iter().filter(|p| !p.named), positional)
    })
    // A body that reads its call capture sees every argument's
    // container (`runtime::call_capture`, #12839).
    || def
        .routine_body()
        .is_some_and(|body| body.get().code.uses_capture)
}

/// Whether the `positional`-th of `params` (a signature's positional
/// parameters, in order) binds the caller's container. For
/// [`crate::opcode::RWARG_POSITIONAL_UNKNOWN`] — an argument after a `|slip`,
/// whose index is only known at run time — whether *any* of them does: the
/// over-approximating direction, as for a `multi`'s candidates.
// Cost: O(p), p = the signature's positional parameters.
pub(crate) fn positional_binds_container_at<'a>(
    mut params: impl Iterator<Item = &'a crate::ast::ParamDef>,
    positional: usize,
) -> bool {
    let (positional, asked) = split_positional(positional);
    if positional == crate::opcode::RWARG_POSITIONAL_UNKNOWN as usize {
        return params.any(|p| {
            param_takes_container(p, false)
                || asked == ArgAsked::Accessor && slurpy_shows_containers(p)
        });
    }
    for (at, p) in params.enumerate() {
        // A slurpy takes every argument from its own place on.
        if asked == ArgAsked::Accessor && slurpy_shows_containers(p) {
            return true;
        }
        if at == positional || p.is_variadic() && !p.name.starts_with('%') {
            return param_takes_container(p, asked == ArgAsked::Slice);
        }
    }
    false
}

/// What a signature index asks about its argument.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum ArgAsked {
    /// Its own container.
    Container,
    /// The containers of its elements too ([`crate::opcode::RWARG_SLICE`]).
    Slice,
    /// Its own container, which a `*@x` may show as well
    /// ([`crate::opcode::RWARG_ACCESSOR`]).
    Accessor,
}

/// `positional`, the operand of a `MarkRwArgRefContext*` op, as the question
/// about the argument of a call without arguments (`f($c.a)`).
// Cost: O(1).
pub(crate) fn accessor_positional(positional: u32) -> u32 {
    match positional {
        crate::opcode::RWARG_POSITIONAL_UNKNOWN => crate::opcode::RWARG_ACCESSOR_UNKNOWN,
        index if index < crate::opcode::RWARG_ACCESSOR => index + crate::opcode::RWARG_ACCESSOR,
        other => other,
    }
}

/// Whether `p` is a `*@x` whose body may observe which arguments came in a
/// container (#23158): an argument that hands out its container then does so,
/// and the elements of the others are bare.
// Cost: O(1).
pub(crate) fn slurpy_shows_containers(p: &crate::ast::ParamDef) -> bool {
    p.slurpy && p.elems_exposed && p.name.starts_with('@')
}

/// The signature index in `positional`, and what is asked about it.
// Cost: O(1).
pub(crate) fn split_positional(positional: usize) -> (usize, ArgAsked) {
    let slice = crate::opcode::RWARG_SLICE as usize;
    let accessor = crate::opcode::RWARG_ACCESSOR as usize;
    if positional == crate::opcode::RWARG_ACCESSOR_UNKNOWN as usize {
        let unknown = crate::opcode::RWARG_POSITIONAL_UNKNOWN as usize;
        (unknown, ArgAsked::Accessor)
    } else if positional >= crate::opcode::RWARG_NAMED as usize || positional < accessor {
        (positional, ArgAsked::Container)
    } else if positional >= slice {
        (positional - slice, ArgAsked::Slice)
    } else {
        (positional - accessor, ArgAsked::Accessor)
    }
}

/// Whether `p` needs the caller's container of its argument or, with
/// `of_slice`, the containers of the argument's elements.
// Cost: O(t), t = traits.
pub(crate) fn param_takes_container(p: &crate::ast::ParamDef, of_slice: bool) -> bool {
    p.binds_caller_container() || p.collects_containers() || p.is_does_target() || (of_slice && p.takes_element_containers())
}

/// Whether a signature takes a named argument by the caller's container: a
/// named `is rw`/`is raw` parameter, a bare `|c` capture that forwards it
/// (#20421), or a `*%o` whose elements the body may write or pass on (#23305).
/// The gate for [`crate::opcode::RWARG_NAMED`].
// Cost: O(q), q = the signature's parameters.
pub(crate) fn named_binds_container(params: &[crate::ast::ParamDef]) -> bool {
    params.iter().any(|p| {
        (p.named && p.binds_caller_container())
            || p.is_plain_capture()
            || (p.slurpy && p.name.starts_with('%') && (p.elems_exposed || p.elems_slipped))
    })
}

impl crate::runtime::type_state::TypeState {
    /// Shared body of the entry points above.
    fn keys_bind_container_at(
        &mut self,
        keys: &[crate::symbol::Symbol],
        positional: usize,
    ) -> bool {
        if keys.is_empty() {
            return false;
        }
        let registry = self.routines();
        keys.iter().any(|k| {
            registry
                .functions
                .get(k)
                .is_some_and(|def| routine_binds_container_at(def, positional))
        })
    }
}
