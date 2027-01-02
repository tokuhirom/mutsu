use super::*;
use crate::meta_ns::MetaNs;
use crate::symbol::Symbol;

pub(crate) mod arity_message;
mod args_matching;
mod args_nominal;
mod readonly_reflection;
mod args_matching_simple;
pub(crate) mod where_predicate;
pub(crate) use args_matching_simple::unwrap_varref_value_for_dispatch;
mod binding_helpers;
mod constraint_type_arg;
mod builtin_shadow;
mod binding_signature;
mod checked_param_copy;
mod caller_slot_promote;
mod candidate_captures;
mod capture_param_containers;
pub(in crate::runtime) use capture_param_containers::CaptureSource;
pub(crate) use capture_param_containers::BARE_NAMED_SOURCE;
mod coercion;
mod coercion_bind;
pub(crate) mod compound_suffix_index;
pub(crate) use coercion_bind::CoercionBindError;
mod meta_parameterized;
pub(crate) use meta_parameterized::split_parameterization;
pub(crate) mod metamodel_how_roles;
mod native_backed_class;
mod nominal_sym;
pub(crate) mod matched_defaults;
mod object_hash_key;
mod omitted_optional;
mod package_type_behind_lexical;
pub(crate) use package_type_behind_lexical::pinned_type_name;
mod param_exprs;
mod param_mismatch;
mod readonly_capture;
mod role_candidate;
mod mixin_type_object_class;
mod callable_mixin_match;
mod minted_type_publication;
mod mixin_compose_lock;
mod role_mixin_class;
mod role_set;
pub(in crate::runtime) use role_set::{
    anonymous_role_display, attribute_conflict_error, attribute_spelling, only_and_multi_message,
    unimplemented_multi_error, unresolved_method_error, unresolved_multi_error,
};
mod roles;
mod role_application;
mod role_initial_value;
pub(crate) use role_initial_value::mixed_in_constraint;
pub(crate) mod running_package;
mod signature;
pub(in crate::runtime) use signature::where_constraint_matches;
pub(crate) mod slurpy_lazy;
mod subset_predicate_call;
mod topic_compare;
mod lexical_type_identity;
mod type_matching;
mod uni_type_check;
mod where_clause;
pub(crate) use type_matching::is_core_scalar_check_name;
pub(crate) use type_matching::split_generic_args;
mod type_matching_static;
mod type_registry;

// Re-export public items from submodules
pub(crate) use binding_signature::is_multidim_slice_cells;
pub(crate) use binding_signature::missing_required_named_message;
pub(crate) use binding_signature::param_display_name;
pub(crate) use binding_signature::{read_assigned_slurpy_item, read_slurpy_item};
pub(crate) use param_mismatch::named_param;
pub(crate) use binding_signature::surplus_positional_error;
pub(crate) use binding_signature::bare_named_values;
pub(crate) use binding_signature::{ArgSourcesFrom, CalleeArgsUsage};
pub(crate) use coercion::{
    coerce_impossible_error, coerce_value, coercion_method_absent, diagnostic_type_name, is_coercion_constraint,
    is_failure_value, parse_coercion_type,
};
pub(crate) use native_backed_class::box_native_backing;
pub(crate) use role_candidate::role_candidate_type_name;
pub(in crate::runtime) use signature::{
    bind_named_rename_sub_signature, bind_sub_signature_from_value, is_pair_item, named_part_of_capture,
    collect_nested_named_alias_keys, nested_named_alias_has_key, encode_slurpy_rw_param, indexed_varref_from_value,
    is_named_rename_sub_signature,
    sub_signature_matches_value, sub_signature_target_from_remaining_args, varref_from_value,
};
// `wrap_native_int_for_binding` is `pub(crate)` (not scoped to `crate::runtime`
// like the re-exports above): the light-call fast paths in `crate::vm` reuse
// it directly (#8686 Phase 0).
pub(crate) use signature::{
    decode_capture_named_rw_param, decode_slurpy_rw_param, flatten_into_slurpy, make_varref_value, unwrap_varref_value,
    wrap_native_int_for_binding,
};
pub(crate) use type_registry::{ROLE_PRETENDS_TO_BE, is_builtin_role_name};
// Internal re-exports used by submodules via `use super::*`
use signature::code_signature_matches_value;

const TEST_CALLSITE_LINE_KEY: &str = "__mutsu_test_callsite_line";
// The parser attaches these to every literal `caller(...)`/`callframe(...)`
// call, unconditionally -- it cannot know at parse time whether the name
// will resolve to the builtin or to a user-declared `sub caller`/`sub
// callframe` shadowing it. The builtins read them straight off the raw
// argument list (`builtin_caller`/`builtin_callframe`, a native dispatch
// path that never reaches the general binder below), so filtering them out
// here is safe for that case and is what stops them from reaching a
// shadowing user sub's signature as a genuine, unexpected named argument
// (issue #9093).
const CALLFRAME_LINE_KEY: &str = "__callframe_line";
const CALLFRAME_BLOCKS_KEY: &str = "__callframe_blocks";

#[inline]
pub(crate) fn is_internal_named_arg(arg: &Value) -> bool {
    fn is_internal_key(key: &str) -> bool {
        matches!(
            key,
            TEST_CALLSITE_LINE_KEY | CALLFRAME_LINE_KEY | CALLFRAME_BLOCKS_KEY
        )
    }
    // The binder asks this of every argument: a tag probe first, so a lazy
    // Match argument is not materialized just to see it is not a Pair.
    if !arg.is_any_pair_value() {
        return false;
    }
    match arg.view() {
        ValueView::Pair(key, _) => is_internal_key(key.as_str()),
        ValueView::ValuePair(key, _) => {
            matches!(key.view(), ValueView::Str(s) if is_internal_key(s.as_str()))
        }
        _ => false,
    }
}

pub(super) fn language_version_is_6e_or_newer(version: &str) -> bool {
    version.starts_with("6.e")
}

// ast-walkers: allow -- recognizes one shape: `.defined`, or a one-statement block of it
pub(super) fn predicate_requires_defined(predicate: &Expr) -> bool {
    match predicate {
        Expr::MethodCall {
            target, name, args, ..
        } => {
            args.is_empty()
                && name.as_str() == "defined"
                && matches!(target.as_ref(), Expr::Var(v) if v == "_")
        }
        Expr::AnonSub { body, .. } => {
            let non_setline: Vec<_> = body.iter().filter(|s| !s.is_marker()).collect();
            non_setline.len() == 1
                && matches!(
                    non_setline[0],
                    crate::ast::Stmt::Expr(expr) if predicate_requires_defined(expr)
                )
        }
        _ => false,
    }
}

pub(crate) use crate::value::missing_param::strip_type_smiley;

/// Whether a parameter typed `constraint` binds a `PositionalBindFailover`
/// value (a Seq) through `.cache` instead of rejecting it (rakudo#4864):
/// `Positional`, `Positional:D` and `Positional:_` do; `Positional:U` (no
/// defined value fits it) and a parameterized `Positional[T]` do not, as on
/// rakudo. The one rule the sub binder and the VM's method fast-bind share.
// Cost: O(1).
pub(crate) fn binds_through_positional_failover(constraint: &str) -> bool {
    matches!(
        strip_type_smiley(constraint.strip_prefix("CORE::").unwrap_or(constraint)),
        ("Positional", None | Some(":D") | Some(":_"))
    )
}

/// Split an object-hash constraint of the form `ValueType{KeyType}` into its
/// value-type and optional key-type parts. A plain constraint (no `{...}`)
/// returns `(constraint, None)`. The value type governs element type checks; the
/// key type governs key constraints.
/// A shaped hash `%h{Str:D; Int}` keys its first dimension by the object
/// hash key type; the remaining dimensions subscript the nested hashes.
// Cost: O(n), n = length of the key spec.
pub(crate) fn first_key_dimension(spec: &str) -> &str {
    spec.split(';').next().unwrap_or(spec).trim()
}

pub(crate) fn split_object_hash_constraint(constraint: &str) -> (&str, Option<&str>) {
    if let Some(open) = constraint.find('{')
        && constraint.ends_with('}')
    {
        let value_type = constraint[..open].trim();
        let key_type = first_key_dimension(&constraint[open + 1..constraint.len() - 1]);
        (value_type, Some(key_type))
    } else {
        (constraint, None)
    }
}

/// Check if a value is "defined" in the Raku sense.
/// Type objects (Package) are undefined; concrete values and instances are defined.
/// `nqp::isconcrete` / `nqp::defined`: is this an object rather than a type
/// object or the VM null? The same answer as [`value_is_defined`] except
/// where Raku's `.defined` deliberately lies about a concrete object: a
/// `Failure` and `Empty` are concrete (rakudo's `nqp::isconcrete` is 1 for
/// both) even though `.defined` is False for them.
// Cost: O(1) (a mixin wrapper recurses once per layer).
pub(crate) fn value_is_concrete(value: &Value) -> bool {
    // A plain instance answers from its header (ADR-22594): a Failure is
    // concrete, any other instance is defined.
    if let Some(class) = value.plain_instance_class() {
        return crate::value::failure_class::is_failure_class(class) || value_is_defined(value);
    }
    // An aggregate takes the `_` arm, from the tag.
    if value.is_array_view_value() || value.is_hash_view_value() {
        return value_is_defined(value);
    }
    match value.view() {
        ValueView::Slip(items) if items.is_empty() => true,
        ValueView::Instance { class_name, .. } if crate::value::failure_class::is_failure_class(class_name) => true,
        ValueView::Mixin(inner, _) => value_is_concrete(inner),
        _ => value_is_defined(value),
    }
}

pub(crate) fn value_is_defined(value: &Value) -> bool {
    // The common kinds answer from the tag or the instance header, without
    // the general view (ADR-22594). Int, Num, Str and Bool are defined; Nil
    // and a type object are not.
    if value.is_scalar_leaf() {
        return !(value.is_nil() || value.is_package_value());
    }
    if let Some(class) = value.plain_instance_class() {
        return !crate::value::failure_class::is_failure_class(class);
    }
    // An Array or a Hash node is defined (the `_` arm).
    if value.is_array_view_value() || value.is_hash_view_value() {
        return true;
    }
    match value.view() {
        ValueView::Nil | ValueView::Package(_) | ValueView::ParametricRole { .. } => false,
        ValueView::Slip(items) if items.is_empty() => false,
        // An itemized value (`$(Int)`) is as defined as the value.
        ValueView::Scalar(inner) => value_is_defined(inner),
        ValueView::Instance { class_name, .. } if crate::value::failure_class::is_failure_class(class_name) => false,
        // An unmaterialized deferred bind token reads as undefined until it is
        // written THROUGH (a later external write to the path does not retro-bind
        // it — see `t/phantom-entry-bind.t`), so do not read through here.
        ValueView::HashEntryRef { .. } => false,
        // A `VarRef` (`Variable.var`) is a transient view of the variable: it
        // is as defined as the value it reads.
        ValueView::VarRef { value, .. } => value_is_defined(value),
        // A `ContainerRef` cell (`:=`-alias, take-rw, promoted element) is
        // transparent to definedness: `$x // …` / `take-rw …[i] // next` must
        // test the *inner* value, not the wrapper, so an undefined element still
        // triggers the `//` fallback even when it has been promoted to a cell.
        //
        // No Raku container can legitimately contain itself, but if mutsu's
        // container machinery ever manages to create such a cycle anyway (see
        // #8507), recursing on `&arc.lock().unwrap()` directly would try to
        // lock the SAME `std::sync::Mutex` again from this thread while the
        // outer guard is still alive and hang forever (`Mutex` is not
        // reentrant) instead of erroring. `gist_value` (`value/gist.rs`)
        // hits the identical hazard for its `ContainerRef` arm and fixes it the
        // same way: clone the contents out and drop the lock BEFORE recursing,
        // and track which cells are currently being unwound on this thread so
        // a cycle is *detected*, not deadlocked on.
        ValueView::ContainerRef(arc) => {
            thread_local! {
                static IN_PROGRESS: std::cell::RefCell<Vec<usize>> =
                    const { std::cell::RefCell::new(Vec::new()) };
            }
            let ptr = crate::gc::Gc::as_ptr(&arc) as usize;
            let is_cycle = IN_PROGRESS.with(|seen| {
                let mut seen = seen.borrow_mut();
                if seen.contains(&ptr) {
                    true
                } else {
                    seen.push(ptr);
                    false
                }
            });
            if is_cycle {
                // A cyclic cell is a real, allocated container (not a type
                // object) — treat it as defined rather than hang or crash on
                // it. The cycle itself is a bug elsewhere; this is only the
                // crash-safety backstop.
                return true;
            }
            let inner = arc.load();
            let result = value_is_defined(&inner);
            IN_PROGRESS.with(|seen| {
                seen.borrow_mut().pop();
            });
            result
        }
        // A role-mixed value (`but`/`does`) is only as defined as what it
        // wraps: `Any but role {...}` is a type object (`:U`), while
        // `Any.new but role {...}` is a concrete instance (`:D`) -- the
        // mixin wrapper itself carries no definedness of its own. Without
        // this arm, EVERY `Mixin` (including one wrapping an undefined
        // `Package`) fell through to the `_ => true` default below and was
        // reported as defined, which broke `:U`-constrained parameter
        // binding for a role-mixed type object (`sub f(Mu:U $x) {...}`
        // rejected `Any but role {...}` as "not a type object").
        ValueView::Mixin(inner, _) => value_is_defined(inner),
        _ => true,
    }
}

impl Interpreter {


















    /// Check if a variable is readonly and return an error if so.
    ///
    /// Which exception this raises is decided by the [`ReadonlyKind`] recorded
    /// when the name was marked, mirroring Rakudo's own three-way split:
    ///
    /// * [`ReadonlyKind::Alias`] — a readonly binding that still has a
    ///   container (non-`is rw` parameter, `for` alias): `X::AdHoc`,
    ///   "Cannot assign to a readonly variable or a value".
    /// * [`ReadonlyKind::Immutable`] — a sigiled variable bound straight to an
    ///   immutable value (`my $x := 42`, `constant $PI`, a literal topic):
    ///   `X::AdHoc`, "Cannot assign to an immutable value".
    /// * [`ReadonlyKind::ImmutableValue`] — the name denotes the value itself
    ///   (sigilless `constant PI`, `is List` array): `X::Assignment::RO`,
    ///   "Cannot modify an immutable TYPE (VALUE)".
    /// * [`ReadonlyKind::ImmutableDeep`] — same wording as `Immutable` for a
    ///   plain `$_ = ...`; the extra method-mutation refusal it carries is
    ///   checked separately, at the method-lvalue dispatch site.
    /// * [`ReadonlyKind::TypeObject`] — a sigiled variable bound straight to a
    ///   type object (`$s := IB`): `X::AdHoc`, "assign requires a concrete
    ///   object (got a IB type object instead)".
    pub(crate) fn check_readonly_for_modify(&self, name: &str) -> Result<(), RuntimeError> {
        self.check_readonly_for_modify_sym(name, Symbol::intern(name))
    }

    /// [`Self::check_readonly_for_modify`] for a caller that already holds the
    /// name's `Symbol` (a `SetLocal` slot, a `SetGlobal` constant, a bound
    /// parameter). The `&str` is still needed for the cold error message; the
    /// hot path is the `readonly_vars` probe, which the `&str` entry point
    /// re-hashed the name for on every store (#7736).
    pub(crate) fn check_readonly_for_modify_sym(
        &self,
        name: &str,
        name_sym: Symbol,
    ) -> Result<(), RuntimeError> {
        // String compare, not a re-intern: interning is injective, so this is the
        // same assertion without a debug-only `Symbol::intern` call (see
        // `Env::get_for`).
        debug_assert_eq!(name_sym.as_str(), name);
        match self.lexicals.readonly_kind_sym(name_sym) {
            None => Ok(()),
            Some(_) if self.readonly_mark_is_a_callers(name, name_sym) => Ok(()),
            Some(ReadonlyKind::Alias) => Err(RuntimeError::readonly_variable()),
            Some(ReadonlyKind::Immutable | ReadonlyKind::ImmutableDeep) => {
                Err(RuntimeError::immutable_value())
            }
            Some(ReadonlyKind::ImmutableValue) => Err(self.immutable_value_error(name)),
            Some(ReadonlyKind::TypeObject) => Err(self.type_object_assign_error(name)),
        }
    }

    /// `X::Assignment::RO` naming the immutable `value`, worded with its `.gist`
    /// (`Cannot modify an immutable Bar (Bar.new)`).
    // Cost: the value's `.gist`.
    pub(crate) fn assignment_ro_error_for(&mut self, value: Value) -> RuntimeError {
        // A type object names its type, not a gist ("Cannot modify an
        // immutable 'Mu' type object").
        if let ValueView::Package(name) = value.view() {
            let written = crate::runtime::lexical_package_keys::written_package_name(name.as_str());
            return RuntimeError::assignment_ro_type_object(&written);
        }
        match self.call_method_with_values(value.clone(), "gist", Vec::new()) {
            Ok(gist) => {
                RuntimeError::assignment_ro_value_with_gist(value, &gist.to_string_value())
            }
            Err(_) => RuntimeError::assignment_ro_value(value),
        }
    }

    /// `X::Assignment::RO` naming the immutable value `name` currently holds,
    /// as Rakudo's `infix:<=>` reports it ("Cannot modify an immutable Rat
    /// (3.14)"). Falls back to the value-less wording when the name cannot be
    /// resolved to a value from here.
    pub(crate) fn immutable_value_error(&self, name: &str) -> RuntimeError {
        match self.variable_or_package_constant(Symbol::intern(name)) {
            Some(value) => RuntimeError::assignment_to_bound_value(value),
            None => RuntimeError::assignment_ro(Some(name)),
        }
    }

    /// What the variable `sym` of the env holds, or the constant `K::@B` of a
    /// loaded module, which the env does not hold.
    // Cost: one env probe; for a name it misses, `toplevel_package_symbol`.
    pub(crate) fn variable_or_package_constant(&self, sym: Symbol) -> Option<Value> {
        match self.env().get_sym(sym) {
            Some(value) => Some(value.clone()),
            None => self.toplevel_package_symbol_sym(sym),
        }
    }

    /// `X::AdHoc` naming the type object `name` is bound straight to, as
    /// Rakudo's own assignment protocol reports it ("assign requires a
    /// concrete object (got a IB type object instead)"). Falls back to
    /// "Any" — the type every bare type object at least is — when the name
    /// cannot be resolved to a `Package` value from here, which should not
    /// happen since only a `Package` bind ever records this kind.
    pub(crate) fn type_object_assign_error(&self, name: &str) -> RuntimeError {
        // A same-scope alias (`my $y := $x` after `$x := IB`) propagates the
        // `TypeObject` kind onto `y` too (see the `source_kind` copy above
        // this bind's own store), but `y`'s env entry is the shared
        // `ContainerRef` cell the alias installs, not a bare `Package` --
        // `with_deref` reaches the type object either way.
        let type_name = match self.env().get(name) {
            Some(value) => value.with_deref(|v| match v.view() {
                ValueView::Package(sym) => Some(sym.to_string()),
                _ => None,
            }),
            None => None,
        };
        RuntimeError::assign_requires_concrete_object(type_name.as_deref().unwrap_or("Any"))
    }

    /// Check if a variable is readonly for increment/decrement operations.
    /// Returns Err with X::Multi::NoMatch (like Raku's postfix:<++> dispatch failure).
    pub(crate) fn check_readonly_for_increment(&self, name: &str) -> Result<(), RuntimeError> {
        self.check_readonly_for_incdec_for(name, None, "postfix:<++>")
    }

    /// Whether `name` denotes a readonly binding, asking BOTH mechanisms that
    /// record one: the `readonly_vars` registry (a non-`is rw` parameter, a
    /// `for` alias, a `constant`) and the separate
    /// `__mutsu_sigilless_readonly::NAME` env marker a sigilless bind or
    /// parameter uses (`my \G = 5`, `sub f(\x) {...}` called with an rvalue).
    ///
    /// The two mechanisms answer the same question, so every consumer must ask
    /// both — `++`/`--` (below) and the rw-return container capture
    /// (`exec_capture_var_cell_op`) each regressed by consulting only one.
    pub(crate) fn name_is_readonly_binding(&self, name: &str) -> bool {
        self.name_is_readonly_binding_for(name, None)
    }

    /// [`Self::name_is_readonly_binding`] for a caller that already holds
    /// `name`'s interned form — every in-place `++`/`--`/`OP=` op reaches this
    /// through a constant-pool name operand, and [`CompiledCode::const_sym`]
    /// memoizes that symbol per chunk. The `readonly_vars` registry is
    /// `Symbol`-keyed, so the `&str` form re-hashed the name once per
    /// read-modify-write.
    pub(crate) fn name_is_readonly_binding_for(
        &self,
        name: &str,
        name_sym: Option<Symbol>,
    ) -> bool {
        let readonly = match name_sym {
            Some(sym) => {
                // `lookup`, not `intern` -- see `baked_param_name_sym` (#7766).
                debug_assert_eq!(Symbol::lookup(name), Some(sym));
                self.lexicals.is_readonly_sym(sym)
            }
            None => self.lexicals.is_readonly(name),
        };
        if readonly {
            let sym = name_sym.unwrap_or_else(|| Symbol::intern(name));
            return !self.readonly_mark_is_a_callers(name, sym);
        }
        // A light-bound sigilless parameter of the executing frame keeps its
        // verdict in the frame's record, not in an env marker (#19455).
        let term_sym = name_sym.or_else(|| {
            name.starts_with('\\')
                .then(|| Symbol::lookup(name))
                .flatten()
        });
        if let Some(verdict) = term_sym.and_then(|sym| {
            self.running_code()
                .and_then(|code| self.light_sigilless_sym_mark(code, sym))
        }) {
            return verdict;
        }
        if let Some(is_value) = self.free_term_is_value(name) {
            return is_value;
        }
        if self.attr_bound_decision(name).is_some() {
            return true;
        }
        if !crate::env::sigilless_readonly_keys_possible() {
            return false;
        }
        let key = match name_sym {
            Some(sym) => crate::meta_ns::MetaNs::SigillessReadonly.key(sym),
            None => crate::runtime::utils::sigilless_readonly_key(name),
        };
        matches!(
            self.env().get_sym(key).map(Value::view),
            Some(ValueView::Bool(true))
        )
    }

    /// Reject an in-place increment/decrement of a read-only variable (a
    /// non-`is rw`/`is copy` parameter). `op` is the display operator
    /// (`prefix:<++>`, `postfix:<-->`, ...). Raku models `++`/`--` as multi
    /// candidates that all require `is rw`, so a read-only argument yields
    /// `X::Multi::NoMatch` -- mirror that here so `sub f($n){ ++$n }` throws.
    /// `name_sym` is `name`'s interned form when the caller has it; see
    /// [`Self::name_is_readonly_binding_for`].
    pub(crate) fn check_readonly_for_incdec_for(
        &self,
        name: &str,
        name_sym: Option<Symbol>,
        op: &str,
    ) -> Result<(), RuntimeError> {
        // A sigilless bind (`my \G = 5`) is marked via a SEPARATE mechanism
        // from `readonly_vars`/`ReadonlyKind` -- the `__mutsu_sigilless_readonly::
        // NAME` env key `TermMark::Readonly` sets (see
        // `CheckReadOnly`'s own probe of the same key in `vm_exec_dispatch.rs`).
        // Plain assignment (`G = 10`) already consulted it; `G++`/`G--` did
        // not, so `my \G = 5; G++` silently mutated the "value" in place
        // where Raku's postfix:<++> dispatch rejects it (X::Multi::NoMatch,
        // "requires mutable arguments") the same way it rejects a readonly
        // sub parameter's `++$n`.
        if self.name_is_readonly_binding_for(name, name_sym) {
            let current = self.env.get(name).map(|v| v.clone().deref_container());
            return Err(crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(
                op,
                current.as_ref(),
            ));
        }
        Ok(())
    }



    /// The final value of element `elem_idx` of the `*@v is raw` slurpy or
    /// `|c` capture bound as `slurpy_key` in the running env: what a slurpy
    /// element writeback (`decode_slurpy_rw_param`) hands back to its source.
    // Cost: O(1).
    pub(crate) fn slurpy_rw_element(&self, slurpy_key: &str, elem_idx: usize) -> Option<Value> {
        let elem = self.env.get(slurpy_key).and_then(|v| match v.view() {
            ValueView::Array(arr, _) => arr.items().get(elem_idx).cloned(),
            ValueView::Capture { positional, .. } => positional.get(elem_idx).cloned(),
            _ => None,
        })?;
        Some(elem.deref_container())
    }

    /// The final value of the named argument `name` of the `|c` capture bound
    /// as `capture_key` in the running env (`capture_named_container`).
    // Cost: O(1).
    pub(crate) fn capture_rw_named(&self, capture_key: &str, name: &str) -> Option<Value> {
        let elem = self.env.get(capture_key).and_then(|v| match v.view() {
            ValueView::Capture { named, .. } => named.get(name).cloned(),
            // A `*%h` slurpy hash records its variable-sourced named
            // arguments the same way (#16181).
            ValueView::Hash(h) => h.get(name).cloned(),
            _ => None,
        })?;
        Some(elem.deref_container())
    }

    /// Drop the rw bindings that need no writeback: a parameter (`@a`, `%h`,
    /// or `$v is raw`) that still holds the very Array/Hash node the caller's
    /// variable holds (seen through a composed view, ADR-20967 §3.2) was bound
    /// to that node. Every write through it already landed there, and a
    /// signature-bound parameter cannot be rebound, so copying it back by name
    /// is a no-op that would still queue a drain (ADR-19693 D1, ADR-20967 §5).
    /// A parameter that now holds anything else keeps its writeback.
    // Cost: O(b), b = bindings (two env lookups each).
    pub(crate) fn drop_shared_aggregate_rw_bindings(
        &self,
        rw_bindings: &mut Vec<(String, String)>,
        target_env: &crate::env::Env,
    ) {
        let node_of = |v: &Value| {
            let v = v.deref_container();
            Self::composed_aggregate_node_value(&v).unwrap_or(v)
        };
        rw_bindings.retain(|(param, source)| {
            let Some(callee) = self.env.get(param).map(node_of) else {
                return true;
            };
            if !matches!(callee.view(), ValueView::Array(..) | ValueView::Hash(..)) {
                return true;
            }
            !target_env
                .get(source)
                .is_some_and(|caller| node_of(caller).same_binding(&callee))
        });
    }

    pub(crate) fn apply_rw_bindings_to_env(
        &self,
        rw_bindings: &[(String, String)],
        target_env: &mut crate::env::Env,
    ) {
        for (param_name, source_name) in rw_bindings {
            // A `*@v is raw`/`is rw` slurpy element writeback: read the (possibly
            // body-mutated) element from the callee's slurpy array and write it
            // back to its caller source — a scalar (`$a`) or an array element
            // (`@arr[idx]`).
            if let Some((capture_key, name)) = decode_capture_named_rw_param(param_name) {
                if let Some(elem) = self.capture_rw_named(capture_key, name) {
                    if let Some(ValueView::ContainerRef(arc)) =
                        target_env.get(source_name).map(Value::view)
                        && !elem.is_container_ref()
                    {
                        Self::value_cell_of(&arc).store(elem.clone());
                    } else {
                        target_env.insert(source_name.clone(), elem.clone());
                    }
                    mirror_twigil_alias_writeback(target_env, source_name, &elem);
                }
                continue;
            }
            if let Some((slurpy_key, elem_idx, src_idx)) = decode_slurpy_rw_param(param_name) {
                // A `|c` capture records its variable-sourced positionals the
                // same way (`capture_param_containers`).
                let Some(elem) = self.slurpy_rw_element(slurpy_key, elem_idx) else {
                    continue;
                };
                match src_idx {
                    Some(i) => {
                        // Array source: replace element `i` in the caller's array,
                        // preserving the rest of the container's metadata.
                        if let Some((arr, kind)) = target_env
                            .get(source_name)
                            .cloned()
                            .and_then(Value::into_array)
                        {
                            let mut data = (*arr).clone();
                            if i < data.items().len() {
                                data.assign_elem_through_raw(i, elem);
                                target_env.insert(
                                    source_name.clone(),
                                    Value::array_with_kind(crate::gc::Gc::new(data), kind),
                                );
                            }
                        }
                    }
                    None => {
                        // Scalar source: write through a shared cell if one exists
                        // (preserving aliases), else replace the value.
                        if let Some(ValueView::ContainerRef(arc)) =
                            target_env.get(source_name).map(Value::view)
                            && !elem.is_container_ref()
                        {
                            Self::value_cell_of(&arc).store(elem.clone());
                        } else {
                            target_env.insert(source_name.clone(), elem.clone());
                        }
                        mirror_twigil_alias_writeback(target_env, source_name, &elem);
                    }
                }
                continue;
            }
            // A named `:$scalar` param bound from an `@`/`%` SOURCE THAT IS
            // ITSELF AN ATTRIBUTE EXPRESSION (`f(:%!plugin-config)`) encodes
            // that attribute's twigil form as `source_name` -- the CALLEE's
            // (well, the calling method's) own attribute key, not a lexical
            // belonging to the caller. Writing it into the caller's env plants
            // a pseudo-key under an attribute's twigil spelling, which an
            // unrelated later method call sharing that env would read as its
            // own attribute. The shared
            // `ContainerRef` cell this writeback exists for already keeps
            // content mutations visible without the insert. This is the sub-call
            // twin of the guard `vm_method_dispatch.rs`'s `rw_writeback` loop
            // already applies (`is_attr_twigil_shaped`); it became reachable
            // when module/plan-compiled subs started taking the cached dispatch,
            // which is exactly the regression
            // `t/sub-rw-writeback-attr-source-no-leak.t` was written to catch.
            if crate::value::attr_twigil_base(source_name).is_some() {
                continue;
            }
            // The caller's `self`, `?CLASS` and `?ROLE` are its frame record's
            // (ADR-14843), not variables to write back into.
            if matches!(source_name.as_str(), "self" | "?CLASS" | "?ROLE") {
                continue;
            }
            if let Some(updated) = self.env.get(param_name).cloned() {
                // When the caller's variable already holds a shared `ContainerRef`
                // cell (e.g. an inner `$a := $arg` re-bound the rw param into the
                // caller's slot as a live alias), write the param's final value
                // *through* the cell instead of replacing it. Replacing would
                // snapshot the value and sever every alias of that cell. Only the
                // value flows back; the cell identity (shared with `$a`) survives,
                // so post-return `$val++` / `$a = …` keep observing one container.
                if let Some(ValueView::ContainerRef(binding)) =
                    target_env.get(source_name).map(Value::view)
                {
                    // A variable a closure rebinds holds a binding cell whose
                    // content is its container (ADR-12529 §3): the value flows
                    // into that container, and the binding cell -- shared with
                    // the slot and every capturing closure -- is left intact.
                    // Storing the bare value into the binding cell cut the
                    // variable loose from it, so a closure's later `%h := ...`
                    // no longer reached the declaring frame (#17454).
                    let arc = Self::value_cell_of(&binding);
                    // The param's final value may itself be a *different* cell: an
                    // aliased container argument (`WrapVarRef`) binds the param
                    // through a fresh cell of its own. Storing that cell into the
                    // caller's entry replaces the caller's cell, severing it from
                    // the local slot and from every closure that captured the name
                    // — a later `@a = ()` then writes the old cell while a by-name
                    // read finds the new one and reports the pre-call contents.
                    // Unwrap it and write the value through the caller's cell too.
                    if let ValueView::ContainerRef(incoming) = updated.view() {
                        // The param may hold the caller's binding cell itself (or
                        // another cell over the same container): its value cell is
                        // then `arc`, and storing the binding's content -- a
                        // reference to `arc` -- into `arc` made the cell contain
                        // itself, a cycle every later read and every thread spawn
                        // walked forever (ParaSeq's batches).
                        let incoming = Self::value_cell_of(&incoming);
                        if crate::gc::Gc::ptr_eq(&arc, &incoming) {
                            continue;
                        }
                        let inner = incoming.load();
                        arc.store(inner.clone());
                        mirror_twigil_alias_writeback(target_env, source_name, &inner);
                        continue;
                    }
                    arc.store(updated.clone());
                    mirror_twigil_alias_writeback(target_env, source_name, &updated);
                    continue;
                }
                // A scalar parameter's itemized holder is a distinct word over
                // the shared cell. If the caller's aggregate source was still a
                // plain value, write the cell's raw value back rather than
                // leaking the parameter holder's itemization onto that source.
                if updated.container_ref_is_itemized()
                    && let ValueView::ContainerRef(incoming) = updated.view()
                {
                    let inner = incoming.load();
                    target_env.insert(source_name.clone(), inner.clone());
                    mirror_twigil_alias_writeback(target_env, source_name, &inner);
                    continue;
                }
                // A SIGILLESS param aliasing an `@`/`%` variable stores through
                // that variable's own shape (`\c := @a; c = LIST` is
                // `@a.STORE(LIST)`), so the writeback must not leave the caller
                // holding the bare List the param's slot held. Gated on the
                // parameter being sigilless: a plain `@`/`%` param already
                // carries the caller's own container, and re-coercing that
                // would strip its embedded type metadata.
                let updated = if crate::runtime::utils::param_is_sigilless(param_name) {
                    crate::runtime::utils::shape_value_for_sigiled_target(source_name, &updated)
                } else {
                    updated
                };
                target_env.insert(source_name.clone(), updated.clone());
                mirror_twigil_alias_writeback(target_env, source_name, &updated);
            }
        }
    }

    pub(in crate::runtime) fn bind_param_value(&mut self, name: &str, value: Value) {
        self.bind_param_value_sym(name, Symbol::intern(name), value);
    }

    /// [`Self::bind_param_value`] for a caller that already holds the
    /// parameter name's `Symbol`. The signature binder resolves each parameter
    /// name several times per call (bind, type constraint, readonly mark); this
    /// lets it hash the name once instead of once per helper (#7736).
    pub(in crate::runtime) fn bind_param_value_sym(
        &mut self,
        name: &str,
        name_sym: Symbol,
        value: Value,
    ) {
        // An `@`-sigiled parameter is a positional binding: whatever Positional it
        // is given becomes *the array's elements*. An attributive one
        // (`submethod BUILD(:@!elems)`) writes straight through to the attribute,
        // so a List handed to it has to be re-homed into an Array first — stored
        // raw, `@!elems` ends up holding the List itself and iterating the
        // attribute yields that List instead of its elements (YAMLish's
        // `Sequence.new(:$elems)`, where `$elems` came out of a list-assignment
        // destructure).
        let value = if crate::value::attr_twigil_base(name).is_some() {
            value.deref_container()
        } else {
            value
        };
        let value = if name.starts_with("@!") || name.starts_with("@.") {
            attributive_array_param_value(value)
        } else if name.starts_with("%!") || name.starts_with("%.") {
            attributive_hash_param_value(value)
        } else if name.starts_with('@') {
            normalize_positional_param_value(value)
        } else {
            value
        };
        let value = self.keep_attribute_container_type(name, value);
        let value = self.keep_attribute_element_default(name, value);
        // String compare, not a re-intern: interning is injective, so this is the
        // same assertion without a debug-only `Symbol::intern` call (see
        // `Env::get_for`).
        debug_assert_eq!(name_sym.as_str(), name);
        // `insert_sym_noting`, not `insert_sym`: a placeholder parameter is
        // stored under its `^`-twigil name, which arms `PLACEHOLDER_KEY_SEEN`.
        // `self` of a method run as a function is the compiled body's `self`
        // slot, answered by the frame accessors; it has no env key (ADR-14843).
        self.env.insert_sym_noting(name_sym, value.clone());
        // A dynamic scalar parameter (`sub f($*OUT)`) binds both env spellings
        // of the name, as `my $*OUT` does through `set_env_with_main_alias`:
        // the `say`/`print` builtins resolve their handle through the `$*OUT`
        // spelling first (#11348). Both are callee-local
        // (`compute_declared_locals`), so neither leaks to the caller.
        if name.starts_with('*')
            && let Some(alias) = crate::runtime::utils::twigil_dynamic_alias(name)
        {
            self.env.insert(alias, value.clone());
        }
        // Extract attribute name from twigil params: $!x -> "x", @!types -> "types", %!h -> "h"
        let attr_name = if let Some(a) = name.strip_prefix('!') {
            Some(a)
        } else {
            // Handle sigil+twigil: @!types, %!h, @.items, %.pairs
            name.strip_prefix("@!")
                .or_else(|| name.strip_prefix("%!"))
                .or_else(|| name.strip_prefix("@."))
                .or_else(|| name.strip_prefix("%."))
        };
        if let Some(attr_name) = attr_name {
            // `:$!x` binds by assignment, so an explicit Nil stores the
            // attribute's container default (raku: `submethod BUILD(:$!x) {}`
            // with `.new(:x(Nil))` leaves `$!x` as `Any`).
            let attr_value = if name.starts_with('!')
                && value.is_nil()
                && let Some(self_val) = self.frame_invocant()
                && let ValueView::Instance { class_name, .. } = self_val.view()
            {
                let class_name = class_name.resolve();
                self.attr_store_nil_default(&class_name, attr_name, '$', value.clone())
            } else {
                value.clone()
            };
            // Also set the canonical !attr env key so write-back finds it
            self.env
                .insert(format!("!{}", attr_name), attr_value.clone());
            self.env
                .insert(format!(".{}", attr_name), attr_value.clone());
            if let Some(self_val) = self.frame_invocant()
                && let ValueView::Instance { attributes, .. } = self_val.view()
            {
                // Write the one attribute in place through `self`'s shared cell
                // (visible to every alias — env `self` already shares this
                // cell). The former whole-map `to_map()` + `commit_attrs`
                // round-trip cloned every attribute per attributive param and
                // could clobber a concurrent write to a *different* attribute
                // between snapshot and commit.
                // A scalar and a container attribute may share a bare name
                // (`has %!c; has $!c`): resolve the storage key by sigil so
                // `:$!c` does not overwrite the `%!c` slot.
                let bare = crate::symbol::Symbol::intern(attr_name);
                let sigil = crate::value::attr_twigil_sigil(name).unwrap_or('$');
                let key = Self::attr_key_in_map(
                    self.types.method_class_stack_top_sym(),
                    bare,
                    name.contains('!'),
                    sigil,
                    &attributes.as_map(),
                )
                .unwrap_or(bare);
                attributes.insert(key, attr_value);
            }
        }
        if matches!(
            value.view(),
            ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
        ) && !name.starts_with('&')
        {
            self.env.insert(format!("&{}", name), value.clone());
        }
        // Placeholder variables also create a non-twigil alias:
        // $^foo -> $foo, &^c -> &c
        if let Some(bare) = name.strip_prefix("&^") {
            self.env.insert(format!("&{}", bare), value);
        } else if let Some(bare) = name.strip_prefix('^') {
            self.env.insert(bare.to_string(), value);
        }
    }

    /// `value`, which the attributive `@`/`%` parameter `name` writes to its
    /// attribute, with the element default of `has @.a is default(4)`.
    // Cost: O(d), d = classes in the MRO; O(1) for any other parameter.
    fn keep_attribute_element_default(&mut self, name: &str, value: Value) -> Value {
        if !matches!(crate::value::attr_twigil_sigil(name), Some('@' | '%')) {
            return value;
        }
        let Some((bare, _)) = crate::value::attr_twigil_base(name) else {
            return value;
        };
        let Some(owner) = self.attributive_param_owner() else {
            return value;
        };
        match self.class_attribute_default_with_role_fallback(owner.as_str(), bare) {
            Some(default) => self.tag_container_default(value, default),
            None => value,
        }
    }

    /// `value`, which the attributive `@`/`%` parameter `name`
    /// (`submethod BUILD(:@!t)`) writes to its attribute, carrying the element
    /// type of the attribute's declared container (`has Str:D @.t`): the
    /// binding is an assignment into the typed `Array[Str:D]`, so a later
    /// `f(@!t)` to a `Str:D @v` parameter binds (Build::Graph, #21844).
    // Cost: O(a) for the attribute lookup, a = the instance's attributes;
    // O(1) for any other parameter.
    fn keep_attribute_container_type(&mut self, name: &str, value: Value) -> Value {
        let Some(sigil @ ('@' | '%')) = crate::value::attr_twigil_sigil(name) else {
            return value;
        };
        let Some((bare, _)) = crate::value::attr_twigil_base(name) else {
            return value;
        };
        let Some(self_val) = self.frame_invocant() else {
            return value;
        };
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = self_val.view()
        else {
            return value;
        };
        if self.types.container_type_metadata(&value).is_some() {
            return value;
        }
        // The slot's own metadata once the attribute is initialized; before
        // that (BUILD runs ahead of the defaults), its declared constraint.
        let map = attributes.as_map();
        let from_slot = Self::attr_key_in_map(
            self.types.method_class_stack_top_sym(),
            crate::symbol::Symbol::intern(bare),
            name.contains('!'),
            sigil,
            &map,
        )
        .and_then(|key| map.get(key).cloned())
        .and_then(|current| self.types.container_type_metadata(&current));
        let owner = self
            .types.method_class_stack_top_sym()
            .map_or_else(|| class_name.resolve(), |sym| sym.resolve());
        let Some(info) = from_slot.or_else(|| self.declared_attr_container_type(&owner, bare, sigil))
        else {
            return value;
        };
        self.tag_container_metadata(value, info)
    }

    /// The container metadata an `@`/`%` attribute `bare` of `owner` starts
    /// with (`has Str:D @.t` gives `Array[Str:D]`), from its seed
    /// (`seed_attr_value`); `None` for an untyped one.
    // Cost: as `seed_attr_value`.
    pub(crate) fn declared_attr_container_type(
        &mut self,
        owner: &str,
        bare: &str,
        sigil: char,
    ) -> Option<crate::runtime::ContainerTypeInfo> {
        let constraints = self.attribute_type_constraints_shared(owner);
        let seed = self.seed_attr_value(owner, bare, sigil, &constraints);
        self.types.container_type_metadata(&seed)
    }

    /// [`Self::declared_attr_container_type`] applied to `value`, the value an
    /// attributive `@`/`%` parameter of `owner` binds to its attribute `bare`,
    /// unless `value` already carries container metadata (#21844).
    // Cost: as `get_attr_type_constraint`.
    pub(crate) fn tag_with_declared_attr_type(
        &mut self,
        owner: &str,
        bare: &str,
        sigil: char,
        value: Value,
    ) -> Value {
        if self.types.container_type_metadata(&value).is_some() {
            return value;
        }
        match self.declared_attr_container_type(owner, bare, sigil) {
            Some(info) => self.tag_container_metadata(value, info),
            None => value,
        }
    }




    /// The type object a `::T` capture binds for `value`, like `value.WHAT`.
    ///
    /// A role-mixed value (`C.^mixin(R)`, `$obj but R`, an upstream
    /// NativeCall `CArray[int32]`) is its composed `C+{R}` type, built by the
    /// same composition-keyed cache `.WHAT` uses; flattening it to its base
    /// value's type name answered `Package` or `Any`.
    // Cost: O(1), or O(k) for a mixin, k = number of mixin override keys.
    pub(crate) fn captured_type_object_of(&mut self, value: &Value) -> Value {
        // An itemized argument captures the type of what it holds
        // (`f(Int.item)` is Int, not the type of the container's type object).
        let value = &value.unwrap_varref().deref_container().descalarize().clone();
        if let ValueView::Mixin(..) = value.view()
            && let Ok(what) = self.dispatch_what(value, Vec::new())
        {
            return what;
        }
        captured_type_object(value)
    }



}

/// Mirror an `is rw`/`is raw` writeback's final value into `source_name`'s
/// `$*`-twigil dynamic-var alias, when one exists.
///
/// `apply_rw_bindings_to_env` (and the analogous inline `rw_writeback`
/// merge in `vm_method_dispatch.rs`'s compiled-method-call path) writes
/// the returned value straight into the caller's env under `source_name`
/// (or through an existing shared cell there), bypassing the canonical
/// by-name writer (`Interpreter::set_env_with_main_alias`) that every
/// OTHER writer of a dynamic var goes through to keep its sigilled
/// (`$*OUT`) and sigilless (`*OUT`) env keys in sync. Without this, a
/// raw/rw parameter aliasing a dynamic var (`Foo(my $*OUT)` with `method
/// CALL-ME(Foo:U: $one is raw)`) updates only one spelling, leaving
/// `write_to_named_handle`'s sigilled-key read of `$*OUT` stale (issue
/// #8645).
///
/// Only mirrors when the alias key already exists in `target_env` — a
/// name that merely happens to start with `*`/`$*` but was never seeded
/// as a dynamic var's twin (e.g. a sigilless positional alias) must not
/// get a fresh, disconnected alias entry planted here.
/// Write an `is rw`/`is raw` writeback's final `value` back to
/// `source_name` in `target_env`: through the shared cell the name is
/// bound to, if any (a closure's captured outer `$x`, whose upvalue reads
/// and writes that cell), else as a new binding. Replacing the cell with
/// a bare value split the name from the closure's captured cell, so a
/// later `$x = ...` in the closure went unseen (Stomp's `$buffer .=
/// substr(...)` after `Grammar.subparse($buffer)` with a `|c` method).
// Cost: O(1).
pub(crate) fn insert_rw_writeback(
    target_env: &mut crate::env::Env,
    source_name: &str,
    value: &Value,
) {
    if let Some(ValueView::ContainerRef(arc)) = target_env.get(source_name).map(Value::view)
        && !value.is_container_ref()
    {
        // Through a binding cell into the container it is bound to.
        crate::runtime::Interpreter::value_cell_of(&arc).store(value.clone());
    } else {
        target_env.insert(source_name.to_string(), value.clone());
    }
}

pub(crate) fn mirror_twigil_alias_writeback(
    target_env: &mut crate::env::Env,
    source_name: &str,
    value: &Value,
) {
    if let Some(alias) = crate::runtime::utils::twigil_dynamic_alias(source_name)
        && target_env.contains_key(&alias)
    {
        target_env.insert(alias, value.clone());
    }
}

/// The value an attributive `@` parameter (`submethod BUILD(:@!elems)`)
/// writes to its attribute. It writes straight through, so a List handed to
/// it has to be re-homed into an Array first -- stored raw, `@!elems` ends
/// up holding the List itself and iterating the attribute yields that List
/// instead of its elements (YAMLish's `Sequence.new(:$elems)`). The
/// elements are fresh, writable containers whatever the argument was
/// (`@!attr = |$list`), so a body may assign to them (#12741). `= Empty` /
/// `= ()` initialises an `@` attribute, which is always an Array: a Slip or
/// List left in the slot would make a later `self.attr = |@x` store a Slip.
///
/// The binding is the attribute's assignment (`@!attr = @arg`), so an
/// Array argument is copied too: the attribute gets its own container,
/// and a later `@!attr.push` or `@!attr = ...` leaves the caller's array
/// alone, as default construction does (#19399).
// Cost: O(n), n = the argument's element count (a List, a Slip or an Array
// another holder shares is copied).
pub(crate) fn attributive_array_param_value(value: Value) -> Value {
    let value = normalize_positional_param_value(value);
    match value.view() {
        ValueView::Slip(items) => Value::real_array(items.to_vec()),
        ValueView::Array(items, ArrayKind::List) => Value::real_array(items.to_vec()),
        ValueView::Array(_, ArrayKind::Array) => value.copy_for_list_assignment(),
        ValueView::Seq(_)
        | ValueView::LazyList(_)
        | ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
        | ValueView::GenericRange { .. } => crate::runtime::coerce_to_array(value),
        _ => value,
    }
}

/// The value an attributive `%` parameter (`submethod TWEAK(:%!h)`)
/// writes to its attribute: like [`attributive_array_param_value`],
/// the attribute's own copy of a Hash another holder shares (#19399).
// Cost: O(n), n = entries of the Hash (copied when another holder shares it).
pub(crate) fn attributive_hash_param_value(value: Value) -> Value {
    match value.view() {
        // A `Map` is copied into a `Hash`.
        ValueView::Hash(h) if h.declared_type.as_deref() == Some("Map") => {
            Value::hash_with_data(Value::hash_arc(h.map.clone())).own_element_containers()
        }
        ValueView::Hash(_) => value.copy_for_list_assignment(),
        _ => value,
    }
}

/// The array an `@`-sigiled parameter binds to for a given argument.
///
/// An **itemized** Positional (`$(1,2)` / `$[1,2]` — what a list-assignment
/// destructure such as `my ($cls, $elems) = @(...)` leaves in `$elems`)
/// de-itemizes: binding it to `@a` makes its elements the array's elements,
/// not a single element holding the list. Every other value is passed through
/// untouched, so an ordinary Array keeps sharing the caller's container and a
/// non-Positional is left for the binder's type check to reject.
pub(crate) fn normalize_positional_param_value(value: Value) -> Value {
    match value.view() {
        // De-itemize in place: `$[…]` becomes an `Array`, `$(…)` a `List` and
        // an itemized shaped array a shaped one, so `.raku` still renders the shape the argument had.
        ValueView::Array(items, kind) if kind.is_itemized() => {
            Value::array_with_kind(items.clone(), kind.decontainerize())
        }
        _ => value,
    }
}

pub(crate) fn captured_type_object(value: &Value) -> Value {
    match value.view() {
        ValueView::Package(name) => Value::package(name),
        ValueView::ParametricRole { .. } => value.clone(),
        ValueView::Instance { class_name, .. } => Value::package(class_name),
        ValueView::Nil => Value::package(crate::symbol::wk::any()),
        _ => Value::package(Symbol::intern(super::value_type_name(value))),
    }
}

/// Env key recording that `bind_type_capture` bound a capture named `name`.
///
/// Deliberately NOT `__type_capture__<name>`: that is also the synthetic
/// *parameter name* a bare `::T` / `::T:` capture carries, so the binder's
/// own "bind the parameter under its name" step overwrote the marker with
/// the argument value. `has_type_capture_binding` then said no, and every
/// later `T` resolution — a `--> T` return constraint above all — fell back
/// to the literal name `T` (#7984).
pub(in crate::runtime) fn type_capture_marker_key(name: &str) -> String {
    MetaNs::TypeCaptureBound.owned_key_for_str(name)
}

/// The `bind_type_capture` marker a composed role's type-parameter binding
/// (`role R[::T]` composed as `does R[Foo]`, stored as `T => Foo`) must
/// carry alongside it, or `None` when `value` is not a type object or
/// `name` is not a bare type name.
///
/// Role composition records its bindings directly instead of running the
/// binder, so without this the marker reached a role method's env only by
/// leaking out of the env the class was declared in. A bare `T $x` still
/// resolved (through the env value), but `T:U $x` / `T:D $x` resolve only
/// through the marker, and failed whenever the declaring module was loaded
/// transitively rather than `use`d by the caller (MUGS::UI::CLI's
/// `Constraint:U $class`).
pub(in crate::runtime) fn role_type_capture_marker(
    name: &str,
    value: &Value,
) -> Option<(String, Value)> {
    if !matches!(
        value.view(),
        ValueView::Package(_) | ValueView::ParametricRole { .. }
    ) || name.starts_with(['$', '@', '%', '&'])
    {
        return None;
    }
    TYPE_CAPTURE_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
    note_type_capture_name(name);
    Some((type_capture_marker_key(name), Value::TRUE))
}

/// Whether any `::T` type capture has ever been bound (`bind_type_capture`),
/// process-wide and monotonic. Gates `has_type_capture_binding`.
static TYPE_CAPTURE_SEEN: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// A bloom filter (256 bits, one hash) over the names a `::T` capture marker
/// was ever written for. A name whose bit is clear has no marker anywhere, so
/// `has_type_capture_binding` answers without interning the name and probing
/// the env (every typed parameter binding asked, several times). Monotonic and
/// process-global like [`TYPE_CAPTURE_SEEN`].
static TYPE_CAPTURE_NAME_BITS: [std::sync::atomic::AtomicU64; 4] = [
    std::sync::atomic::AtomicU64::new(0),
    std::sync::atomic::AtomicU64::new(0),
    std::sync::atomic::AtomicU64::new(0),
    std::sync::atomic::AtomicU64::new(0),
];

// Cost: O(n), n = bytes of `name` (FNV-1a).
fn type_capture_name_bit(name: &str) -> (usize, u64) {
    let mut h: u64 = 0xcbf2_9ce4_8422_2325;
    for b in name.bytes() {
        h = (h ^ u64::from(b)).wrapping_mul(0x0000_0100_0000_01b3);
    }
    let bit = (h ^ (h >> 32)) & 255;
    ((bit >> 6) as usize, 1u64 << (bit & 63))
}

fn note_type_capture_name(name: &str) {
    let (word, mask) = type_capture_name_bit(name);
    TYPE_CAPTURE_NAME_BITS[word].fetch_or(mask, std::sync::atomic::Ordering::Relaxed);
}

fn type_capture_name_possible(name: &str) -> bool {
    let (word, mask) = type_capture_name_bit(name);
    TYPE_CAPTURE_NAME_BITS[word].load(std::sync::atomic::Ordering::Relaxed) & mask != 0
}

/// Whether a `::T` capture may ever have been bound under `constraint` or, when
/// it is `compound`, under what precedes its first `:` or `(` (`T` of `T:D`):
/// the two names a constraint is looked up by. `false` is a proof of absence.
// Cost: O(1) until a capture is bound, then O(n), n = bytes of `constraint`.
pub(in crate::runtime) fn type_capture_possible(constraint: &str, compound: bool) -> bool {
    any_type_capture_seen()
        && (type_capture_name_possible(constraint)
            || compound
                && constraint
                    .split_once([':', '('])
                    .is_some_and(|(head, _)| type_capture_name_possible(head)))
}

impl Interpreter {
    pub(crate) fn bind_type_capture(&mut self, name: &str, value: &Value) {
        TYPE_CAPTURE_SEEN.store(true, std::sync::atomic::Ordering::Relaxed);
        let captured = self.captured_type_object_of(value);
        // `?CLASS` / `?ROLE` are the frame record's, not env keys (ADR-14843).
        if !matches!(name, "?CLASS" | "?ROLE") {
            self.env.insert(name.to_string(), captured.clone());
        }
        let pkg = self.current_package_sym();
        if pkg != crate::symbol::wk::global_package()
            && !name.starts_with(['$', '@', '%', '&', '!', '.', '?', '*', '/'])
            && let name_sym = Symbol::intern(name)
            && !crate::qualified::is_qualified(name_sym)
        {
            self.env.insert(
                crate::qualified::qualified(pkg, name_sym)
                    .as_str()
                    .to_string(),
                captured,
            );
        }
        note_type_capture_name(name);
        self.env
            .insert(type_capture_marker_key(name), Value::TRUE);
    }


    pub(crate) fn has_type_capture_binding(&self, name: &str) -> bool {
        // No `::T` capture has ever been bound anywhere in the process, so no
        // marker key can exist: skip the `format!` + interning env probe that
        // every typed parameter binding otherwise paid, twice
        // (`resolved_type_capture_name` asks for the constraint and for its
        // base). Monotonic and process-global for the same reason
        // `ENV_TYPE_CONSTRAINT_SEEN` is: a worker interpreter binds captures
        // into the same env family the parent later reads.
        if !any_type_capture_seen() || !type_capture_name_possible(name) {
            return false;
        }
        matches!(
            self.env
                .get_sym(MetaNs::TypeCaptureBound.key_for_str(name))
                .map(Value::view),
            Some(ValueView::Bool(true))
        )
    }



    pub(crate) fn nominal_type_object_name_for_constraint(&self, constraint: &str) -> String {
        let (base, _) = strip_type_smiley(constraint);
        // A name pinned to the outer scope is the registered type, whatever
        // the running scope binds the spelling to (#23111).
        if let Some(own) = base.strip_prefix("CORE::")
            && (self.has_type_direct(own)
                || crate::builtin_types::catalog::builtin_type_info(own).is_some())
        {
            return own.to_string();
        }
        if let Some(own) = self.package_type_behind_lexical(base) {
            return own.resolve();
        }
        if let Some((target, _source)) = parse_coercion_type(base) {
            return self.nominal_type_object_name_for_constraint(target);
        }
        // A parameterized type constraint (`Cup[EggNog]`, `Array[Int]`) keeps
        // its type arguments in the nominal type object name — Rakudo reports
        // `Cup[EggNog]` from `.WHAT` on an uninitialized `my Cup[EggNog] $x`.
        // Coercion parens were already unwrapped above, so `[` here is always
        // a parameterization.
        let base_name = if base.contains('[') {
            // Through a `constant CA2 = CArray` alias: the type object must
            // carry the spelling a `CA2[uint16].new` value does.
            self.resolved_type_capture_name(base)
        } else {
            optional_type_object_name(base)
        };
        if let Some(captured_name) = crate::qualified::type_capture_name(&base_name)
            && let Some(ValueView::Package(bound)) = self.env.get(captured_name).map(Value::view)
        {
            let resolved = bound.resolve();
            if resolved != captured_name {
                return self.nominal_type_object_name_for_constraint(&resolved);
            }
        }
        if let Some(ValueView::Package(bound)) = self.env.get(&base_name).map(Value::view) {
            let resolved = bound.resolve();
            if resolved != base_name {
                return self.nominal_type_object_name_for_constraint(&resolved);
            }
        }
        // A short type name declared INSIDE a package (`module M { class C {…} }`,
        // and anything an `EVAL` compiles while a module's sub is on the stack) is
        // registered under its QUALIFIED name only. The short name normally works
        // because `env` carries an alias to the qualified one — but that alias
        // lives under the sigil-stripped key `C`, which a same-named `$`-sigiled
        // lexical (`my C $C`) overwrites, and inside an `EVAL`'d unit it is absent
        // altogether. Fall back to the type registry, exactly as `GetBareWord`
        // does, so an uninitialised `my C $x` holds the real `M::C` type object
        // instead of a bare, never-registered `C` with no methods (on which
        // `.new` then fails). Builtin and already-registered names keep their
        // spelling, so a core type is never re-anchored onto a package.
        if !crate::qualified::is_qualified(Symbol::intern(&base_name))
            && !self.has_type_direct(&base_name)
            && !Self::is_builtin_type(&base_name)
            && let Some(qualified) = self
                .package_type_alias(&base_name)
                .or_else(|| self.resolve_type_in_current_package(&base_name))
            && qualified != base_name
        {
            return self.nominal_type_object_name_for_constraint(&qualified);
        }
        if let Some(subset) = self.types.registry().subsets.get(&base_name) {
            if language_version_is_6e_or_newer(&subset.version) {
                // In v6.e, the default for a subset variable is the base type's
                // type object (the subset's "nominalization").
                return self.nominal_type_object_name_for_constraint(&subset.base);
            }
            // In pre-6.e, the default for a subset variable is the subset
            // type object itself.
            return base_name;
        }
        base_name
    }

    /// Borrowed when `constraint` is not an env alias (a `::T` capture or a
    /// lexical bound to a type object) -- the common case, which used to
    /// allocate a copy of the constraint per call, twice per coercion-typed
    /// parameter. The env probes go through `Symbol::lookup`: a constraint
    /// spelling nobody has interned cannot be an env key, and this must not
    /// grow the symbol table with every constraint string it is asked about.
    pub(in crate::runtime) fn resolve_constraint_alias<'c>(
        &self,
        constraint: &'c str,
    ) -> std::borrow::Cow<'c, str> {
        if let Some(captured) = crate::qualified::type_capture_name(constraint)
            && let Some(sym) = Symbol::lookup(captured)
            && let Some(ValueView::Package(name)) = self.env.get_sym(sym).map(Value::view)
        {
            return std::borrow::Cow::Owned(name.resolve());
        }
        if let Some(sym) = Symbol::lookup(constraint)
            && let Some(ValueView::Package(name)) = self.env.get_sym(sym).map(Value::view)
        {
            return std::borrow::Cow::Owned(name.resolve());
        }
        // An IMPORTED short name (`use RoleCo;` binding `M` to `RoleCo::M`)
        // is a lexical of the importing compunit, and the module load restores
        // the caller's scope over that `env` entry -- so from a routine
        // declared in that compunit the alias above finds nothing and the
        // constraint stays the unregistered short name. `package_type_alias`
        // is the surviving per-package record of exactly these imports, and is
        // what `type_matches_value` already consults, which is why `M ~~ Str`
        // answered True from the same frame where a `--> M()` coercion died
        // with X::Coerce::Impossible (Air::Plugin::Donate's `--> Markup()`
        // methods, over `Air::Functional`'s exported `Markup` role).
        if let Some(target) = self.package_type_alias(constraint) {
            return std::borrow::Cow::Owned(target);
        }
        // A `constant` alias (`constant K = Int`) is a term, not a type
        // capture's env entry.
        match self.type_alias_target(constraint) {
            Some(target) => std::borrow::Cow::Owned(target),
            None => std::borrow::Cow::Borrowed(constraint),
        }
    }

    /// The value a parameter's default binds, coerced and checked as an
    /// argument is.
    // Cost: O(1) type matches; a coercion or a subset runs user code.
    pub(crate) fn checked_default_param_value(
        &mut self,
        pd: &ParamDef,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        // The container a raw parameter binds is checked by what it holds; a
        // coercion binds the value it gives.
        if is_default_container(&value) && pd.binds_default_container() {
            let held = if value.is_hash_entry_ref_value() {
                value.hash_entry_read()
            } else {
                value.deref_container()
            };
            // A `Proxy` holds what it fetches, which is no container.
            let held = if held.is_proxy_value() {
                self.auto_fetch_proxy(&held)?.deref_container()
            } else {
                held
            };
            let held = self.checked_default_param_value(pd, held)?;
            let coerces = pd
                .type_constraint
                .as_deref()
                .is_some_and(is_coercion_constraint);
            return Ok(if coerces { held } else { value });
        }
        let value = self.materialize_default_parametric_role(value)?;
        // A Seq default binds an `@` parameter through `.cache`, exactly as a
        // supplied Seq does (`sub f(:@of is raw = @a.Seq)` sees a List that
        // may be iterated any number of times, not a one-shot Seq).
        let value = match value.view() {
            ValueView::Seq(body) if pd.name.starts_with('@') && !pd.slurpy => {
                let body = std::sync::Arc::clone(&body);
                body.mark_cache_requested();
                Value::seq_list_view(&body)
            }
            _ => value,
        };
        // A default is coerced like a supplied argument: `Str() $b = $a` binds
        // `$a.Str` when the caller passed nothing (IdClass's `t/06-role`).
        let value = if pd
            .type_constraint
            .as_deref()
            .is_some_and(is_coercion_constraint)
        {
            self.check_and_coerce_param_type(pd, value, None, None, false, false)?
        } else {
            value
        };
        // An `@` or `%` parameter binds the list or hash itself, not the item
        // that holds it (`%h = ${a => 1}`).
        let value = if pd.name.starts_with(['@', '%']) && !pd.slurpy && !pd.double_slurpy {
            value.deitemize_for_sigil_bind()
        } else {
            value
        };
        // The role an `@`, `%` or `&` sigil stands for holds for a default as
        // for a supplied argument.
        let sigil_role = match pd.name.as_bytes().first() {
            Some(b'@') => Some("Positional"),
            Some(b'%') => Some("Associative"),
            Some(b'&') => Some("Callable"),
            _ => None,
        };
        if pd.type_constraint.is_none()
            && let Some(role) = sigil_role
            && !self.type_matches_value(role, &value)
        {
            return Err(self
                .typecheck_binding_parameter_failure(&param_display_name(pd), role, &value)
                .with_parameter_object(pd, Some(&*self)));
        }
        if let Some(constraint) = &pd.type_constraint
            && !crate::qualified::is_type_capture(constraint)
        {
            if !pd.name.starts_with(['@', '%', '&'])
                && let Some(held) = self.types.native_value_in_object(constraint, &value)
            {
                return Ok(held);
            }
            self.check_default_param_type(pd, constraint, &value)?;
        }
        Ok(value)
    }

    // Cost: O(1) expected for a role already materialized under the current
    // registry state; otherwise binding its type-parameter defaults.
    pub(crate) fn materialize_default_parametric_role(
        &mut self,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let ValueView::Package(role_sym) = value.view() else {
            return Ok(value);
        };
        // The defaults are evaluated in the role's declaring scope, so the
        // answer depends only on what is declared: remember it for the current
        // registry state.
        let generation = self.types.registry_write_generation();
        if let Some((seen, materialized)) = self.types.default_role_parametrizations.get(&role_sym)
            && *seen == generation
        {
            return Ok(materialized.clone());
        }
        let materialized = self.materialize_default_parametric_role_uncached(value)?;
        // The binding itself may have registered something; key the answer by
        // the generation it was asked under, which a later write moves past.
        self.types
            .default_role_parametrizations
            .insert(role_sym, (generation, materialized.clone()));
        Ok(materialized)
    }

    // Cost: binding the role's type-parameter defaults in its declaring scope.
    fn materialize_default_parametric_role_uncached(
        &mut self,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let ValueView::Package(role_name) = value.view() else {
            return Ok(value);
        };
        // The value may be an INDIVIDUAL parametric role (a `role` declaration
        // used as a type-parameter default is exactly this shape); its
        // candidates are recorded under the group's name. See
        // `types/role_candidate.rs`.
        let role_name = self.types.role_group_name(role_name.as_str());
        let Some(candidates) = self.types.registry().role_candidates.get(&role_name).cloned() else {
            return Ok(value);
        };
        let Some(candidate) = candidates.into_iter().find(|candidate| {
            !candidate.type_param_defs.is_empty()
                && candidate
                    .type_param_defs
                    .iter()
                    .all(|pd| {
                        pd.default.is_some()
                            || pd.optional_marker
                            || (pd.is_variadic() && pd.sub_signature.is_none())
                    })
        }) else {
            return Ok(value);
        };
        let param_names = candidate
            .type_param_defs
            .iter()
            .map(|pd| pd.name.clone())
            .collect::<Vec<_>>();
        let saved_env = self.env.clone();
        let saved_scope = self.enter_role_declaring_scope(&role_name, &candidate.role_def);
        let bound = self.bind_role_type_args_values(&candidate.type_param_defs, &param_names, &[]);
        self.leave_role_declaring_scope(saved_scope);
        if let Err(err) = bound {
            self.env = saved_env;
            return Err(err);
        }
        let type_args = candidate
            .type_param_defs
            .iter()
            // The binder supplies empty variadics again when composing the
            // pun. Passing these bound containers as arguments would put an
            // empty Capture inside the new Capture (or an Array in a slurpy).
            .filter(|pd| !pd.is_variadic())
            .filter_map(|pd| {
                let value = if let Some(captured) = pd.captured_type_name() {
                    self.env.get(captured).cloned()
                } else {
                    // A sigilless parameter bound its term key (ADR-12441).
                    self.env.get(&pd.storage_name()).cloned()
                }?;
                Some(if pd.named {
                    let key = pd
                        .name
                        .strip_prefix('@')
                        .or_else(|| pd.name.strip_prefix('%'))
                        .or_else(|| pd.name.strip_prefix('&'))
                        .unwrap_or(&pd.name)
                        .trim_start_matches(['!', '.'])
                        .to_string();
                    Value::pair(key, value)
                } else {
                    value
                })
            })
            .collect::<Vec<_>>();
        self.env = saved_env;
        Ok(Value::parametric_role(
            Symbol::intern(&role_name),
            type_args,
        ))
    }

    /// The pun class of a role whose type parameters all have defaults,
    /// bound to those defaults: what `E.new` or `E.method` constructs or
    /// calls through for `role E[::R = Any] { }`. `None` for anything else.
    // Cost: binding the defaults, plus `ensure_parametric_role_pun_class_for`.
    pub(crate) fn default_parametric_role_pun(
        &mut self,
        value: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let materialized = self.materialize_default_parametric_role(value.clone())?;
        if &materialized == value {
            return Ok(None);
        }
        if let ValueView::ParametricRole {
            base_name,
            type_args,
        } = materialized.view()
            && let Some(punned) =
                self.ensure_parametric_role_pun_class_for(base_name.as_str(), type_args, true)?
        {
            return Ok(Some(Value::package(Symbol::intern(&punned))));
        }
        Ok(Some(materialized))
    }

}

/// Cheap, name-independent version of the same process-global check
/// `has_type_capture_binding` gates on, for a caller (like
/// `type_matches_value`) that wants to skip a whole resolution attempt
/// up front rather than ask about one specific name.
pub(crate) fn any_type_capture_seen() -> bool {
    TYPE_CAPTURE_SEEN.load(std::sync::atomic::Ordering::Relaxed)
}

/// [`crate::value::missing_param::optional_type_object_name`].
// Cost: O(n), n = length of the constraint.
#[inline]
pub(in crate::runtime) fn optional_type_object_name(constraint: &str) -> String {
    crate::value::missing_param::optional_type_object_name(constraint)
}

/// [`crate::value::missing_param::missing_optional_param_value`].
// Cost: O(n), n = length of the parameter's constraint.
#[inline]
pub(crate) fn missing_optional_param_value(pd: &ParamDef) -> Value {
    crate::value::missing_param::missing_optional_param_value(pd)
}

pub(in crate::runtime) fn parse_generic_constraint(constraint: &str) -> Option<(&str, &str)> {
    // `ends_with` is O(1) and rejects every unparameterized name, so it
    // runs before the `[` scan rather than after it (#7696).
    if !constraint.ends_with(']') {
        return None;
    }
    let open = constraint.as_bytes().iter().position(|&b| b == b'[')?;
    if open == 0 {
        return None;
    }
    let base = &constraint[..open];
    let inner = &constraint[open + 1..constraint.len() - 1];
    if base.is_empty() || inner.is_empty() {
        return None;
    }
    Some((base, inner))
}

/// A subset predicate that can run inline: a bare block, or a one-parameter
/// lambda (`* < 100` is stored as one, see `register_subset_decl`), with no
/// placeholder of its own. Returns the body and the name its value binds to.
pub(crate) fn subset_inline_predicate(
    pred: &crate::ast::Expr,
) -> Option<(&[crate::ast::Stmt], &str)> {
    subset_inline_predicate_shape(pred)
        .filter(|(body, _)| crate::ast::collect_placeholders_shallow(body).is_empty())
        .filter(|(body, _)| !crate::compiler::body_scans::writes_topic(body))
}

/// [`subset_inline_predicate`] without the placeholder walk, for a type check
/// on a subset whose registration already established that it has none
/// (`SubsetDef::predicate_inline`).
pub(crate) fn subset_inline_predicate_shape(
    pred: &crate::ast::Expr,
) -> Option<(&[crate::ast::Stmt], &str)> {
    use crate::ast::Expr;
    match pred {
        Expr::Block(body) => Some((body.as_slice(), "_")),
        Expr::AnonSub {
            body,
            is_block: true,
            ..
        } => Some((body.as_slice(), "_")),
        Expr::Lambda { param, body, .. } => Some((body.as_slice(), param.as_str())),
        _ => None,
    }
}

/// Whether a role parameter's bound value is also its `&name` code variable:
/// a code object, with roles mixed in or not (`&f o &g` has one), or the
/// `Callable` type object an unsupplied `&cb?` binds
/// ([`crate::runtime::types::missing_optional_param_value`]), so the role body reads
/// `&cb` as a parameterisation of itself passes it on (Red's
/// `Red::Attr::Relationship[&rel1, &rel2, ...]` after `does R[&ref]`).
// Cost: O(1).
pub(crate) fn binds_as_code_variable(value: &Value) -> bool {
    match value.view() {
        ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. } => true,
        ValueView::Mixin(inner, _) => binds_as_code_variable(inner),
        ValueView::Package(name) => name == crate::sym!("Callable"),
        _ => false,
    }
}

/// The symbol of a name the `&str` readonly-set accessors are asked about.
/// Topicalizers (`given`, `with`, `for`, smartmatch, `s///`) save, mark and
/// restore the topic's readonly state by its name `_` several times per
/// execution, so it is answered from the well-known symbol instead of an
/// intern probe each time (#18274).
// Cost: O(1) for the topic; one intern otherwise.
#[inline]
fn readonly_name_sym(name: &str) -> Symbol {
    if name == "_" {
        crate::symbol::wk::topic()
    } else {
        Symbol::intern(name)
    }
}

impl crate::runtime::lexical_state::LexicalState {
    /// Open a readonly scope (call before function body execution) and return
    /// its rollback mark. Replaces the old whole-set `Arc` snapshot
    /// (`save_readonly_vars`): the two `lock inc/dec`s of the snapshot's
    /// clone + drop were a measured ~15% of the hottest call path's self time
    /// (ADR-0004 J4d), while the set almost never changes inside a frame. The
    /// mutators below journal their *actual* changes into `readonly_undo`
    /// while at least one scope is open, and [`Self::exit_readonly_frame`] replays
    /// the inverses — a frame whose params are already marked (the
    /// monomorphic/recursive steady state) journals nothing and pays two
    /// integer ops total.
    #[inline]
    pub(crate) fn enter_readonly_frame(&mut self) -> usize {
        self.readonly_frames
            .set(self.readonly_frames.get() + 1);
        // The scope sentinel bounds the cancellation peephole in
        // `unmark_readonly_sym`: an unmark may only cancel a mark journaled by
        // the *same* frame — cancelling across the sentinel would erase an
        // outer frame's rollback entry (e.g. an `is copy` param transiently
        // unmarking the caller's same-named readonly param would eat the
        // caller's own mark, leaving it writable after the inner call).
        let mut undo = self.readonly_undo.borrow_mut();
        undo.push(ReadonlyUndo::Scope);
        undo.len()
    }

    /// Close a readonly scope: undo every journaled mutation made since the
    /// matching [`Self::enter_readonly_frame`], newest first, then pop the scope
    /// sentinel. Scopes are strictly LIFO (each pairs entry/exit around one
    /// call frame); an inner scope abandoned by an error unwind is cleaned up
    /// by the enclosing exit, since rolling back to a lower mark replays the
    /// abandoned entries (and drops their sentinels) too.
    ///
    /// The actual replay lives in [`super::replay_readonly_undo`] so
    /// [`crate::vm::vm_call_state_guard::ReadonlyFrameGuard`]'s `Drop` impl —
    /// which cannot obtain `&mut Interpreter` — can run the identical logic
    /// through raw pointers into these fields' own boxed allocations.
    pub(crate) fn exit_readonly_frame(&mut self, mark: usize) {
        super::replay_readonly_undo(
            &self.readonly_vars,
            &self.readonly_undo,
            &self.readonly_frames,
            mark,
        );
    }

    /// Swap out the whole readonly state for a lazily-forced body run
    /// (gather / lazy list). The body was compiled and captured in its OWN
    /// frame's readonly context, but at force time the CONSUMER frame's marks
    /// are in effect — so a same-named writable variable of the body
    /// (`sub f($n is copy) { gather { $n div= 2 } }` forced inside
    /// `sub phi($n)`) false-positives the readonly check
    /// (99problems-31-to-40.t P37). Clearing for the duration of the force
    /// loses in-body protection of captured outer readonly names (rare) but
    /// never blocks the body's own writes. Restore with
    /// [`Self::restore_readonly_state`] on every exit path.
    ///
    /// Swaps the *contents* of the boxed cells in place rather than replacing
    /// the `Box`es themselves (which `std::mem::take`/`replace` on the field
    /// would do) — a live [`crate::vm::vm_call_state_guard::ReadonlyFrameGuard`]
    /// further up the call stack may hold a raw pointer into these fields'
    /// current allocations, and replacing the `Box` would free that
    /// allocation out from under it.
    pub(crate) fn take_readonly_state(&mut self) -> super::SavedReadonlyState {
        super::SavedReadonlyState {
            vars: std::mem::take(&mut *self.readonly_vars.borrow_mut()),
            undo: std::mem::take(&mut *self.readonly_undo.borrow_mut()),
            frames: self.readonly_frames.replace(0),
        }
    }

    /// Restore the readonly state saved by [`Self::take_readonly_state`].
    /// See that method's doc comment for why this writes into the existing
    /// boxed cells' contents instead of replacing the `Box`es.
    pub(crate) fn restore_readonly_state(&mut self, saved: super::SavedReadonlyState) {
        *self.readonly_vars.borrow_mut() = saved.vars;
        *self.readonly_undo.borrow_mut() = saved.undo;
        self.readonly_frames.set(saved.frames);
    }
}


impl crate::runtime::lexical_state::LexicalState {
    /// Check if a variable is readonly.
    pub(crate) fn is_readonly(&self, name: &str) -> bool {
        self.readonly_kind(name).is_some()
    }

    /// Check if an already-interned name is readonly.
    #[inline]
    pub(crate) fn is_readonly_sym(&self, sym: Symbol) -> bool {
        self.readonly_vars.borrow().contains_key(&sym)
    }

    /// Why `name` is readonly, or `None` when it is writable.
    #[inline]
    pub(crate) fn readonly_kind(&self, name: &str) -> Option<ReadonlyKind> {
        // An empty set answers without the name's symbol, and a name that was
        // never interned is not in it: neither probe interns.
        if self.no_readonly_vars() {
            return None;
        }
        let sym = if name == "_" {
            crate::symbol::wk::topic()
        } else {
            Symbol::lookup(name)?
        };
        self.readonly_kind_sym(sym)
    }

    /// [`Self::readonly_kind`] for an already-interned name.
    #[inline]
    pub(crate) fn readonly_kind_sym(&self, sym: Symbol) -> Option<ReadonlyKind> {
        self.readonly_vars.borrow().get(&sym).copied()
    }

    /// Mark a variable as readonly *as a binding alias* — a non-`is rw`
    /// parameter or a `for`-loop alias. See [`ReadonlyKind`] for the other
    /// kinds and [`Self::mark_readonly_with`] for how to record them.
    pub(crate) fn mark_readonly(&mut self, name: &str) {
        self.mark_readonly_sym(Symbol::intern(name));
    }

    /// Mark the scalar parameters synthesized for a placeholder block as
    /// readonly aliases. Placeholder parameters are stored with their twigil
    /// (`^name`/`:name`) in `SubData::params`, and assignment targets preserve
    /// that name. Also mark the de-twigilled spelling because reads and some
    /// lowered writes resolve through that alias. Aggregate placeholders have
    /// their own container semantics and are deliberately left out here.
    pub(crate) fn mark_placeholder_params_readonly(&mut self, params: &[String]) {
        for param in params {
            let Some(name) = param.strip_prefix('^').or_else(|| param.strip_prefix(':')) else {
                continue;
            };
            if !name.is_empty() {
                self.mark_readonly(param);
                self.mark_readonly(name);
            }
        }
    }

    /// Set the parameters of a block that a native `map`/`grep`/`first` loop
    /// runs, inside the loop's readonly scope. They are new variables, so a
    /// mark on a name of the caller's (`sub f($x, &c)`) is not theirs; the
    /// body's own prologue marks the readonly ones.
    // Cost: O(p), p = parameters.
    pub(crate) fn enter_loop_params(&mut self, params: &[String], syms: &[Symbol]) {
        if !self.no_readonly_vars() {
            for &sym in syms {
                self.unmark_readonly_sym(sym);
            }
        }
        self.mark_placeholder_params_readonly(params);
    }

    /// Mark a variable as readonly, recording *why*.
    pub(crate) fn mark_readonly_with(&mut self, name: &str, kind: ReadonlyKind) {
        self.mark_readonly_sym_with(readonly_name_sym(name), kind);
    }

    /// Put a name back into the state a previous [`Self::readonly_kind`] read
    /// observed: writable when `kind` is `None`, readonly *with the same kind*
    /// otherwise. Used by the save/override/restore pairs around a topic
    /// (`$_`) whose readonly-ness is borrowed from another lvalue.
    pub(crate) fn restore_readonly(&mut self, name: &str, kind: Option<ReadonlyKind>) {
        match kind {
            Some(kind) => self.mark_readonly_with(name, kind),
            None => self.unmark_readonly(name),
        }
    }

    /// Mark an already-interned name as a readonly binding alias.
    #[inline]
    pub(crate) fn mark_readonly_sym(&mut self, sym: Symbol) {
        self.mark_readonly_sym_with(sym, ReadonlyKind::Alias);
    }

    /// Mark the constant `K::@B` of a package. Its qualified name means the
    /// constant anywhere, so the mark does not end with the scope that is open:
    /// it is kept out of the journal.
    // Cost: O(1).
    pub(crate) fn mark_package_constant(&mut self, sym: Symbol) {
        self.readonly_vars
            .borrow_mut()
            .insert(sym, ReadonlyKind::ImmutableValue);
    }

    /// Mark an already-interned name as readonly with an explicit kind. The
    /// membership test comes first so a no-op mark (the common case: a
    /// recursive/monomorphic call re-marking a param the caller's frame
    /// already marked) journals nothing.
    #[inline]
    pub(crate) fn mark_readonly_sym_with(&mut self, sym: Symbol, kind: ReadonlyKind) {
        // The steady state of a recursive/monomorphic call: the name is already
        // in the set with exactly this kind (an outer frame marked it), so the
        // insert would overwrite a value with itself and the journal arm below
        // would be `Some(_) => {}`. Answering that from the set's direct-mapped
        // cache turns a hash insert into one array load on the hottest path.
        let already = self.readonly_vars.borrow().marked_with(sym, kind);
        if already {
            return;
        }
        let previous = self.readonly_vars.borrow_mut().insert(sym, kind);
        if self.readonly_frames.get() == 0 {
            return;
        }
        match previous {
            None => self
                .readonly_undo
                .borrow_mut()
                .push(ReadonlyUndo::Marked(sym)),
            Some(old) if old != kind => self
                .readonly_undo
                .borrow_mut()
                .push(ReadonlyUndo::Rekinded(sym, old)),
            Some(_) => {}
        }
    }

    /// True when nothing at all is marked readonly. Lets a caller on the
    /// declaration hot path skip the sigil-strip + `Symbol::intern` that
    /// [`Self::unmark_readonly`] would need just to miss.
    #[inline]
    pub(crate) fn no_readonly_vars(&self) -> bool {
        self.readonly_vars.borrow().is_empty()
    }

    /// Remove a variable from the readonly set.
    pub(crate) fn unmark_readonly(&mut self, name: &str) {
        // Nothing to remove from an empty set, nor under a name never interned.
        if self.no_readonly_vars() {
            return;
        }
        let sym = if name == "_" {
            crate::symbol::wk::topic()
        } else {
            match Symbol::lookup(name) {
                Some(sym) => sym,
                None => return,
            }
        };
        self.unmark_readonly_sym(sym);
    }

    /// Clear a readonly mark on the topic `_`, if there is one.
    ///
    /// Every routine and method call has to do this before binding its own
    /// `$_` (a caller's `given`/`with`/`for` may have marked the topic
    /// read-only, and that must not leak into the callee). The guard used to
    /// be "is the readonly set non-empty", which is true for any program with
    /// a single readonly parameter live anywhere on the stack -- so the call
    /// paid a full hash `remove` that missed. `ReadonlySet` tracks the topic's
    /// membership directly, so the common case is one branch and no hashing.
    #[inline]
    pub(crate) fn unmark_readonly_topic(&mut self) {
        // Bind first: the `borrow()` must end before `unmark_readonly_sym`
        // takes a `borrow_mut()`.
        let marked = self.readonly_vars.borrow().topic_marked();
        if marked {
            self.unmark_readonly_sym(crate::symbol::wk::topic());
        }
    }

    /// Remove an already-interned name from the readonly set. Like
    /// `mark_readonly_sym`, a no-op unmark journals nothing. A remove that
    /// exactly cancels the journal's newest entry (the per-iteration
    /// mark/unmark churn of loop topics) pops it instead of appending, so a
    /// long loop inside an open scope keeps the journal flat. The scope
    /// sentinel bounds the cancellation to the current frame's own entries —
    /// an outer frame's mark stays journaled so its exit re-marks the name.
    #[inline]
    pub(crate) fn unmark_readonly_sym(&mut self, sym: Symbol) {
        let removed = self.readonly_vars.borrow_mut().remove(&sym);
        if let Some(kind) = removed
            && self.readonly_frames.get() > 0
        {
            let mut undo = self.readonly_undo.borrow_mut();
            if undo.last() == Some(&ReadonlyUndo::Marked(sym)) {
                undo.pop();
            } else {
                undo.push(ReadonlyUndo::Unmarked(sym, kind));
            }
        }
    }
}

/// Whether `value`, the default of a raw parameter, is a container the
/// parameter can write to: a variable's or an element's, a missing element
/// that the first write makes, or a `Proxy`.
// Cost: O(1).
pub(crate) fn is_default_container(value: &Value) -> bool {
    value.is_container_ref() || value.is_hash_entry_ref_value() || value.is_proxy_value()
}

#[cfg(test)]
mod value_is_defined_tests {
    use super::*;

    /// #8507: a `ContainerRef` cell whose own content is a `ContainerRef`
    /// back to itself must not deadlock `value_is_defined`'s recursive
    /// `.lock()`. No Raku container can legitimately contain itself, but the
    /// crash-safety fix must hold even if mutsu's container machinery
    /// manages to create one anyway. This test hangs forever pre-fix.
    #[test]
    fn value_is_defined_does_not_deadlock_on_a_self_referential_cell() {
        let cell_val = Value::NIL.into_container_ref();
        let arc = match cell_val.view() {
            ValueView::ContainerRef(arc) => arc.clone(),
            _ => unreachable!("into_container_ref always returns a ContainerRef"),
        };
        arc.store(cell_val.clone());
        assert!(value_is_defined(&cell_val));
    }
}
