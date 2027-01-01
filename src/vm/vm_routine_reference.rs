//! Reading `&name` of a routine that closes over nothing (ADR-23784).
//!
//! A `&name` read resolves the name through every scope that may hold it and
//! then builds the routine's code object: a filtered copy of the visible env,
//! the clone id of its registration, its parameters. A code object of the
//! same routine kept from an earlier read (`my &f = &name`) already has to
//! behave as a fresh one: they share the id, the composition cell and the
//! body. So for a routine whose body names no variable outside itself, a later
//! read answers the code object an earlier one built.
//!
//! The entry is keyed by the name and the package of the read, as the
//! name-keyed call caches are, and rests on the same facts: the routine
//! table's generation and the world stamp of a plain call verdict
//! (ADR-23021 D2). What those cannot vouch for is asked on every read: a
//! `&name` binding in the env, an open block import, a linked activation, and
//! the clone id of the registration, which every run of the declaration
//! renews.
//!
//! A built-in operator that no routine of the program extends (`&[cmp]`,
//! `&infix:<+>`) is a by-name reference with no code object behind it. Finding
//! that out searches the whole table for candidates, so it is kept as well:
//! a declaration of the operator changes the same facts.
//!
//! The dispatcher of a `multi` family is kept the same way when none of its
//! candidates closes over anything. Gathering and ranking the family is most
//! of what such a read costs. It has no registration id of its own, so the
//! entry records the one its declaration had.
//!
//! An entry must not keep a user's object alive after the program dropped it.
//! The names a routine binds itself (`@_`, `$/`), another scope's variables
//! under their reserved `OUTER::` names and the reading block are of no use to
//! such a body, so its code object is built without them. One whose env still
//! holds anything but plain values and declared routines is not kept.

use super::*;
use crate::runtime::gen_cache::GenCache;
use crate::symbol::Symbol;

/// The code objects kept for later `&name` reads, by name and package.
#[derive(Default)]
pub(crate) struct RoutineReferences {
    entries: GenCache<(Symbol, Symbol), RoutineReference>,
    /// Entries written since the table was last emptied.
    written: usize,
}

struct RoutineReference {
    value: Value,
    world_gen: u64,
    /// The registration of a dispatcher's family when it was built
    /// ([`Interpreter::dispatcher_registration`]).
    registration: Option<u64>,
}

/// Writes after which the table starts over, which bounds what it holds.
const MAX_WRITES: usize = 512;

impl RoutineReferences {
    // Cost: O(e), e = entries.
    pub(crate) fn clear(&mut self) {
        self.entries.clear();
        self.written = 0;
    }
}

impl Interpreter {
    /// [`Self::resolve_amp_var_for`] for a `&name` read, answered from an
    /// earlier read of the same routine when nothing can tell them apart (see
    /// the module doc).
    // Cost: O(d) for a kept one, d = env depth (one probe per tier); else as
    // `resolve_amp_var_for`, plus O(s), s = names the code object captured.
    pub(super) fn routine_reference(
        &mut self,
        code: &CompiledCode,
        name: &str,
        name_sym: Symbol,
    ) -> Value {
        self.kept_routine_reference(code, name, name_sym, |vm| {
            vm.resolve_amp_var_for(code, name, name_sym)
        })
    }

    /// [`Self::resolve_code_var_unshadowed`] for a `&name` read in the chunk
    /// that declares `sub name`, kept as [`Self::routine_reference`] keeps it.
    // Cost: as `routine_reference`.
    pub(super) fn own_routine_reference(
        &mut self,
        code: &CompiledCode,
        name: &str,
        name_sym: Symbol,
    ) -> Value {
        self.kept_routine_reference(code, name, name_sym, |vm| {
            vm.resolve_code_var_unshadowed(name)
        })
    }

    /// The code object kept for `&name`, or what `resolve` answers.
    // Cost: O(d) for a kept one, d = env depth (one probe per tier); else as
    // `resolve`, plus O(s), s = names the code object captured.
    fn kept_routine_reference(
        &mut self,
        code: &CompiledCode,
        name: &str,
        name_sym: Symbol,
        resolve: impl Fn(&mut Self) -> Value,
    ) -> Value {
        if !self.routine_reference_may_be_kept(code, name, name_sym) {
            return resolve(self);
        }
        self.sync_world_wraps();
        self.sync_world_tokens();
        let key = (name_sym, self.current_package_sym());
        let generation = self.caches.fn_resolve_gen;
        let world_gen = self.plain_call_world_gen();
        if let Some(kept) = self.caches.routine_references.entries.get(generation, &key)
            && kept.world_gen == world_gen
            && match kept.value.view() {
                ValueView::Sub(data) => {
                    let registration =
                        self.registration_clone_id(data.package.as_str(), data.name.as_str());
                    if is_dispatcher(&data) {
                        registration == kept.registration
                    } else {
                        registration == Some(data.id)
                    }
                }
                _ => true,
            }
        {
            let value = kept.value.clone();
            #[cfg(debug_assertions)]
            debug_check_routine_reference(name, &resolve(self), &value);
            return value;
        }
        let value = resolve(self);
        if generation == self.caches.fn_resolve_gen
            && world_gen == self.plain_call_world_gen()
            && let Some(value) = self.without_reading_frame(&value, name_sym)
        {
            let table = &mut self.caches.routine_references;
            if table.written >= MAX_WRITES {
                table.clear();
            }
            table.written += 1;
            let kept = value.clone();
            let registration = self.dispatcher_registration(&value);
            let table = &mut self.caches.routine_references;
            table.entries.insert(
                generation,
                key,
                RoutineReference {
                    value: kept,
                    world_gen,
                    registration,
                },
            );
            return value;
        }
        value
    }

    /// Whether the scopes around this read leave `name` to the routine table.
    // Cost: O(d), d = env depth.
    fn routine_reference_may_be_kept(
        &self,
        code: &CompiledCode,
        name: &str,
        name_sym: Symbol,
    ) -> bool {
        name.starts_with(|c: char| c.is_alphabetic() || c == '_')
            && (!name.contains(':') || is_operator_name(name))
            && !self.name_caches_skipped(name_sym)
            && !code.may_declare_static_view_routine()
            && self.module.import_scope_stack.is_empty()
            && self
                .env()
                .get_sym(crate::runtime::dispatch_key::amp_sym(name_sym))
                .is_none()
            && self.env().get_sym(crate::symbol::wk::in_eval()).is_none()
            && !(self.env().chain_has_static_link()
                && self.env().frame_activation_binds_routine(name))
    }

    /// `value`, just built for `&name`, without what it captured of the frame
    /// that read it, when it is the code object of a declared routine that
    /// closes over nothing.
    /// A built-in operator's by-name reference is itself.
    // Cost: O(s), s = names it captured.
    fn without_reading_frame(&self, value: &Value, name: Symbol) -> Option<Value> {
        let data = match value.view() {
            ValueView::Sub(data) => data,
            ValueView::Routine {
                package,
                name: operator,
                is_regex: false,
                captured_regex: None,
            } if operator == name
                && package == crate::sym!("GLOBAL")
                && is_operator_name(name.as_str()) =>
            {
                return Some(value.clone());
            }
            _ => return None,
        };
        if is_dispatcher(&data) {
            return self.dispatcher_without_reading_frame(&data, name);
        }
        if !self.routine_closes_over_nothing(&data, name)
            || self.registration_clone_id(data.package.as_str(), data.name.as_str())
                != Some(data.id)
        {
            return None;
        }
        let mut own = (**data).clone();
        own.env.retain(|key, _| !belongs_to_reading_frame(*key));
        own.env
            .iter()
            .all(|(_, held)| holds_no_user_object(held))
            .then(|| Value::sub_value(crate::gc::Gc::new(own)))
    }

    /// Whether `data` is the code object of the declared routine `name` and
    /// its body names no variable outside itself.
    // Cost: O(1).
    fn routine_closes_over_nothing(&self, data: &crate::value::SubData, name: Symbol) -> bool {
        let Some(routine) = &data.compiled_routine else {
            return false;
        };
        let body = &routine.code;
        data.name == name
            && data.fixtures.is_none()
            && data.captured_readonly.is_none()
            && data.assumed_positional.is_empty()
            && data.assumed_named.is_empty()
            && body.free_var_syms.is_empty()
            && body.upvalue_syms.is_empty()
            && body.free_var_writes.is_empty()
            && body.nested_sub_written_free.is_empty()
            && body.lexsub_refs.is_empty()
            && body.outer_ref_names.is_empty()
            && !body.declared_in_routine
            && !body.needs_reflective_capture
    }

    /// The registration id of the family a dispatcher value was built from.
    // Cost: O(1).
    fn dispatcher_registration(&self, value: &Value) -> Option<u64> {
        match value.view() {
            ValueView::Sub(data) if is_dispatcher(&data) => {
                self.registration_clone_id(data.package.as_str(), data.name.as_str())
            }
            _ => None,
        }
    }

    /// The dispatcher `data` of the family `name`, built for a `&name` read,
    /// with envs that hold nothing of the reading frame: what the builder put
    /// there for the family, and for each candidate what an `only` routine
    /// captures. `None` when a candidate or a proto that runs closes over
    /// anything.
    // Cost: O(c * s), c = candidates, s = names a candidate captures.
    fn dispatcher_without_reading_frame(
        &self,
        data: &crate::value::SubData,
        name: Symbol,
    ) -> Option<Value> {
        use crate::symbol::wk;
        if data.name != name || data.fixtures.is_some() {
            return None;
        }
        let (candidates, kind) = data
            .env
            .get_sym(wk::multi_dispatch_candidates())?
            .clone()
            .into_array()?;
        // A proto without candidates is a routine of its own at every read:
        // no declaration holds a cell for its family.
        if candidates.is_empty() {
            return None;
        }
        let candidates = candidates
            .iter()
            .map(|candidate| self.candidate_without_reading_frame(candidate, name))
            .collect::<Option<Vec<_>>>()?;
        let mut env = Env::new();
        env.insert_sym(
            wk::multi_dispatch_candidates(),
            Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(candidates)),
                kind,
            ),
        );
        if let Some(proto) = data.env.get_sym(wk::multi_dispatch_proto()) {
            env.insert_sym(
                wk::multi_dispatch_proto(),
                self.candidate_without_reading_frame(proto, name)?,
            );
        }
        if let Some(proto) = data.env.get_sym(wk::multi_dispatch_declared_proto()) {
            env.insert_sym(
                wk::multi_dispatch_declared_proto(),
                only_star_proto_without_reading_frame(proto)?,
            );
        }
        for key in [
            wk::callable_type(),
            crate::symbol::well_known::multi_dispatch_name(),
            crate::sym!("__mutsu_multi_dispatch_gen"),
            wk::multi_dispatch_builtin_fallback(),
            wk::multi_dispatch_proto_shadows_core(),
            wk::multi_dispatch_lexical_family(),
        ] {
            if let Some(held) = data.env.get_sym(key) {
                env.insert_sym(key, held.clone());
            }
        }
        let mut own = data.clone();
        own.env = env;
        Some(Value::sub_value(crate::gc::Gc::new(own)))
    }

    /// The candidate code object `candidate` of the family `name` as
    /// [`Self::without_reading_frame`] leaves an `only` routine's.
    // Cost: O(s), s = names it captures.
    fn candidate_without_reading_frame(&self, candidate: &Value, name: Symbol) -> Option<Value> {
        let ValueView::Sub(data) = candidate.view() else {
            return None;
        };
        if !self.routine_closes_over_nothing(&data, name) {
            return None;
        }
        let mut env = self.routine_code_object_env(data.compiled_routine.as_ref());
        env.retain(|key, _| !belongs_to_reading_frame(*key));
        copy_routine_marks(&data.env, &mut env);
        if !env.iter().all(|(_, held)| holds_no_user_object(held)) {
            return None;
        }
        let mut own = (**data).clone();
        own.env = env;
        Some(Value::sub_value(crate::gc::Gc::new(own)))
    }
}

/// Whether `data` is the dispatcher value of a `multi` family.
// Cost: O(1) env probe.
fn is_dispatcher(data: &crate::value::SubData) -> bool {
    data.env
        .contains_key_sym(crate::symbol::wk::multi_dispatch_candidates())
}

/// Give `env` the routine's own kind, return type and `is default` mark as
/// `from` has them; those of the reading frame are not the routine's.
// Cost: O(1).
fn copy_routine_marks(from: &Env, env: &mut Env) {
    for key in [
        crate::symbol::wk::callable_type(),
        crate::symbol::wk::multi_is_default(),
        crate::symbol::well_known::return_type(),
    ] {
        env.remove_sym(key);
        if let Some(held) = from.get_sym(key) {
            env.insert_sym(key, held.clone());
        }
    }
}

/// An only-star proto's code object, which is kept for introspection and
/// never runs, without the frame that read it. `None` when a parameter holds
/// an expression, which could name that frame's variables.
// Cost: O(p), p = its parameters.
fn only_star_proto_without_reading_frame(proto: &Value) -> Option<Value> {
    let ValueView::Sub(data) = proto.view() else {
        return None;
    };
    let plain = data.fixtures.is_none()
        && data.param_defs.iter().all(|param| {
            param.default.is_none()
                && param.where_constraint.is_none()
                && param.sub_signature.is_none()
        });
    if !plain {
        return None;
    }
    let mut env = Env::new();
    copy_routine_marks(&data.env, &mut env);
    let mut own = (**data).clone();
    own.env = env;
    Some(Value::sub_value(crate::gc::Gc::new(own)))
}

/// Whether `name` is an operator's full name, `infix:<cmp>`.
// Cost: O(n), n = length of the name.
fn is_operator_name(name: &str) -> bool {
    name.ends_with('>')
        && ["infix:<", "prefix:<", "postfix:<"]
            .iter()
            .any(|category| name.starts_with(category))
}

/// A kept code object is the routine a fresh read builds.
// Cost: O(1) (debug builds only).
#[cfg(debug_assertions)]
fn debug_check_routine_reference(name: &str, fresh: &Value, kept: &Value) {
    let same = match (fresh.view(), kept.view()) {
        (ValueView::Sub(fresh), ValueView::Sub(kept)) if is_dispatcher(&kept) => {
            let bodies = |data: &crate::value::SubData| -> Vec<Option<*const ()>> {
                let held = data
                    .env
                    .get_sym(crate::symbol::wk::multi_dispatch_candidates())
                    .cloned()
                    .and_then(Value::into_array);
                held.map_or_else(Vec::new, |(candidates, _)| {
                    candidates
                        .iter()
                        .map(|candidate| match candidate.view() {
                            ValueView::Sub(data) => data
                                .compiled_routine
                                .as_ref()
                                .map(|body| Arc::as_ptr(body).cast()),
                            _ => None,
                        })
                        .collect()
                })
            };
            fresh.package == kept.package
                && fresh.routine_cell.same(&kept.routine_cell)
                && bodies(&fresh) == bodies(&kept)
        }
        (ValueView::Sub(fresh), ValueView::Sub(kept)) => {
            fresh.id == kept.id
                && fresh.package == kept.package
                && match (&fresh.compiled_routine, &kept.compiled_routine) {
                    (Some(fresh), Some(kept)) => Arc::ptr_eq(fresh, kept),
                    _ => false,
                }
        }
        (
            ValueView::Routine {
                package: fresh_package,
                name: fresh_name,
                ..
            },
            ValueView::Routine { package, name, .. },
        ) => fresh_package == package && fresh_name == name,
        _ => false,
    };
    debug_assert!(
        same,
        "a kept `&{name}` is not the routine the name resolves to"
    );
}

/// Whether the env entry `key` is one a routine that names no outer variable
/// cannot read: its own topic, match and slurpy variables, another scope's
/// variable under its `OUTER::` name, the block and the Pod around the read.
// Cost: O(n), n = length of the key.
fn belongs_to_reading_frame(key: Symbol) -> bool {
    use crate::symbol::flags;
    key.flags() & flags::ROUTINE_OWNED != 0
        || matches!(key.as_str(), "@_" | "%_" | "&?BLOCK" | "=pod")
        || key
            .as_str()
            .contains(crate::meta_ns::MetaNs::Outer.prefix())
}

/// Whether keeping `value` keeps no object, container or closure of the
/// program alive. A declared routine lives as long as its registration.
// Cost: O(1).
fn holds_no_user_object(value: &Value) -> bool {
    match value.view() {
        ValueView::Nil
        | ValueView::Bool(_)
        | ValueView::Int(_)
        | ValueView::Num(_)
        | ValueView::Str(_)
        | ValueView::Package(_)
        | ValueView::Routine { .. } => true,
        ValueView::Sub(data) => data.compiled_routine.is_some() && data.fixtures.is_none(),
        _ => false,
    }
}
