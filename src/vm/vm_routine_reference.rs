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
                    self.registration_clone_id(data.package.as_str(), data.name.as_str())
                        == Some(data.id)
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
            table.entries.insert(
                generation,
                key,
                RoutineReference {
                    value: kept,
                    world_gen,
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
        if !self.routine_closes_over_nothing(&data, name) {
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
            && self.registration_clone_id(data.package.as_str(), data.name.as_str())
                == Some(data.id)
    }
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
