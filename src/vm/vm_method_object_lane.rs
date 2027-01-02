//! Calls of a Method object a user class declares, without reading the object
//! on every call.
//!
//! `$m($obj, ...)` with `$m` from `.^lookup` replays the plan of `$obj.m(...)`
//! (`vm_method_object_plan`), but first had to find out from the object's
//! attributes which method of which class it stands for: some twenty probes
//! and five interned strings, more than the call itself. The answer depends on
//! the object and on the registry only, so it is kept per object for one
//! generation of the registry. An object is recorded when it is called for the
//! second time in a row, so that `$obj.^lookup('m')($obj)`, which makes a new
//! object each time, records nothing.

use super::*;
use crate::symbol::Symbol;
use crate::value::{InstanceAttrs, RoutineCell, Value, ValueView};

/// How many Method objects are remembered at once.
const KEPT: usize = 8;

/// What a remembered Method object stands for.
#[derive(Clone)]
struct MethodObjectTarget {
    /// The object's attributes: its identity, and held so that the address
    /// cannot be another object's.
    object: crate::gc::Gc<InstanceAttrs>,
    owner: Symbol,
    method: Symbol,
    /// The declaration the object carries; `None` for a multi's dispatcher.
    cell: Option<RoutineCell>,
}

/// The remembered Method objects of an interpreter.
// Grows to `KEPT` entries, emptied when the registry's methods change.
#[derive(Default)]
pub(crate) struct MethodObjectTargets {
    generation: u64,
    entries: Vec<MethodObjectTarget>,
    /// The entry the next new one replaces.
    next: usize,
    /// The id of the object last seen that is not remembered.
    seen: Option<u64>,
}

impl Interpreter {
    /// The call of the Method object `target` with `args`, the invocant first,
    /// when what it stands for is remembered (or is recorded now) and the
    /// receiver's plan answers it. `None`, with nothing changed, otherwise.
    /// The caller has no argument with a container to hand over.
    // Cost: O(1) to find the object, then `try_method_object_call_plan`; O(c * p)
    // once per object and registry generation, c = candidates of the method in
    // the owner's MRO, p = parameters.
    pub(crate) fn try_method_object_lane(
        &mut self,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let peek = target.as_instance()?;
        if !crate::sym_in!(peek.class_name, "Method" | "Submethod") {
            return None;
        }
        let (invocant, rest) = args.split_first()?;
        if invocant.is_container_ref()
            || rest.iter().any(super::vm_call_autothread::arg_is_junction)
            || self.types.has_any_wrap_chains()
            || self.types.find_method_on(peek.class_name)
            || self.dispatch.raw_invocant_arrival.is_some()
            || self
                .dispatch
                .call_arg_sources
                .as_ref()
                .is_some_and(|sources| !sources.natives().is_empty())
        {
            return None;
        }
        let generation = self.types.registry().method_generation;
        let kept = &mut self.caches.method_object_targets;
        if kept.generation != generation {
            *kept = MethodObjectTargets {
                generation,
                ..Default::default()
            };
        }
        let address = crate::gc::Gc::as_ptr(&peek.attributes);
        let found = kept
            .entries
            .iter()
            .find(|entry| std::ptr::eq(crate::gc::Gc::as_ptr(&entry.object), address));
        let entry = match found {
            Some(entry) => entry.clone(),
            None => {
                if kept.seen != Some(peek.id) {
                    kept.seen = Some(peek.id);
                    return None;
                }
                let entry = self.method_object_target(target)?;
                let kept = &mut self.caches.method_object_targets;
                if kept.entries.len() < KEPT {
                    kept.entries.push(entry.clone());
                } else {
                    kept.entries[kept.next] = entry.clone();
                    kept.next = (kept.next + 1) % KEPT;
                }
                entry
            }
        };
        // A dispatcher's candidates are those of the plain call only on the
        // owner itself.
        if entry.cell.is_none()
            && !matches!(invocant.view(),
                ValueView::Instance { class_name, .. } | ValueView::Package(class_name)
                if class_name == entry.owner)
        {
            return None;
        }
        self.try_method_object_call_plan(
            entry.owner,
            entry.method,
            entry.cell.as_ref(),
            invocant,
            rest,
        )
    }

    /// A call of the Method object `target`, with the attributes `attrs`, that
    /// passes a Junction: threads over it unless the method takes it whole, as
    /// a call by name does. `None` when no argument behind the invocant
    /// threads.
    // Cost: O(a) without a Junction, a = arguments; else O(c * p) per level, c =
    // candidates of the method, p = their parameters, plus a call for each
    // eigenstate.
    pub(crate) fn autothread_method_object_call(
        &mut self,
        target: &Value,
        attrs: &crate::value::AttrMap,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let (_, rest) = args.split_first()?;
        let mut indices: Vec<usize> = (0..rest.len())
            .filter(|&i| super::vm_call_autothread::arg_is_junction(&rest[i]))
            .collect();
        if indices.is_empty() {
            return None;
        }
        let (Some(ValueView::Str(owner)), Some(ValueView::Str(method))) = (
            attrs
                .get(crate::sym!("__mutsu_lookup_class"))
                .map(Value::view),
            attrs
                .get(crate::sym!("__mutsu_lookup_method"))
                .map(Value::view),
        ) else {
            return None;
        };
        let only_params = {
            let registry = self.types.registry();
            let defs = registry.user_method_overloads(owner.as_str(), method.as_str())?;
            match defs.first()? {
                def if !def.is_multi => Some(def.param_defs.clone()),
                _ => None,
            }
        };
        match only_params {
            Some(params) => {
                indices = self.autothread_indices_for_method_params(rest, &indices, &params);
            }
            None => self.retain_indices_no_candidate_takes_whole(
                owner.as_str(),
                method.as_str(),
                rest,
                &mut indices,
            ),
        }
        if indices.is_empty() {
            return None;
        }
        let place = self.pick_autothread_junction_index(rest, &indices);
        let (kind, eigenstates, named) = Self::extract_junction_from_arg(&rest[place])?;
        let mut results = Vec::with_capacity(eigenstates.len());
        for eigenstate in eigenstates.iter() {
            let mut threaded = args.to_vec();
            threaded[place + 1] = match &named {
                Some(key) => Value::pair(key.clone(), eigenstate.clone()),
                None => eigenstate.clone(),
            };
            match self.call_method_object_instance(target, &threaded)? {
                Ok(result) => results.push(result),
                Err(e) => return Some(Err(e)),
            }
        }
        Some(Ok(Value::junction(kind, results)))
    }

    /// What the Method object `target` stands for, when a call of it is the
    /// plain call of a user class's public method none of whose candidates
    /// takes a container: the conditions `try_call_method_object_value` and
    /// `call_method_object_on_args` ask in front of the plan.
    // Cost: O(c * p), c = candidates of the method in the owner's MRO, p =
    // parameters.
    fn method_object_target(&mut self, target: &Value) -> Option<MethodObjectTarget> {
        let peek = target.as_instance()?;
        let object = peek.attributes.clone();
        if self.has_user_method_sym(peek.class_name.as_str(), crate::sym!("CALL-ME")) {
            return None;
        }
        let attrs = object.as_map();
        let holds = |key| matches!(attrs.get(key).map(Value::view), Some(ValueView::Bool(true)));
        let name = |key| match attrs.get(key).map(Value::view) {
            Some(ValueView::Str(name)) => Some(Symbol::intern(&name)),
            _ => None,
        };
        if holds(crate::sym!("multi")) || holds(crate::sym!("__mutsu_private_method")) {
            return None;
        }
        let owner = name(crate::sym!("__mutsu_lookup_class"))?;
        let method = name(crate::sym!("__mutsu_lookup_method"))?;
        let cell = crate::runtime::dispatcher_wrap::method_object_cell(&attrs);
        if cell.is_none() && !holds(crate::sym!("is_dispatcher")) {
            return None;
        }
        drop(attrs);
        if !self.types.has_class(owner.as_str()) || Self::is_builtin_type(owner.as_str()) {
            return None;
        }
        let mro = self.types.class_mro(owner.as_str());
        let registry = self.types.registry();
        let takes_container = mro.iter().any(|class| {
            registry
                .user_method_overloads(class.as_str(), method.as_str())
                .is_some_and(|defs| {
                    defs.iter().any(|def| {
                        crate::runtime::raw_invocant::method_def_has_raw_invocant(def)
                            || def.param_defs.iter().any(|pd| {
                                pd.sigilless
                                    || pd.traits.iter().any(|t| matches!(t.as_str(), "raw" | "rw"))
                            })
                    })
                })
        });
        drop(registry);
        (!takes_container).then_some(MethodObjectTarget {
            object,
            owner,
            method,
            cell,
        })
    }

    /// [`Self::try_method_object_lane`] for a call `&m(...)` whose `arity`
    /// arguments are still on the stack, of a Method object or of one primed
    /// with positional arguments (`.assuming($obj)`). `None` leaves them there.
    // Cost: O(a + p) plus `try_method_object_lane`, a = arguments, p = primers.
    pub(super) fn code_var_method_object(
        &mut self,
        code: &CompiledCode,
        target: &Value,
        arity: usize,
        arg_sources_idx: Option<u32>,
    ) -> Option<Result<(), RuntimeError>> {
        let start = self.stack.len().checked_sub(arity)?;
        let kinds = crate::vm::vm_call_helpers::stack_arg_kinds(code, arg_sources_idx);
        if kinds.named || kinds.slip {
            return None;
        }
        let primed;
        let object = match target.view() {
            ValueView::Instance { class_name, .. }
                if crate::sym_in!(class_name, "Method" | "Submethod") =>
            {
                primed = None;
                target.clone()
            }
            ValueView::Sub(data)
                if !data.assumed_positional.is_empty()
                    && data.compiled_code.is_none()
                    && data.compiled_routine.is_none() =>
            {
                let object = data
                    .env
                    .get_sym(crate::symbol::wk::assuming_callee_marker())?
                    .clone();
                // A dispatcher's carrier can be wrapped like any code object.
                if self.has_wrap_chain(&data) || self.routine_call_me_view(target).is_some() {
                    return None;
                }
                primed = Some(super::vm_closure_light_primed::with_primers(
                    &data,
                    &self.stack[start..],
                )?);
                object
            }
            _ => return None,
        };
        if crate::vm::vm_call_helpers::native_args_mask(code, arg_sources_idx) != 0 {
            return None;
        }
        let args = primed.unwrap_or_else(|| self.stack[start..].to_vec());
        if args.iter().any(|arg| {
            arg.is_container_ref()
                || arg.is_varref()
                || arg.is_proxy_value()
                || arg.is_string_pair_value()
                || Self::is_callsite_line_marker(arg)
        }) {
            return None;
        }
        loan_env!(self, set_pending_callsite_line(None));
        let result = self.try_method_object_lane(&object, &args)?;
        self.stack.truncate(start);
        Some(result.map(|value| {
            self.apply_pending_rw_writeback(code);
            self.stack.push(value);
        }))
    }
}
