//! The containers of a method call's arguments, for a callee that runs apart
//! from the call site: the next candidate of a `callsame`, every candidate of
//! `.+f($n)`, every element's method of `».f($n)` (#25897).
//!
//! A method call passes a variable as its value, and names the variable
//! beside it (`pending_call_arg_sources`). The binder of the winner turns the
//! name into the container while the caller's frame is current. A later callee
//! has no such frame left to look in, so it gets the container itself.

use super::vm_method_container_params::MethodContainerBind;
use super::*;

impl Interpreter {
    /// Put the container of each argument that names a scalar variable into
    /// `args`. Must run while the caller's frame is current.
    // Cost: O(a), a = arguments, plus one cell promotion per variable.
    pub(crate) fn hand_on_containers(&mut self, args: &mut [Value]) {
        let count = args.len();
        let Some(sources) = self
            .dispatch
            .pending_call_arg_sources_handle()
            .filter(|sources| sources.len() == count)
        else {
            return;
        };
        for idx in 0..count {
            let Some(source) = sources[idx].as_deref() else {
                continue;
            };
            let (key, value) = match args[idx].as_string_pair() {
                Some((key, value)) => (Some(key.clone()), value.clone()),
                None => (None, args[idx].clone()),
            };
            if value.is_container_ref() || value.is_proxy_value() {
                continue;
            }
            let named = key.is_some();
            // An element of a slipped hash: `callsame` behind `f(|%h)`.
            if let Some(key) = &key
                && super::vm_slip_hash_sources::is_slip_marker(source)
            {
                if let Some(cell) =
                    Self::slip_element_cell(&self.dispatch.call_slip_hashes, Some(source), key)
                {
                    args[idx] = Value::pair(key.to_string(), cell);
                }
                continue;
            }
            let variable = match source.split_once('=') {
                Some((_, variable)) if named => variable,
                _ => source,
            };
            // The binder has rules of its own for these; a Capture of one
            // holds its container.
            if is_special_variable(variable) {
                let Some(cell) = self.special_variable_cell(variable, &value) else {
                    continue;
                };
                args[idx] = match key {
                    Some(key) => Value::pair(key, cell),
                    None => cell,
                };
                continue;
            }
            let bind = self.capture_arg_bind(named, idx, &value, count);
            let handed = match bind {
                Some(
                    MethodContainerBind::Readonly
                    | MethodContainerBind::Relay
                    | MethodContainerBind::Proxy,
                ) => continue,
                Some(_) => self.promote_classified_container_arg(bind, named, idx, value),
                None => {
                    let cell = Symbol::lookup(variable)
                        .and_then(|sym| self.captured_argument_cell(sym, value.unwrap_varref()));
                    let Some(cell) = cell else { continue };
                    cell
                }
            };
            args[idx] = match key {
                Some(key) => Value::pair(key, handed),
                None => handed,
            };
        }
    }

    /// Put the containers of the special variables among `args` into them, for
    /// a call of `method` that a deferral may hand on. The winner has to bind
    /// the same container as the next candidate, and would make one of its
    /// own by the name. Answers whether there are any.
    // Cost: O(1) in a program that names no deferral builtin and for a method
    // that takes no container; else O(a), a = arguments, plus one cell
    // promotion per special variable.
    pub(super) fn seat_special_arguments(&mut self, method: Symbol, args: &mut [Value]) -> bool {
        if args.is_empty()
            || !crate::opcode::dispatcher_possible()
            || !self.method_name_takes_containers(method)
        {
            return false;
        }
        let special = |source: &Option<String>| {
            source.as_deref().is_some_and(|source| {
                is_special_variable(
                    source
                        .split_once('=')
                        .map_or(source, |(_, variable)| variable),
                )
            })
        };
        let any = self
            .dispatch
            .pending_call_arg_sources()
            .is_some_and(|sources| sources.iter().any(special));
        if any {
            self.hand_on_containers(args);
        }
        any
    }

    /// The container of the topic, a dynamic variable or an attribute, which
    /// holds `value`. `None` for a binding that has none.
    // Cost: O(l), l = locals of the frame, plus the type lookups by name.
    fn special_variable_cell(&mut self, name: &str, value: &Value) -> Option<Value> {
        // The site of a topic that has a container passes it as a `VarRef`;
        // the mark under the name can be that of an enclosing loop.
        let writable_topic = name == "_" && value.is_varref();
        if self.current_code == 0 || !writable_topic && self.name_is_readonly_binding(name) {
            return None;
        }
        let slot = Symbol::lookup(name)
            .and_then(|sym| self.dispatch.call_arg_source_slots.get(&sym).copied());
        // SAFETY: `current_code` is the address of the `CompiledCode` of the
        // frame that makes the call, which lives as long as the frame; nothing
        // below returns into it.
        let code = unsafe { &*(self.current_code as *const CompiledCode) };
        // The topic of a `for` or `given` that nothing but its body sees.
        if let Some(at) = slot.map(|slot| slot as usize)
            && let Some(&topic) = code.locals_sym.get(at)
            && (topic == crate::symbol::wk::for_topic()
                || topic == crate::symbol::wk::given_topic())
        {
            let current = self.locals.get(at)?;
            if current.is_container_ref() {
                return Some(current.clone());
            }
            // A `given` keeps the container of its variable there, if any.
            if topic == crate::symbol::wk::given_topic()
                || current.is_proxy_value()
                || current.is_varref()
                || current.is_hash_entry_ref_value()
            {
                return None;
            }
            // The loop reads the slot back after its body.
            let cell = current.clone().into_container_ref();
            self.locals[at] = cell.clone();
            return Some(cell);
        }
        let cell = self.captured_var_cell(code, name, value.unwrap_varref().clone(), slot);
        cell.is_container_ref().then_some(cell)
    }

    /// The arguments of a hyper method call, which `sources` names: the
    /// containers of its variables when the call `takes_containers`.
    // Cost: O(1) for a call that takes none; else as
    // [`Self::hand_on_containers`].
    pub(super) fn hyper_call_args(
        &mut self,
        mut args: Vec<Value>,
        sources: Option<Vec<Option<String>>>,
        takes_containers: bool,
    ) -> Vec<Value> {
        if takes_containers && sources.is_some() {
            self.dispatch.set_pending_call_arg_sources(sources);
            self.hand_on_containers(&mut args);
            self.dispatch.set_pending_call_arg_sources(None);
        }
        self.dispatch.call_arg_source_slots.clear();
        args
    }

    /// Whether some method `name` of the program binds an argument to the
    /// caller's container.
    // Cost: O(1), one probe.
    pub(crate) fn method_name_takes_containers(&self, name: Symbol) -> bool {
        self.types
            .registry()
            .container_binding_method_names
            .contains(&name)
    }
}

/// Whether `name` is the topic, a dynamic variable or an attribute.
// Cost: O(1).
fn is_special_variable(name: &str) -> bool {
    name == "_" || name.len() > 1 && name.starts_with(['*', '!'])
}
