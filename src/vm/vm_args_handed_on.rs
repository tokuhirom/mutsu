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
            let bind = self.capture_arg_bind(named, idx, &value, count);
            let handed = match bind {
                Some(
                    MethodContainerBind::Readonly
                    | MethodContainerBind::Relay
                    | MethodContainerBind::Proxy,
                ) => continue,
                Some(_) => self.promote_classified_container_arg(bind, named, idx, value),
                None => {
                    let variable = match source.split_once('=') {
                        Some((_, variable)) if named => variable,
                        _ => source,
                    };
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
