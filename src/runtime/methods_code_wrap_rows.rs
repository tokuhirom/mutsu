//! `Routine.wrap` and `Routine.unwrap`, the bodies of their rows (ADR-11276
//! §9.166): one per code-object kind, a `&name` handle and a `Sub`.

use super::methods_sub::{method_wrap_handle_attrs, routine_unwrap_error};
use super::*;
use super::CodeOp;

impl Interpreter {
    /// The wrapper of `.wrap(&wrapper)`: its one positional argument.
    // Cost: O(a), a = arguments.
    fn wrapper_argument(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        use crate::runtime::types::arity_message::{too_few_positionals, too_many_positionals};
        let mut positional = args
            .iter()
            .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)));
        let Some(wrapper) = positional.next() else {
            return Err(RuntimeError::new(too_few_positionals(2, Some(2), 1)));
        };
        let more = positional.count();
        if more > 0 {
            return Err(RuntimeError::new(too_many_positionals(2, 2, 2 + more)));
        }
        if !self.type_matches_value("Callable", wrapper) {
            return Err(self.typecheck_binding_parameter_failure("&wrapper", "Callable", wrapper));
        }
        Ok(wrapper.clone())
    }

    /// `wrap`/`unwrap` of a `&name` handle: a method regex's own chain, or a
    /// forwarding `Sub` that re-enters named dispatch.
    // Cost: as `sub_wrap` for a forwarding `Sub`; O(w) for a method regex,
    // w = wrappers in its chain.
    pub(crate) fn routine_handle_wrap(
        &mut self,
        target: &Value,
        name: &str,
        package: &str,
        op: CodeOp,
        args: Vec<Value>,
        is_regex: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        let _ = (target, name, package, &args, is_regex);
        // A token clone that closed over its scope keeps a chain of its own
        // (`token_wrap_package`).
        let token_package = is_regex.then(|| crate::runtime::regex::regex_token_method::token_wrap_package(target, package));
        let package = token_package.as_deref().unwrap_or(package);
        if matches!(op, CodeOp::Wrap | CodeOp::Unwrap | CodeOp::IsWrapped) {
            if is_regex && op == CodeOp::IsWrapped {
                let wrapped = self
                    .types.registry()
                    .method_wrap_chain(package, name, 0)
                    .is_some_and(|chain| {
                        chain
                            .iter()
                            .any(|(handle, _)| *handle != super::code_do_attr::DO_BODY_HANDLE)
                    });
                return Some(Ok(Value::truth(wrapped)));
            }
            if is_regex {
                let (name, package) = (name.to_string(), package.to_string());
                if op == CodeOp::Wrap {
                    let wrapper = match self.wrapper_argument(&args) {
                        Ok(wrapper) => wrapper,
                        Err(error) => return Some(Err(error)),
                    };
                    let handle_id = crate::runtime::dispatch_state::next_wrap_handle_id();
                    self.types.registry_mut()
                        .push_method_wrap(None, &package, &name, 0, handle_id, wrapper);
                    let attrs = method_wrap_handle_attrs(&package, &name, 0, handle_id, target);
                    return Some(Ok(Value::make_instance(
                        crate::sym!("Routine::WrapHandle"),
                        attrs,
                    )));
                }
                if args.is_empty() {
                    return Some(
                        match self.types.registry_mut().pop_method_wrap(None, &package, &name, 0) {
                            Some(_) => Ok(Value::TRUE),
                            None => Err(routine_unwrap_error("Cannot unwrap routine: invalid wrap handle")),
                        },
                    );
                }
                let Some(handle_id) = self.extract_wrap_handle_id(&args[0]) else {
                    return Some(Err(routine_unwrap_error(
                        "Cannot unwrap routine: invalid wrap handle",
                    )));
                };
                return Some(
                    if self
                        .types.registry_mut()
                        .remove_method_wrap(None, &package, &name, 0, handle_id)
                    {
                        Ok(Value::TRUE)
                    } else {
                        Err(routine_unwrap_error(
                            "Cannot unwrap routine: handle is not active",
                        ))
                    },
                );
            }
            // Routine is a name-only handle, but wraps are stored against a
            // concrete Sub identity.  Use a forwarding Sub which re-enters
            // named dispatch, so a wrapper installed through `&dir` also
            // affects a later `dir(...)` call.
            let dispatch_name =
                if crate::qualified::is_global_package(crate::qualified::known_symbol(package)) {
                    name.to_string()
                } else {
                    crate::qualified::qualified_text(package, name)
                        .as_str()
                        .to_string()
                };
            let forwarding = self.routine_dispatch_sub(package, name, &dispatch_name, Vec::new());
            let data = match forwarding.view() {
                ValueView::Sub(data) => data.clone(),
                _ => unreachable!("routine forwarding value must be a Sub"),
            };
            return self.sub_wrap(&forwarding, &data, op, args);
        }
        None
    }

    /// `wrap`/`unwrap`/`is-wrapped` of a `Sub`: its chain (keyed by name once wrapped), or
    /// a method candidate's chain in the registry.
    // Cost: O(w), w = wrappers in the chain.
    pub(crate) fn sub_wrap(
        &mut self,
        target: &Value,
        data: &crate::value::SubData,
        op: CodeOp,
        args: Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        let _ = (target, data, &args);
        if op == CodeOp::IsWrapped {
            let wrapped = if let Some(ValueView::Str(cls)) =
                data.env.get("__mutsu_lookup_class").map(Value::view)
                && let Some(ValueView::Str(meth)) =
                    data.env.get("__mutsu_lookup_method").map(Value::view)
                && let Some(idx) = crate::runtime::dispatcher_wrap::method_sub_wrap_slot(data)
            {
                self.types.registry()
                    .method_object_wrap_chain(Some(&data.routine_cell), &cls, &meth, idx)
                    .is_some_and(|chain| !chain.is_empty())
            } else {
                self.has_wrap_chain(data)
            };
            return Some(Ok(Value::truth(wrapped)));
        }
        if op == CodeOp::Wrap {
            // .wrap(&wrapper) — add a wrapper to this sub's wrap chain
            let wrapper = match self.wrapper_argument(&args) {
                Ok(wrapper) => wrapper,
                Err(error) => return Some(Err(error)),
            };
            let handle_id = crate::runtime::dispatch_state::next_wrap_handle_id();
            // Method candidate wrap: if this Sub came from ^lookup().candidates[N],
            // the chain lives on the method's cell (ADR-21055).
            if let Some(ValueView::Str(cls)) = data.env.get("__mutsu_lookup_class").map(Value::view)
                && let Some(ValueView::Str(meth)) =
                    data.env.get("__mutsu_lookup_method").map(Value::view)
                && let Some(idx) = crate::runtime::dispatcher_wrap::method_sub_wrap_slot(data)
            {
                let (cls, meth) = (cls.to_string(), meth.to_string());
                self.dispatch.note_wrapped_name(Symbol::intern(&meth));
                self.types.registry_mut()
                    .push_method_wrap(Some(&data.routine_cell), &cls, &meth, idx, handle_id, wrapper);
                let attrs = method_wrap_handle_attrs(&cls, &meth, idx, handle_id, target);
                return Some(Ok(Value::make_instance(
                    crate::sym!("Routine::WrapHandle"),
                    attrs,
                )));
            }
            // The chain lives on the routine `.wrap` is called on (ADR-20889
            // W1): every value of it shares the cell.
            self.edit_wrap_chain(target, data, |chain| chain.push((handle_id, wrapper)));
            if self.control.in_begin_time() || data.routine_cell.is_ahead() {
                self.dispatch
                    .write_wraps(|wraps| wraps.static_handles.insert(handle_id));
            }
            // Return a WrapHandle instance
            let mut attrs = std::collections::HashMap::new();
            attrs.insert("handle-id".to_string(), Value::int(handle_id as i64));
            // Store a reference to the wrapped sub for .restore()
            attrs.insert("wrapped-sub".to_string(), target.clone());
            return Some(Ok(Value::make_instance(
                crate::sym!("Routine::WrapHandle"),
                attrs,
            )));
        }
        if op == CodeOp::Unwrap {
            // Method candidate unwrap: mirrors the `.wrap()` branch above —
            // if this Sub came from `^lookup(...).candidates[N]`, remove from
            // the method's chain (ADR-21055) instead of the sub-level
            // `wrap_chains` (ADR-0019 E10; previously this branch was never
            // reached for a candidate Sub, so `.unwrap()` fell through to the
            // sub-level logic below, found nothing under `data.id`, and
            // always errored "not wrapped").
            if let Some(ValueView::Str(cls)) = data.env.get("__mutsu_lookup_class").map(Value::view)
                && let Some(ValueView::Str(meth)) =
                    data.env.get("__mutsu_lookup_method").map(Value::view)
                && let Some(idx) = crate::runtime::dispatcher_wrap::method_sub_wrap_slot(data)
            {
                let (cls, meth) = (cls.to_string(), meth.to_string());
                if args.is_empty() {
                    return Some(
                        match self.types.registry_mut().pop_method_wrap(Some(&data.routine_cell), &cls, &meth, idx) {
                            Some(_) => Ok(Value::TRUE),
                            None => Err(routine_unwrap_error("Cannot unwrap routine: invalid wrap handle")),
                        },
                    );
                }
                let Some(handle_id) = self.extract_wrap_handle_id(&args[0]) else {
                    return Some(Err(routine_unwrap_error(
                        "Cannot unwrap routine: invalid wrap handle",
                    )));
                };
                return Some(
                    if self
                        .types.registry_mut()
                        .remove_method_wrap(Some(&data.routine_cell), &cls, &meth, idx, handle_id)
                    {
                        Ok(Value::TRUE)
                    } else {
                        Err(routine_unwrap_error(
                            "Cannot unwrap routine: invalid wrap handle",
                        ))
                    },
                );
            }
            if !self.has_wrap_chain(data) {
                return Some(Err(routine_unwrap_error(
                    "Cannot unwrap routine: invalid wrap handle",
                )));
            }
            if args.is_empty() {
                // Pop the outermost wrapper.
                self.edit_wrap_chain(target, data, |chain| chain.pop());
                return Some(Ok(Value::TRUE));
            }
            // Extract handle-id from the WrapHandle argument
            let Some(handle_id) = self.extract_wrap_handle_id(&args[0]) else {
                return Some(Err(routine_unwrap_error(
                    "Cannot unwrap routine: invalid wrap handle",
                )));
            };
            let removed = self.edit_wrap_chain(target, data, |chain| {
                let before_len = chain.len();
                chain.retain(|(hid, _)| *hid != handle_id);
                chain.len() != before_len
            });
            if removed {
                return Some(Ok(Value::TRUE));
            }
            return Some(Err(routine_unwrap_error(
                "Cannot unwrap routine: invalid wrap handle",
            )));
        }
        None
    }

}
