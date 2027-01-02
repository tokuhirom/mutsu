//! A method object's (`.^lookup`, `.^find_method`, `.^methods`) `wrap`,
//! `unwrap`, `assuming`, `cando` and `set_name`: the method-object bodies of
//! the `Routine`/`Code` rows (ADR-11276 §9.167). The rows of a `&name` handle and
//! a `Sub` are in `methods_code_*rows.rs`.

use super::*;
use super::CodeOp;

impl Interpreter {
    /// A precedence query or `is-implementation-detail` of a method object,
    /// `None` for one of `Operator`'s own, which a method does not have.
    // Cost: as `method_object_cell` and `routine_prec`.
    fn method_object_prec(&mut self, target: &Value, query: super::PrecQuery) -> Option<Value> {
        use super::PrecQuery;
        match query {
            PrecQuery::Category | PrecQuery::Properties => return None,
            PrecQuery::Iffy => return Some(Value::FALSE),
            _ => {}
        }
        let name = match target.view() {
            ValueView::Instance { attributes, .. } => attributes
                .as_map()
                .get(crate::sym!("name"))
                .map(Value::to_string_value)
                .unwrap_or_default(),
            _ => String::new(),
        };
        let cell = self.types.method_object_cell(target).unwrap_or_default();
        Some(self.code_prec(crate::sym!(""), Symbol::intern(&name), Some(&cell), query))
    }

    /// `method` of the method object `target`, or `None` when the object does
    /// not answer it (a `Regex` object's `cando`, a candidate with no wrap
    /// slot).
    // Cost: O(1) to find the body; `assuming` O(a + c), a = assumed arguments,
    // c = a dispatcher's candidates; `cando` O(c * p); `wrap`/`unwrap` O(w),
    // w = wrappers in the method's chain.
    pub(crate) fn method_object_code_row(
        &mut self,
        target: &Value,
        op: CodeOp,
        args: Vec<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        let target = target.clone();
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        if !self.types.is_method_object_class(class_name.as_str()) {
            return None;
        }
        if let CodeOp::Prec(query) = op {
            return self.method_object_prec(&target, query).map(Ok);
        }
        // A `Method`'s `candidates`/`dispatchees` are its dispatcher's own
        // method objects; the row's `current_candidates` gives each the roles
        // a `does` mixed into it since (#19955).
        if op.lists_candidates()
            && args.is_empty()
            && matches!(class_name.as_str(), "Method" | "Submethod")
        {
            let candidates = self.built_in_method_candidates(&target);
            // A built-in `multi` with one candidate (`Mu.Numeric`) lists that
            // candidate, not its proto; a built-in `only` method is its own.
            let is_multi = attributes
                .as_map()
                .get(super::methods_code_render::BUILT_IN_METHOD)
                .is_some_and(Value::truthy);
            if candidates.len() > 1 || is_multi && !candidates.is_empty() {
                return Some(Ok(Value::array(candidates)));
            }
            let (items, _) = attributes.as_map().get(crate::sym!("candidates")).cloned()?.into_array()?;
            return Some(Ok(Value::array(items.to_vec())));
        }
        if op == CodeOp::Assuming
            && matches!(
                class_name.as_str(),
                "Method" | "Submethod" | "Regex"
            )
            && let Some(callable) = attributes.as_map().get(crate::sym!("__mutsu_method_callable"))
            && let Some(result) = self.dispatch_callable_method(callable, op.name(), &args)
        {
            // The primed callable keeps the method's signature (minus what
            // was assumed) for introspection, but runs through this Method
            // object: its `CALL-ME` binds the invocant to the owner's
            // candidate, while binding the callable's anonymous invocant
            // parameter would leave `self` unset.
            return Some(result.map(|primed| match primed.view() {
                ValueView::Sub(data) if !crate::sym_in!(class_name, "Regex") => {
                    let mut carrier = (**data).clone();
                    carrier.body = std::sync::Arc::new(Vec::new());
                    carrier.compiled_code = None;
                    carrier.compiled_routine = None;
                    // The object it calls runs its own wrappers.
                    carrier.routine_cell = Default::default();
                    carrier.env.insert_sym(
                        crate::symbol::wk::assuming_callee_marker(),
                        target.clone(),
                    );
                    Value::sub_value(crate::gc::Gc::new(carrier))
                }
                _ => primed,
            }));
        }
        if op == CodeOp::Cando
            && args.len() == 1
            && matches!(class_name.as_str(), "Method" | "Submethod")
        {
            return Some(self.method_object_cando(&target, &args[0]));
        }
        // A multi Method dispatcher has no single callable payload. Its
        // candidates do, however, so preserve `.assuming`'s bound
        // invocant by reusing the existing captured multi-dispatch call
        // path rather than re-entering named method lookup on every call.
        if op == CodeOp::Assuming
            && matches!(class_name.as_str(), "Method" | "Submethod")
            && attributes
                .as_map()
                .get(crate::sym!("is_dispatcher"))
                .is_some_and(|value| value.truthy())
            && !attributes
                .as_map()
                .contains_key(super::methods_code_render::BUILT_IN_METHOD)
        {
            let candidates = attributes
                .as_map()
                .get(crate::sym!("candidates"))
                .cloned()
                .and_then(Value::into_array)
                .map(|(items, _)| {
                    items
                        .iter()
                        .filter_map(|candidate| {
                            let ValueView::Instance { attributes, .. } = candidate.view()
                            else {
                                return None;
                            };
                            attributes.as_map().get(crate::sym!("__mutsu_method_callable")).cloned()
                        })
                        .collect::<Vec<_>>()
                })
                .unwrap_or_default();
            if candidates.is_empty() {
                return Some(Err(RuntimeError::new(
                    "A multi Method has no callable candidates",
                )));
            }
            let mut env = crate::env::Env::new();
            env.insert(
                "__mutsu_multi_dispatch_candidates".to_string(),
                Value::array(candidates),
            );
            let carrier = Value::make_sub(
                crate::sym!("Method"),
                crate::sym!("assuming"),
                Vec::<String>::new(),
                Vec::<crate::ast::ParamDef>::new(),
                Vec::<crate::ast::Stmt>::new(),
                false,
                env,
            );
            let ValueView::Sub(data) = carrier.view() else {
                unreachable!("method assuming carrier must be a Sub");
            };
            let mut data = (**data).clone();
            // Called through the dispatcher object's own `CALL-ME`, which
            // re-dispatches on the (assumed) invocant.
            data.env
                .insert_sym(crate::symbol::wk::assuming_callee_marker(), target.clone());
            for arg in args {
                if let ValueView::Pair(key, value) = arg.view() {
                    data.assumed_named.insert(key.clone(), value.clone());
                } else {
                    data.assumed_positional.push(arg);
                }
            }
            return Some(Ok(Value::sub_value(crate::gc::Gc::new(data))));
        }
                // `Method.set_name`: the rename belongs to the class's method
                // table entry, so it shows on every later `.^find_method` /
                // `.^methods` read, as `RoutineCell::renamed` does for a sub.
                if op == CodeOp::SetName
                    && let [new_name] = args.as_slice()
                    && let ValueView::Instance {
                        class_name,
                        attributes,
                        ..
                    } = target.view()
                    && self.types.is_method_object_class(class_name.as_str())
                {
                    // The read guard must be gone before `insert` below takes
                    // the write lock.
                    let slot = crate::runtime::code_do_attr::method_instance_slot(&attributes.as_map());
                    let Some((cls, meth, idx)) = slot else {
                        return Some(Err(RuntimeError::new(
                            "Method.set_name: not a method table entry",
                        )));
                    };
                    let new_name = new_name.to_string_value();
                    self.types.registry_mut()
                        .rename_method_candidate(&cls, &meth, idx, &new_name);
                    attributes.insert("name", Value::str(new_name.clone()));
                    return Some(Ok(Value::str(new_name)));
                }

                // `.wrap` on a Method/Submethod object obtained from
                // `.^methods(:local)` or `.^find_method` (an instance carrying
                // its owning class via the `__mutsu_lookup_*` attributes):
                // register a class-keyed wrap chain, mirroring `.wrap` on a
                // `^lookup`/`^find_method` Sub, so the wrapper takes effect
                // for later dispatch of that method. Submethods use the same
                // method-wrap registry; only their public object type differs.
                if op == CodeOp::Wrap
                    && let ValueView::Instance {
                        class_name,
                        attributes,
                        ..
                    } = target.view()
                    && self.types.is_method_object_class(class_name.as_str())
                    && let Some(wrapper) = args.first().cloned()
                {
                    let am = attributes.as_map();
                    if let (Some(ValueView::Str(cls)), Some(ValueView::Str(meth)), Some(idx)) = (
                        am.get("__mutsu_lookup_class").map(Value::view),
                        am.get("__mutsu_lookup_method").map(Value::view),
                        super::dispatcher_wrap::method_object_wrap_slot(&am),
                    ) {
                        let handle_id = crate::runtime::dispatch_state::next_wrap_handle_id();
                        let (cls, meth) = (cls.to_string(), meth.to_string());
                        let own = super::dispatcher_wrap::method_object_cell(&am);
                        self.dispatch.note_wrapped_name(Symbol::intern(&meth));
                        self.types.registry_mut()
                            .push_method_wrap(own.as_ref(), &cls, &meth, idx, handle_id, wrapper);
                        let wh = super::methods_sub::method_wrap_handle_attrs(
                            &cls, &meth, idx, handle_id, &target,
                        );
                        return Some(Ok(Value::make_instance(
                            crate::sym!("Routine::WrapHandle"),
                            wh,
                        )));
                    }
                }
                // `.is-wrapped` on a Method candidate `Instance`: whether the
                // `.wrap` block above registered a wrapper still in place.
                if op == CodeOp::IsWrapped
                    && let ValueView::Instance {
                        class_name,
                        attributes,
                        ..
                    } = target.view()
                    && self.types.is_method_object_class(class_name.as_str())
                {
                    let am = attributes.as_map();
                    let wrapped = match (
                        am.get("__mutsu_lookup_class").map(Value::view),
                        am.get("__mutsu_lookup_method").map(Value::view),
                        super::dispatcher_wrap::method_object_wrap_slot(&am),
                    ) {
                        (Some(ValueView::Str(cls)), Some(ValueView::Str(meth)), Some(idx)) => self
                            .types.registry()
                            .method_object_wrap_chain(
                                super::dispatcher_wrap::method_object_cell(&am).as_ref(),
                                &cls,
                                &meth,
                                idx,
                            )
                            .is_some_and(|chain| !chain.is_empty()),
                        _ => false,
                    };
                    return Some(Ok(Value::truth(wrapped)));
                }
                // `.unwrap` on a Method candidate `Instance`, mirroring the
                // `.wrap` block above and `dispatch_sub_method`'s equivalent
                // for the older Sub-shaped candidate (ADR-0019 E10; the same
                // method chain `.wrap` just extended, ADR-21055).
                if op == CodeOp::Unwrap
                    && let ValueView::Instance {
                        class_name,
                        attributes,
                        ..
                    } = target.view()
                    && self.types.is_method_object_class(class_name.as_str())
                    && let am = attributes.as_map()
                    && let (Some(ValueView::Str(cls)), Some(ValueView::Str(meth)), Some(idx)) = (
                        am.get("__mutsu_lookup_class").map(Value::view),
                        am.get("__mutsu_lookup_method").map(Value::view),
                        super::dispatcher_wrap::method_object_wrap_slot(&am),
                    )
                {
                    let (cls, meth) = (cls.to_string(), meth.to_string());
                    let own = super::dispatcher_wrap::method_object_cell(&am);
                    if args.is_empty() {
                        return Some(match self.types.registry_mut().pop_method_wrap(own.as_ref(), &cls, &meth, idx) {
                            Some(_) => Ok(Value::TRUE),
                            None => Err(super::methods_sub::routine_unwrap_error(
                                "Cannot unwrap routine: invalid wrap handle",
                            )),
                        });
                    }
                    let Some(handle_id) = self.extract_wrap_handle_id(&args[0]) else {
                        return Some(Err(super::methods_sub::routine_unwrap_error(
                            "Cannot unwrap routine: invalid wrap handle",
                        )));
                    };
                    return Some(if self
                        .types.registry_mut()
                        .remove_method_wrap(own.as_ref(), &cls, &meth, idx, handle_id)
                    {
                        Ok(Value::TRUE)
                    } else {
                        Err(super::methods_sub::routine_unwrap_error(
                            "Cannot unwrap routine: invalid wrap handle",
                        ))
                    });
                }
        None
    }
}
