//! Bytecode construction of Method values from declaration prototypes.

use super::*;

impl Interpreter {
    /// The declaration the method literal at `site` is the value of. A role's
    /// body runs in the package of the class it is composed into, while the
    /// role owns the declaration; a method's body may run in its caller's
    /// package.
    // Cost: O(1) expected; prototype metadata is looked up by exact site and
    // owner. O(b) in a method's body, b = the blocks around the literal.
    fn method_value_prototype(
        &self,
        site: Option<Symbol>,
    ) -> Result<Option<std::sync::Arc<crate::value::RoutinePrototype>>, RuntimeError> {
        let Some(site) = site else { return Ok(None) };
        let package = self.current_package_sym();
        let registry = self.types.registry();
        let declared_in = |owner: Symbol| {
            registry
                .method_value_prototypes
                .get(&owner)
                .and_then(|prototypes| prototypes.get(&site))
                .cloned()
        };
        declared_in(package)
            .or_else(|| {
                self.composing_role_body(package.as_str())
                    .and_then(declared_in)
            })
            .or_else(|| declared_in(self.lexical_closure_package_sym()))
            .map(Some)
            .ok_or_else(|| {
                RuntimeError::new("Method initializer has no registered declaration prototype")
            })
    }

    /// `OpCode::MakeAnonSubParams`: a routine literal with a signature
    /// (`sub ($x) {...}`, `anon sub NAME`, a method literal, a WhateverCode),
    /// then its custom `is` traits. See [`Interpreter::build_closure`].
    // Cost: O(f * d + n + l + m + w), f = captures, d = env depth,
    // n = narrow env entries, l = system layers, m = prototype metadata,
    // w = wrappers copied from the declaration.
    pub(super) fn exec_make_anon_sub_params_op(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        cc_idx: Option<u32>,
        is_whatever_code: bool,
        prototype: Option<Symbol>,
        declarator: crate::ast::RoutineDeclarator,
    ) -> Result<(), RuntimeError> {
        let stmt = &code.stmt_pool[idx as usize];
        if let Stmt::SubDecl {
            name,
            custom_traits,
            param_defs,
            return_type,
            is_rw,
            is_raw,
            scope,
            multi,
            ..
        } = stmt
        {
            // What a trait handler reads as `$*SCOPE` / `$*MULTINESS` (#20471).
            let trait_dynamics = crate::runtime::RoutineTraitDynamics::new(
                scope.written(),
                if *multi { "multi" } else { "" },
            )
            .bindings();
            self.check_param_custom_traits(param_defs)?;
            self.resolve_closure_parameterizations(param_defs);
            self.capture_topic_element_in_closure(code, cc_idx, param_defs);
            let signature = code.closure_signature(idx as usize);
            // A `method`/`submethod` literal compiles down this same routine
            // path; its declarator is what makes the closure answer
            // `Method`/`Submethod` rather than the `Sub` every other routine
            // literal is. It wins over `WhateverCode`.
            let callable_type = declarator
                .callable_type()
                .or(is_whatever_code.then_some("WhateverCode"));
            let is_pointy =
                cc_idx.is_some_and(|i| code.closure_compiled_codes[i as usize].is_pointy_block);
            let declared = self.method_value_prototype(prototype)?;
            let spec = crate::vm::vm_closure_build::ClosureSpec {
                routine_cell: declared.as_ref().map(|prototype| prototype.cell.forked()),
                // Anonymous closures pool a SubDecl with an empty name; a
                // named `anon sub NAME` decl carries its name through here.
                name: *name,
                empty_sig: signature.params.is_empty() && signature.param_defs.is_empty(),
                signature,
                is_rw: *is_rw,
                is_raw: *is_raw,
                // A pointy block (`-> $x {...}`) is a `Block`, not a `Sub`.
                // Named anonymous subs (`sub {...}`) stay `Sub`. (`WhateverCode`
                // already overrides via callable_type.)
                is_bare_block: is_pointy,
                return_type: return_type.as_deref(),
                callable_type,
                // A pointy block or WhateverCode shares its lexical scope's
                // `$/`; a `sub`/`method` literal has its own.
                capture_match_var: is_pointy || is_whatever_code,
                freeze_readonly_captures: true,
            };
            let mut val = self.build_closure(code, idx, cc_idx, spec);
            if let Some(prototype) = declared {
                let wrappers = prototype.wrappers().ok_or_else(|| {
                    RuntimeError::new("Method prototype accessed before registration completed")
                })?;
                if !wrappers.is_empty()
                    && let ValueView::Sub(data) = val.view()
                {
                    let wrappers = wrappers.to_vec();
                    self.edit_wrap_chain(&val, &data, |chain| *chain = wrappers);
                }
            }
            // The value of a `multi` term is that candidate (see
            // `MULTI_CANDIDATE_VALUE_MARKER`): mark it the way `.candidates`
            // marks the candidates it hands out.
            if custom_traits
                .iter()
                .any(|(t, _)| t == crate::ast::MULTI_CANDIDATE_VALUE_MARKER)
                && let ValueView::Sub(gc) = val.view()
            {
                // SAFETY: the closure was built just above and is not yet
                // shared; no borrow into its `SubData` is live.
                unsafe {
                    crate::value::gc_contents_mut(&gc)
                        .env
                        .insert("__mutsu_is_multi_candidate".to_string(), Value::TRUE);
                }
            }
            // `sub ($a, $b) is equiv(&infix:<~>) { }` answers its `.prec`
            // from the closure's own routine cell (#21405).
            if let Some(prec) = crate::op_prec::declared_in(custom_traits)
                && let ValueView::Sub(data) = val.view()
            {
                data.routine_cell.note_op_prec(prec);
            }
            if let ValueView::Sub(data) = val.view() {
                let deprecated = custom_traits.iter().find_map(|(t, arg)| {
                    if t == "DEPRECATED" {
                        arg.is_none().then(String::new)
                    } else {
                        t.strip_prefix("DEPRECATED:").map(str::to_string)
                    }
                });
                let hidden = data
                    .compiled_code
                    .as_ref()
                    .is_some_and(|code| code.is_hidden_from_backtrace);
                data.routine_cell.note_declared_traits(
                    custom_traits.iter().map(|(t, _)| t.as_str()),
                    hidden,
                    deprecated.as_ref(),
                );
            }
            // Anonymous routine literals carry their custom `is` traits in the
            // pooled declaration just like named subs do. Apply them after the
            // closure value exists so traits such as `Sub::Memoized` can wrap
            // this exact value. Parser markers (and built-in declaration-only
            // traits) never reach user `trait_mod:<is>` dispatch.
            // Asked only once a trait survives the filter below: most routine
            // literals carry none, and the handler probe walks the proto,
            // multi, function and imported-dispatcher tables (~1.3-2.2k
            // instructions per closure built).
            let mut has_trait_mod = None;
            for (trait_name, trait_arg) in custom_traits.iter().filter(|(t, _)| {
                !t.starts_with("__")
                    && t != "default"
                    && !t.starts_with("DEPRECATED")
                    && *t != "hidden-from-USAGE"
                    // `is cached` is a built-in routine trait, handled by the
                    // compiled closure path rather than trait_mod:<is>.
                    && *t != "cached"
                    && !matches!(t.as_str(), "native" | "symbol" | "nativeconv" | "encoded")
            }) {
                let does = crate::ast::routine_trait::does_type(trait_name).is_some();
                let has_trait_mod = does
                    || *has_trait_mod
                        .get_or_insert_with(|| self.has_trait_mod_handler("trait_mod:<is>"));
                if !has_trait_mod {
                    if !crate::runtime::unknown_traits::is_user_routine_trait(trait_name) {
                        continue;
                    }
                    if self
                        .env()
                        .get("__mutsu_in_eval")
                        .is_some_and(|v| v.truthy())
                    {
                        return Err(crate::runtime::unknown_traits::unknown_trait_error(
                            "is", trait_name, "sub",
                        ));
                    }
                    continue;
                }
                let trait_arg_val = match trait_arg {
                    Some(arg) => Some(self.vm_eval_block_value(&[Stmt::Expr(arg.clone())])?),
                    None => None,
                };
                if crate::ast::routine_trait::does_type(trait_name).is_some() {
                    let role = trait_arg_val.unwrap_or(Value::NIL);
                    self.apply_routine_does_trait(val.clone(), role, &trait_dynamics)?;
                    continue;
                }
                let type_obj = self.resolve_type_object(trait_name);
                let mut args = vec![val.clone()];
                if let Some(type_val) = type_obj {
                    args.push(type_val);
                    if let Some(arg_val) = trait_arg_val {
                        args.push(arg_val);
                    }
                } else {
                    args.push(Value::pair(
                        trait_name.clone(),
                        trait_arg_val.unwrap_or(Value::TRUE),
                    ));
                }
                let saved_writeback_key = self.types.trait_capture.key.take();
                let call_result = self.with_trait_dynamics(&trait_dynamics, |vm| {
                    match vm.try_imported_trait_mod("trait_mod:<is>", &args) {
                        Some(result) => result,
                        None => vm.vm_call_function("trait_mod:<is>", args),
                    }
                });
                self.types.trait_capture.key = saved_writeback_key;
                let mixin_writeback = self.types.trait_capture.value.take();
                match call_result {
                    Ok(result) if matches!(result.view(), ValueView::Mixin(..)) => val = result,
                    Ok(_) => {
                        if let Some(mixin_val) = mixin_writeback {
                            val = mixin_val;
                        }
                    }
                    Err(e) if Self::is_trait_mod_no_candidate(&e) => {
                        if crate::runtime::unknown_traits::is_user_routine_trait(trait_name)
                            && self
                                .env()
                                .get("__mutsu_in_eval")
                                .is_some_and(|v| v.truthy())
                        {
                            return Err(crate::runtime::unknown_traits::unknown_trait_error(
                                "is", trait_name, "sub",
                            ));
                        }
                    }
                    Err(e) => return Err(e),
                }
            }
            self.stack.push(val);
            Ok(())
        } else {
            Err(RuntimeError::new("MakeAnonSubParams expects SubDecl"))
        }
    }
}
