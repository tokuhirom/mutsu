//! Whether a statically-typed call site's binding failure is one rakudo's
//! optimizer would have refuted at compile time.
//!
//! A call whose argument types are all known at compile time
//! (`OpCode::CallFunc::static_arg_types`) is reported as the compile-time
//! `X::TypeCheck::Argument` ("Calling f(Str) will never work ..."). Rakudo only
//! does that when no argument could bind: a type-object argument that is a
//! *supertype* of its parameter's type (`sub f(Int $x) {}; f(Cool)`, or `Mu`
//! for any parameter) might still name a value that binds, so the optimizer
//! leaves the call to the run-time binder (#10944).

use super::*;

impl Interpreter {
    /// [`crate::runtime::calls::enhance_binding_error`] for a binding failure of the call at
    /// `site` (ADR-21711 E1).
    pub(crate) fn enhance_binding_error_at_site(
        &mut self,
        err: RuntimeError,
        site: &crate::runtime::call_site::CallSite,
        package: Symbol,
        func_name: &str,
        param_defs: &[crate::ast::ParamDef],
        args: &[Value],
    ) -> RuntimeError {
        let err = self.name_refusing_routine(err, func_name, param_defs);
        let site = &site.static_args;
        let static_site = site.is_static && !self.static_args_may_bind(param_defs, args, site);
        let mut err = crate::runtime::calls::enhance_binding_error(err, func_name, param_defs, args, static_site);
        // A run-time binding failure happens inside the callee: Rakudo's
        // backtrace starts `in sub f at <file> line <declaration line>`. The
        // callee's routine frame is not pushed until its parameters bound, so
        // capture the backtrace with that frame on the stack now. Only the
        // compile-time refutation ("Calling f(Str) will never work") is
        // reported at the call site; a static site's `where` constraint or
        // missing required named argument is a run-time check like any other.
        if !func_name.is_empty() && !is_compile_time_refutation(&err) {
            self.attach_callee_frame_backtrace(&mut err, package, func_name);
        }
        err
    }

    /// `err`, naming the routine `name` (empty: an anonymous one) as the one
    /// that refused a type object or an instance for one of its parameters
    /// `param_defs`.
    ///
    /// The binder takes the name from the routine context, which a call of a
    /// sub or a block enters after its bind only. So the error has no name yet
    /// or the caller's, unless a call in a parameter's default raised it.
    // Cost: O(1) for any other error; else O(p), p = parameters.
    fn name_refusing_routine(
        &self,
        mut err: RuntimeError,
        name: &str,
        param_defs: &[crate::ast::ParamDef],
    ) -> RuntimeError {
        let name = if name.is_empty() { "<anon>" } else { name };
        let refused = err.exception.as_ref().and_then(|ex| {
            let ValueView::Instance {
                class_name,
                attributes,
                ..
            } = ex.as_ref().view()
            else {
                return None;
            };
            if class_name.as_str() != "X::Parameter::InvalidConcreteness" {
                return None;
            }
            let attributes = attributes.as_map();
            let text = |key: &str| {
                attributes
                    .get(key)
                    .map(Value::to_string_value)
                    .unwrap_or_default()
            };
            let is = |key: &str| {
                attributes
                    .get(key)
                    .is_some_and(|v| matches!(v.view(), ValueView::Bool(true)))
            };
            let routine = text("routine");
            let of_caller = || {
                self.dispatch
                    .samewith_context_stack
                    .last()
                    .is_some_and(|ctx| *ctx.name == *routine)
            };
            let param = text("param");
            let refusing = param_defs
                .iter()
                .find(|pd| crate::runtime::types::param_display_name(pd) == param);
            let named_wrongly = routine != name
                && !is("param-is-invocant")
                && (routine.is_empty()
                    || (of_caller() && refusing.is_some()));
            named_wrongly.then(|| {
                RuntimeError::parameter_invalid_concreteness(
                    &text("expected"),
                    &text("got"),
                    name,
                    &refusing.map_or(param, crate::runtime::types::named_param),
                    is("should-be-concrete"),
                    false,
                )
            })
        });
        match refused {
            Some(mut named) => {
                named.set_hint(err.take_hint());
                named
            }
            None => err,
        }
    }

    /// Attach to `err` the backtrace it would carry had it been raised inside
    /// the routine `package::name`, at its declaration line.
    // Cost: O(r), r = the routine's registry candidates (the location lookup).
    fn attach_callee_frame_backtrace(
        &mut self,
        err: &mut RuntimeError,
        package: Symbol,
        name: &str,
    ) {
        let (line, file) = self.routine_decl_location(package.as_str(), name);
        self.push_routine_with_location(
            package,
            Symbol::intern(name),
            self.current_source_line(),
            self.executing_source_file_sym(),
            file.as_deref().map(Symbol::intern),
        );
        let saved_line = self.cur_source_line;
        if let Some(line) = line {
            self.cur_source_line = line as _;
        }
        self.attach_binder_backtrace(err);
        self.cur_source_line = saved_line;
        self.pop_routine();
    }


    /// Capture the current stack as the binder error `err`'s backtrace. An
    /// arity error carries no exception object yet; it gets the one `$!`
    /// would be, because the object built where the error is caught reads the
    /// stack there (#23843).
    // Cost: O(n), n = chars of the message; the backtrace renders when read.
    fn attach_binder_backtrace(&self, err: &mut RuntimeError) {
        if err.exception.is_none() {
            err.exception = Some(Box::new(err.exception_value()));
        }
        self.attach_lazy_backtrace_to_error(err, &[]);
    }

    /// `err`, which binding the parameters of the closure `data` ended in:
    /// one of a routine is reported inside it, as a by-name call's is, an
    /// anonymous one included (`in sub  at ...`).
    // Cost: O(1) amortized; the backtrace renders only when read.
    #[cold]
    pub(crate) fn binder_error_in_closure(
        &mut self,
        mut err: RuntimeError,
        data: &crate::value::SubData,
        cc: &crate::opcode::CompiledCode,
    ) -> RuntimeError {
        err = self.name_refusing_routine(err, data.name.as_str(), &data.param_defs);
        if !cc.is_routine || err.has_backtrace() {
            return err;
        }
        if !data.name.as_str().is_empty() {
            self.attach_callee_frame_backtrace(&mut err, data.package, data.name.as_str());
            return err;
        }
        self.push_routine_with_visibility(
            data.package,
            crate::vm::frame_name(data.name),
            self.current_source_line(),
            self.executing_source_file_sym(),
            data.source_file,
            cc.is_hidden_from_backtrace,
            cc as *const crate::opcode::CompiledCode as usize,
            false,
        );
        if let Some(kind) = data.env.get("__mutsu_callable_type") {
            self.show_top_routine_as_declared(kind);
        }
        let saved_line = self.cur_source_line;
        if let Some(line) = cc.source_line {
            self.cur_source_line = line as _;
        }
        self.attach_binder_backtrace(&mut err);
        self.cur_source_line = saved_line;
        self.pop_routine();
        err
    }

    /// `err`, which a call of `method_def` ended in, as rakudo reports it: an
    /// error the body raised carries its backtrace already; one without is
    /// the binder's, raised before the method's frame was pushed, and is
    /// reported inside the method (`in method m`). Every lane that binds a
    /// method's parameters ends in this (#23843).
    // Cost: O(1) amortized; the backtrace renders only when read.
    #[cold]
    pub(crate) fn binder_error_in_method(
        &mut self,
        mut err: RuntimeError,
        owner: Symbol,
        name: Symbol,
        method_def: &crate::runtime::MethodDef,
        cc: &crate::opcode::CompiledCode,
    ) -> RuntimeError {
        if !err.has_backtrace() && err.control.is_none() && !err.is_leave {
            self.attach_method_frame_backtrace(&mut err, owner, name, method_def, cc);
        }
        err
    }

    /// [`Self::attach_callee_frame_backtrace`] for a method: `err` gets the
    /// backtrace it would carry had it been raised inside `method_def`, at
    /// its declaration line, or at its last statement for a failed check of the
    /// value it returned.
    // Cost: O(1) amortized; the backtrace renders only when read.
    fn attach_method_frame_backtrace(
        &mut self,
        err: &mut RuntimeError,
        owner: Symbol,
        name: Symbol,
        method_def: &crate::runtime::MethodDef,
        cc: &crate::opcode::CompiledCode,
    ) {
        self.push_method_routine_with_location(
            owner,
            method_def.lexical_package,
            name,
            self.current_source_line(),
            self.executing_source_file_sym(),
            method_def.source_file_sym(),
            method_def.is_submethod,
            method_def.is_hidden_from_backtrace,
            crate::value::next_instance_id(),
            crate::runtime::routine_stack::FrameFixtures {
                invocant: None,
                class: None,
                role: None,
            },
            false,
        );
        let saved_line = self.cur_source_line;
        let line = if crate::vm::is_own_failed_check(err) {
            crate::vm::last_line(cc)
        } else {
            cc.source_line
        };
        if let Some(line) = line {
            self.cur_source_line = line as _;
        }
        self.attach_binder_backtrace(err);
        self.cur_source_line = saved_line;
        self.pop_routine();
    }

    /// Whether some positional type-object argument is a strict supertype of
    /// its parameter's nominal type, so the call cannot be refuted statically.
    /// An untyped parameter's nominal type is `Any` (`Mu` for a block's).
    // Cost: O(p * t), p = positional parameters, t = one type-object match.
    fn static_args_may_bind(
        &mut self,
        param_defs: &[crate::ast::ParamDef],
        args: &[Value],
        site: &StaticCallSite,
    ) -> bool {
        // A typed variable argument carries its DECLARED type, the static type
        // rakudo's optimizer judged (`my Cool $s = "a"; f($s)`, #19071).
        let declared = site.var_type_names();
        let positional_args = args
            .iter()
            .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)));
        let positional_params = param_defs
            .iter()
            .filter(|pd| !pd.named && !pd.is_invocant)
            .take_while(|pd| !pd.slurpy && !pd.double_slurpy);
        for (i, (pd, arg)) in positional_params.zip(positional_args).enumerate() {
            let declared_type = declared.get(i).and_then(Option::as_deref);
            let arg_type = match arg.unwrap_varref().deref_container().view() {
                ValueView::Package(arg_type) => arg_type,
                _ => match declared_type {
                    Some(t) => crate::symbol::Symbol::intern(t),
                    None => continue,
                },
            };
            // A variable typed by a subset is judged when the call runs.
            if self.types.registry().subsets.contains_key(arg_type.as_str()) {
                return true;
            }
            let param_type = match pd.type_constraint.as_deref() {
                Some(t) => t,
                None if pd.block_param => "Mu",
                None => "Any",
            };
            if param_type.contains([':', '[', '(']) || arg_type.as_str() == param_type {
                continue;
            }
            let param_type_object = Value::package(crate::symbol::Symbol::intern(param_type));
            if self.type_matches_value(arg_type.as_str(), &param_type_object) {
                return true;
            }
        }
        false
    }
}

/// Whether `err` is the compile-time `X::TypeCheck::Argument` a statically
/// refuted call raises.
// Cost: O(1).
fn is_compile_time_refutation(err: &RuntimeError) -> bool {
    err.exception.as_ref().is_some_and(|ex| {
        matches!(ex.view(), ValueView::Instance { class_name, .. }
            if class_name.as_str() == "X::TypeCheck::Argument")
    })
}
