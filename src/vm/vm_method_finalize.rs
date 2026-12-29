//! Closing out a method call: which signals are the method's own result, and
//! the return-type check that applies to that result.

use super::*;

/// A resolved return type: freshly resolved, or shared with a routine's
/// cache (ADR-21102 §2.2), so neither path copies the spelling.
/// A routine's resolved return spec, the instance memo's type key for it
/// and its definiteness (see `Interpreter::resolve_routine_return_spec`).
pub(crate) type RoutineReturnSpec = (
    ResolvedReturnSpec,
    Option<Option<(Symbol, bool)>>,
    Option<bool>,
);

pub(crate) enum ResolvedReturnSpec {
    Owned(String),
    Shared(std::sync::Arc<str>),
}

impl std::ops::Deref for ResolvedReturnSpec {
    type Target = str;
    fn deref(&self) -> &str {
        match self {
            Self::Owned(s) => s,
            Self::Shared(s) => s,
        }
    }
}

impl Interpreter {
    /// A method body's result: its explicit `return` value, else the value it
    /// ended in. When the method's return type is to be checked
    /// (`has_return_check`), a Proxy the body ended in is FETCHed once here,
    /// so the check and the caller read the same value (#20782); an rw-capable
    /// method keeps it.
    // Cost: O(1); O(b) only for a Proxy result under a return check, b = the
    // method body (the `return-rw` scan of `method_is_rw_capable`).
    pub(super) fn method_body_result(
        &mut self,
        result: Result<(), RuntimeError>,
        explicit_return: Option<Value>,
        explicit_origin: crate::value::ReturnOrigin,
        ret_val: Value,
        method_def: &crate::runtime::MethodDef,
        has_return_check: bool,
    ) -> Result<Value, RuntimeError> {
        result?;
        // `method m($p --> int) { $p }` answers the unboxed value of `$p`.
        let drops_container = method_def
            .return_type
            .as_deref()
            .is_some_and(crate::runtime::box_native::is_native_return_type)
            && !method_returns_unfetched_proxy(method_def);
        let held = |value: Value| {
            if drops_container && value.is_container_ref() {
                value.deref_container()
            } else {
                value
            }
        };
        let (explicit_return, ret_val) = (explicit_return.map(held), held(ret_val));
        // A plain method decontainerizes its result as a plain `sub` does: a
        // Proxy it hands back is FETCHed here, on every method path, so a
        // caller (and a sunk call) never sees it. An rw-capable method
        // (`is rw`, `is raw`, `return-rw`) returns the container, and an
        // assignment to the call keeps it for its STORE (#22297).
        let explicit_return = match explicit_return {
            Some(value)
                if value.is_proxy_value()
                    && !value.is_proxy_var_object()
                    && !self.in_lvalue_assignment
                    && !method_returns_unfetched_proxy(method_def) =>
            {
                Some(self.auto_fetch_proxy(&value)?)
            }
            other => other,
        };
        let ret_val = if !has_return_check
            && ret_val.is_proxy_value()
            && !ret_val.is_proxy_var_object()
            && !self.in_lvalue_assignment
            && !method_returns_unfetched_proxy(method_def)
        {
            self.auto_fetch_proxy(&ret_val)?
        } else {
            ret_val
        };
        if let Some(value) = explicit_return {
            // A nested `return` or a `.return` stays a return signal, so the
            // return-spec check reads how it was spelled (#20539).
            if has_return_check && explicit_origin != crate::value::ReturnOrigin::Routine {
                let mut e = RuntimeError::new("return");
                e.return_value = Some(value);
                e.set_return_origin(explicit_origin);
                return Err(e);
            }
            return Ok(value);
        }
        if has_return_check && ret_val.is_proxy_value() {
            let returns_container = Self::method_is_rw_capable(method_def);
            return self.fetch_checked_proxy_return(ret_val, returns_container);
        }
        Ok(ret_val)
    }

    /// Turn the outcome of a finished method body into the call's result.
    ///
    /// A `return` signal that still names another routine (`CATCH { return }`
    /// reaching out of a bare block, `EVAL ..., context =>`) was declined by
    /// this boundary; it is not this method's return value, so it leaves
    /// untouched, never meeting this method's `--> T` check. A `succeed` that
    /// [`CompiledCode::lets_succeed_through`] unwinds past the method likewise.
    /// Any other `return` signal is the method's own explicit return: it is
    /// checked against `return_spec` when there is one, else absorbed.
    // Cost: O(1), plus the return-type check `finalize_return_with_spec` runs.
    pub(super) fn finalize_method_result(
        &mut self,
        cc: &CompiledCode,
        outcome: Result<Value, RuntimeError>,
        return_spec: Option<&str>,
    ) -> Result<Value, RuntimeError> {
        if let Err(e) = &outcome
            && (cc.lets_succeed_through(e) || e.is_targeted_return())
        {
            return outcome;
        }
        match return_spec {
            // ADR-21102 §2.3: a capture-free method's spec was resolved, and
            // its memo key and definiteness read, once for this generation
            // (`method_effective_return_spec_in`).
            Some(spec)
                if cc.return_spec_capture_free
                    && let Some(entry) = cc
                        .return_spec_cache
                        .get_resolved(self.types.registry_write_generation(), spec) =>
            {
                self.finalize_return_with_known_spec(
                    outcome,
                    spec,
                    entry.definite,
                    Some(entry.memo_type),
                )
            }
            Some(spec) => self.finalize_return_with_spec(outcome, Some(spec)),
            None => match outcome {
                Err(e) if e.return_value.is_some() => Ok(e.return_value.unwrap()),
                other => other,
            },
        }
    }

    /// [`Self::finalize_method_result`] for a call whose `--> T` names a plain
    /// core type that resolves to itself ([`Self::method_return_fast`]): an `Ok`
    /// value that is neither a container nor a Proxy and satisfies `T` is the
    /// result as is. Anything else -- an error outcome, a container, a value
    /// the type refuses -- takes the general path with `return_type` as the
    /// resolved spec (it names itself, so resolution is the identity).
    // Cost: O(1) for a fast return type, else as `finalize_method_result`.
    pub(super) fn finalize_method_result_fast(
        &mut self,
        cc: &CompiledCode,
        outcome: Result<Value, RuntimeError>,
        return_type: Option<&str>,
        effective_spec: Option<&str>,
        fast: Option<(crate::opcode::FastParamType, crate::symbol::Symbol)>,
    ) -> Result<Value, RuntimeError> {
        let Some((kind, name_sym)) = fast else {
            return self.finalize_method_result(cc, outcome, effective_spec);
        };
        if let Ok(v) = &outcome
            && !v.is_container_ref()
            && !v.is_proxy_value()
            && self.light_return_check(v, kind, name_sym)
            && (!kind.is_native() || crate::vm::vm_call_light::is_unboxed_value(v))
        {
            return outcome;
        }
        self.finalize_method_result(cc, outcome, return_type)
    }

    /// The return type `spec` of a routine declared in `def_package`, as its
    /// return check must read it once the caller's package and env are back:
    /// a type the routine's package declares (`my class D` in a `unit
    /// package`, `--> D`) by its qualified name, and a type capture bound in
    /// the routine's frame by the type it captured. A definite return value
    /// and a core type name themselves. Shared by the named call and a call
    /// through the routine's code object (an imported `multi`).
    // Cost: O(1) for a core type; else one owner walk of `def_package`.
    /// [`Self::resolve_return_spec_in`] for compiled routine `cf`, through
    /// its per-routine cache when its spec can name nothing an activation
    /// binds (ADR-21102 §2.1-§2.2). Also hands back the instance memo's
    /// type key for the spec, read in the routine's scope (§2.3): `Some` only
    /// for a cached-capable routine, holding `None` when the memo refuses
    /// the spec. The third element is the spec's definiteness
    /// (`is_definite_return_spec`) from the same entry, `None` uncached.
    // Cost: O(|spec|) and one lock on a hit in the same generation and
    // package; else as `resolve_return_spec_in` plus the key's scope reads.
    pub(crate) fn resolve_routine_return_spec(
        &mut self,
        cf: &crate::opcode::CompiledFunction,
        def_package: &str,
        def_package_sym: Symbol,
        spec: &str,
    ) -> RoutineReturnSpec {
        // A core type resolves to itself in a few compares, cheaper than the
        // cache: it keeps the uncached path, as before.
        if !cf.return_spec_capture_free
            || crate::runtime::utils::is_known_type_constraint(
                crate::type_smiley::strip_type_smiley(spec),
            )
        {
            return (
                ResolvedReturnSpec::Owned(self.resolve_return_spec_in(
                    def_package,
                    spec,
                    cf.code.return_written_type.as_deref(),
                )),
                None,
                None,
            );
        }
        self.resolve_return_spec_through(
            &cf.return_spec_cache,
            (def_package, def_package_sym),
            spec,
            cf.code.return_written_type.as_deref(),
        )
    }

    /// [`Self::resolve_return_spec_in`] through the one-entry `cache` of a
    /// routine whose spec names nothing an activation binds (ADR-21102
    /// §2.2): a hit in the same registry generation and declaring package
    /// answers from the entry, a miss resolves and refills it. Shared by the
    /// compiled routine's cache and a TRIR chunk's.
    // Cost: O(|spec|) and one lock on a hit; else as
    // `resolve_return_spec_in` plus the memo key's scope reads.
    pub(crate) fn resolve_return_spec_through(
        &mut self,
        cache: &crate::opcode::ReturnSpecCache,
        (def_package, def_package_sym): (&str, Symbol),
        spec: &str,
        written: Option<&str>,
    ) -> RoutineReturnSpec {
        let generation = self.types.registry_write_generation();
        if let Some(entry) = cache.get(generation, def_package_sym, spec) {
            // A resolution rule the cache does not know about shows up here
            // in a debug build instead of silently diverging.
            debug_assert_eq!(
                &*entry.resolved,
                self.resolve_return_spec_in(def_package, spec, written)
                    .as_str(),
                "ADR-21102: cached return type of a capture-free routine diverged"
            );
            return (
                ResolvedReturnSpec::Shared(entry.resolved),
                Some(entry.memo_type),
                Some(entry.definite),
            );
        }
        let resolved: std::sync::Arc<str> = self
            .resolve_return_spec_in(def_package, spec, written)
            .into();
        let memo_type = self.declared_type_memo_key(&resolved);
        let definite = self.is_definite_return_spec(&resolved);
        // Resolution or the key's admission may have written the registry:
        // the entry is only good for the generation it was computed in.
        if self.types.registry_write_generation() == generation {
            cache.set(crate::opcode::ReturnSpecEntry {
                generation,
                def_package: def_package_sym,
                spec: spec.into(),
                resolved: resolved.clone(),
                memo_type,
                definite,
            });
        }
        (
            ResolvedReturnSpec::Shared(resolved),
            Some(memo_type),
            Some(definite),
        )
    }

    /// [`OpCode::CheckBlockReturn`]: hold the value on the stack to the return
    /// type of the block, compiled in line, that it is the value of.
    // Cost: as `finalize_return_with_spec`, plus one owner walk of the package.
    pub(super) fn exec_check_block_return_op(
        &mut self,
        code: &CompiledCode,
        spec: u32,
    ) -> Result<(), RuntimeError> {
        let value = self.stack.pop().unwrap_or(Value::NIL);
        let package = self.current_package().to_string();
        let spec = self.resolve_return_spec_in(
            &package,
            super::vm_value_helpers::const_str(code, spec),
            None,
        );
        let value = loan_env!(self, finalize_return_with_spec(Ok(value), Some(&spec)))?;
        self.stack.push(value);
        Ok(())
    }

    /// The return type `spec` of a routine declared in `def_package`, for a
    /// check that runs outside the routine's scope. `written` is the type the
    /// spec names where the routine is declared
    /// (`CompiledCode::return_written_type`).
    // Cost: O(1) for a core type; else one owner walk of `def_package`.
    pub(crate) fn resolve_return_spec_in(
        &mut self,
        def_package: &str,
        spec: &str,
        written: Option<&str>,
    ) -> String {
        if let Some(own) = written.and_then(|written| self.written_type_spelling(written, spec)) {
            return own;
        }
        // An enum value of the routine's own package (#21484).
        if let Some(qualified) = self.package_enum_value_spec(def_package, spec) {
            return qualified;
        }
        // A definite return names a value, never a type (#9530).
        if self.is_definite_return_spec(spec) {
            return spec.to_string();
        }
        // A core type (`--> Bool:D`, `--> Int`) names itself: skip the owner
        // walk and capture lookup (~7k instructions per call).
        let base = crate::type_smiley::strip_type_smiley(spec);
        if crate::runtime::utils::is_known_type_constraint(base) {
            return spec.to_string();
        }
        let resolved = self.resolve_method_type_name(def_package, spec);
        loan_env!(self, resolved_type_capture_name(&resolved))
    }
}

/// Whether a Proxy `method_def` hands back stays un-FETCHed: an
/// rw-capable method returns the container, and a body that ends in a
/// bare `self` returns the invocant object itself (rakudo does not
/// decontainerize `self`: a Proxy subclass's `method mark { ...; self }`
/// called on `.VAR` answers the Proxy object, #22297).
// Cost: O(b) for a Proxy result only, b = the body (the `return-rw` scan).
fn method_returns_unfetched_proxy(method_def: &crate::runtime::MethodDef) -> bool {
    let tail_is_self = method_def
        .body
        .iter()
        .rev()
        .find(|stmt| !stmt.is_marker())
        .is_some_and(|stmt| {
            matches!(stmt, Stmt::Expr(crate::ast::Expr::BareWord(name)) if name == "self")
                || matches!(stmt, Stmt::Return(crate::ast::Expr::BareWord(name)) if name == "self")
        });
    tail_is_self || crate::runtime::Interpreter::method_is_rw_capable(method_def)
}
