//! Dispatch of a method's custom `is` traits to a user `trait_mod:<is>`,
//! shared by `method` and `proto method` declarations in class and role
//! bodies.

use super::*;
use crate::symbol::Symbol;

/// Whether a `custom_traits` entry is an internal parser marker rather than a
/// user trait. The parser records the return-type spelling (`returns` vs `of`)
/// as a `__`-prefixed pseudo-trait so the RakuAST converter can tell the two
/// apart; nothing in trait application should ever see it.
pub(super) fn is_parser_marker(trait_name: &str) -> bool {
    // `DEPRECATED` carrying an expression is the declaration's own message.
    trait_name.starts_with("__") || trait_name == "DEPRECATED"
}

/// Whether a routine's `custom_traits` entry is a `will` or a `does` trait,
/// which no `trait_mod:<is>` takes.
// Cost: O(1).
pub(super) fn is_core_kind(entry: &str) -> bool {
    use crate::ast::routine_trait::{does_type, will_phase};
    will_phase(entry).is_some() || does_type(entry).is_some()
}

impl Interpreter {
    /// The `is DEPRECATED` message of a routine declaration: the one the parser
    /// kept as text, or the value of `is DEPRECATED($expr)`'s expression,
    /// evaluated now -- when the declaration runs, as rakudo applies the trait.
    // Cost: O(t + e), t = custom traits, e = the work of the message expression.
    // TODO: precompile the expression into the class plan (a `CompiledDeclExpr`
    // beside `method_name_chunks`) instead of compiling it at registration.
    pub(super) fn declared_deprecated_message(
        &mut self,
        literal: Option<&String>,
        traits: &[(String, Option<crate::ast::Expr>)],
    ) -> Result<Option<String>, RuntimeError> {
        let computed = traits.iter().find_map(|(t, arg)| match (t.as_str(), arg) {
            ("DEPRECATED", Some(expr)) => Some(expr),
            _ => None,
        });
        match computed {
            Some(expr) => {
                let body = [crate::ast::Stmt::Expr(expr.clone())];
                let value = self.vm_eval_block_value(&body)?;
                Ok(Some(if value.is_nil() || matches!(value.view(), ValueView::Package(_)) {
                    String::new()
                } else {
                    value.to_string_value()
                }))
            }
            None => Ok(literal.cloned()),
        }
    }


    /// Apply every user (non-marker) trait of a method declared in package
    /// `pkg` by calling `trait_mod:<is>(Method $m, ...)`, with `$*PACKAGE`
    /// bound to `pkg` for the duration of the call (a trait handler such as
    /// `Method::Also`'s reads `$*PACKAGE.HOW`).
    // Cost: O(t * c), t = number of custom traits, c = trait_mod:<is> candidates.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn apply_method_is_traits(
        &mut self,
        pkg: &str,
        method_name: &str,
        params: &[String],
        param_defs: &[crate::ast::ParamDef],
        body: &[crate::ast::Stmt],
        is_rw: bool,
        is_raw: bool,
        dynamics: super::trait_dynamics::RoutineTraitDynamics,
        return_type: Option<&str>,
        traits: &[(String, Option<crate::ast::Expr>)],
        cell: &crate::value::RoutineCell,
        candidate_idx: usize,
    ) -> Result<(), RuntimeError> {
        // Every method declaration passes here, so this is also where a
        // method gets the sub's compile-time refusal of `return $x` under a
        // definite return value (`--> Nil`, `--> 42`), #18990.
        if let Some(spec) = return_type
            && self.is_definite_return_spec(spec)
            && crate::runtime::registration::body_contains_non_nil_return(body)
        {
            return Err(crate::runtime::registration::malformed_return_value_compile_error(spec));
        }
        if !traits.iter().any(|(t, _)| !is_parser_marker(t)) {
            return Ok(());
        }
        if !traits
            .iter()
            .any(|(t, _)| is_core_kind(t))
            && !self.has_registry_or_lexical_trait_mod("trait_mod:<is>")
        {
            return Ok(());
        }
        let saved_package_var = self.bind_trait_package(pkg);
        let result = self.apply_method_is_traits_inner(
            pkg,
            method_name,
            params,
            param_defs,
            body,
            is_rw,
            is_raw,
            dynamics,
            return_type,
            traits,
            cell,
            candidate_idx,
        );
        self.restore_trait_package(saved_package_var);
        result
    }

    /// `does TYPE` on a routine: `trait_mod:<does>($routine, TYPE)`. CORE's
    /// candidates take types and attributes only, so without a candidate of
    /// the program's own the declaration fails, as in rakudo (#25008).
    // Cost: O(c), c = `trait_mod:<does>` candidates, plus the handler's run.
    pub(crate) fn apply_routine_does_trait(
        &mut self,
        routine: Value,
        role: Value,
        dynamics: &[(&str, &str)],
    ) -> Result<(), RuntimeError> {
        const HANDLER: &str = crate::ast::var_does::HANDLER;
        let args = vec![routine, role];
        if self.has_registry_or_lexical_trait_mod(HANDLER) || self.has_trait_mod_handler(HANDLER) {
            return self
                .with_trait_dynamics(dynamics, |interp| interp.call_trait_mod(HANDLER, args))
                .map(|_| ());
        }
        Err(crate::runtime::undefined_numeric::routine_no_match(HANDLER, &args))
    }

    /// `will PHASE BLOCK` on a routine:
    /// `trait_mod:<will>($routine, BLOCK, :PHASE)`. CORE has candidates for
    /// attributes and variables only, so without a candidate of the program's
    /// own the declaration fails, as in rakudo.
    // Cost: O(c), c = `trait_mod:<will>` candidates, plus the handler's run.
    pub(super) fn apply_routine_will_trait(
        &mut self,
        routine: Value,
        block: Option<Value>,
        phase: &str,
        dynamics: &[(&str, &str)],
    ) -> Result<(), RuntimeError> {
        const HANDLER: &str = "trait_mod:<will>";
        let mut args = vec![routine];
        args.extend(block);
        args.push(Value::pair(phase.to_string(), Value::TRUE));
        if self.has_registry_or_lexical_trait_mod(HANDLER) || self.has_trait_mod_handler(HANDLER) {
            match self.with_trait_dynamics(dynamics, |interp| {
                interp.call_trait_mod_lexical_first(HANDLER, args)
            }) {
                Err(e) if e.is_multi_no_match() || Self::is_trait_mod_no_candidate(&e) => {}
                other => return other.map(|_| ()),
            }
        }
        Err(RuntimeError::new(format!(
            "Cannot resolve caller trait_mod:<will>(Routine:D, Block:D, :{phase}); none of these signatures matches"
        )))
    }

    /// Bind `$*PACKAGE` to the package `pkg` being declared, for a trait
    /// handler that reads `$*PACKAGE.HOW`; returns what to hand back to
    /// [`Self::restore_trait_package`]. In a role body it is the individual
    /// parametric role (its `.HOW` is a `ParametricRoleHOW`), not the role
    /// group.
    // Cost: O(1).
    pub(crate) fn bind_trait_package(&mut self, pkg: &str) -> Option<Value> {
        let saved = self.env.get("*PACKAGE").cloned();
        // A role's attribute traits run at its first composition, after the
        // declaration: its own definition then names the candidate.
        let package_name = {
            let registry = self.types.registry();
            match registry.declaring_role_ids.get(pkg) {
                Some(role_id) => crate::runtime::types::role_candidate_type_name(pkg, *role_id),
                None => match registry.roles.get(pkg) {
                    Some(role_def) if !registry.classes.contains_key(pkg) => {
                        crate::runtime::types::role_candidate_type_name(pkg, role_def.role_id)
                    }
                    _ => pkg.to_string(),
                },
            }
        };
        self.env.insert(
            "*PACKAGE".to_string(),
            Value::package(Symbol::intern(&package_name)),
        );
        saved
    }

    /// Undo [`Self::bind_trait_package`].
    // Cost: O(1).
    pub(crate) fn restore_trait_package(&mut self, saved: Option<Value>) {
        match saved {
            Some(v) => self.env.insert("*PACKAGE".to_string(), v),
            None => self.env.remove("*PACKAGE"),
        };
    }

    /// A `proto method` inside a role body: its traits dispatch at role
    /// declaration time, like a role `method`'s.
    // Cost: O(t * c), t = number of custom traits, c = trait_mod:<is> candidates.
    pub(super) fn role_body_deferred_proto_method(
        &mut self,
        role_name: &str,
        stmt: &crate::ast::Stmt,
        compiled_fns: &crate::opcode::CompiledFns,
    ) -> Result<(), RuntimeError> {
        let crate::ast::Stmt::ProtoDecl {
            name,
            param_defs,
            return_type,
            body,
            trait_args,
            ..
        } = stmt
        else {
            return Ok(());
        };
        // The main pass compiled the proto body in the role's lexical context
        // (the routines its module `use`s). Keep it under the role, so each
        // composing class installs that body rather than recompiling it from
        // the AST with no enclosing scope (where an imported helper is an
        // unknown function).
        //
        // A value the role is mixed into asks the role itself for the proto
        // (`run_mixin_role_proto`).
        if let Some(def) = self.proto_method_def(role_name, stmt) {
            self.types
                .registry_mut()
                .set_proto_method(role_name, name.as_str(), def);
        }
        let key = crate::compiler::method_body_key(role_name, name.as_str(), param_defs, body);
        if let Some(cf) = compiled_fns.get(&key) {
            let compiled = (cf.code.clone(), cf.compiled_fns.clone());
            self.types.registry_mut()
                .set_proto_compiled(role_name, name.as_str(), compiled);
        }
        let effective_param_defs =
            crate::method_signature_shared::effective_method_param_defs(param_defs, false);
        let params: Vec<String> = effective_param_defs
            .iter()
            .map(|p| p.name.clone())
            .collect();
        self.apply_method_is_traits(
            role_name,
            name.as_str(),
            &params,
            &effective_param_defs,
            body,
            false,
            false,
            super::trait_dynamics::RoutineTraitDynamics::new("", "proto"),
            return_type.as_deref(),
            trait_args,
            &Default::default(),
            0,
        )
    }

    #[allow(clippy::too_many_arguments)]
    fn apply_method_is_traits_inner(
        &mut self,
        pkg: &str,
        method_name: &str,
        params: &[String],
        param_defs: &[crate::ast::ParamDef],
        body: &[crate::ast::Stmt],
        is_rw: bool,
        is_raw: bool,
        dynamics: super::trait_dynamics::RoutineTraitDynamics,
        return_type: Option<&str>,
        traits: &[(String, Option<crate::ast::Expr>)],
        cell: &crate::value::RoutineCell,
        candidate_idx: usize,
    ) -> Result<(), RuntimeError> {
        // One code object for the whole declaration: every trait handler
        // composes onto, and binds `$!do` on, the same Method (ADR-11827
        // §2.4), as the named-sub trait loop threads one `$r`.
        let mut trait_env = self.env.clone();
        // Add method lookup markers so .wrap finds the method's chain
        // (ADR-21055).
        trait_env.insert(
            "__mutsu_lookup_class".to_string(),
            Value::str(pkg.to_string()),
        );
        trait_env.insert(
            "__mutsu_lookup_method".to_string(),
            Value::str(method_name.to_string()),
        );
        // A `proto method` is the dispatcher itself, so it carries no
        // candidate index: that absence is what makes `.is_dispatcher`
        // answer True (`sub_multi_method_dispatcher_name`).
        if !dynamics.is_proto() {
            trait_env.insert("__mutsu_lookup_candidate_idx".to_string(), Value::int(candidate_idx as i64));
        }
        // The code object passed to a user `trait_mod:<is>` candidate
        // must report as a `Method`, not a `Sub`, the same way
        // `sub_value_from_function_def` tags a real method's code
        // object — otherwise a candidate typed `(Method $m, ...)`
        // (the only form `raku` accepts for a method-level trait)
        // never type-checks and the trait application silently does
        // nothing.
        trait_env.insert(
            "__mutsu_callable_type".to_string(),
            Value::str_from("Method"),
        );
        // `.returns` / `.signature.returns`, which upstream NativeCall's
        // `is native` reads to marshal the result.
        trait_env.remove_sym(crate::symbol::well_known::return_type());
        if let Some(return_type) = return_type {
            trait_env.insert(
                "__mutsu_return_type".to_string(),
                Value::str(return_type.to_string()),
            );
        }
        // A Method's signature starts with its invocant, implicit or not
        // (`method m(--> Int)` has arity 1), as `.^find_method(...)` reports
        // it: upstream NativeCall's `$!arity` counts it.
        let has_invocant = param_defs
            .iter()
            .any(|pd| pd.is_invocant);
        let (params, param_defs) = if has_invocant {
            (params.to_vec(), param_defs.to_vec())
        } else {
            let mut names = Vec::with_capacity(params.len() + 1);
            names.push(String::new());
            names.extend_from_slice(params);
            let mut defs = Vec::with_capacity(param_defs.len() + 1);
            defs.push(crate::runtime::methods_classhow_lookup::make_invocant_param(pkg));
            defs.extend_from_slice(param_defs);
            (names, defs)
        };
        let sub_val = Value::make_sub(
            Symbol::intern(pkg),
            Symbol::intern(method_name),
            params,
            param_defs,
            body.to_vec(),
            is_rw,
            trait_env,
        );
        // The declaration's own cell is the code object's: a `does` a trait
        // handler runs on it lands where every later lookup reads it.
        let sub_val = match sub_val.view() {
            ValueView::Sub(data) => {
                let mut data = (**data).clone();
                data.routine_cell = cell.clone();
                // `is raw` reaches the handler too (`$m.rw`, which
                // Method::Protected's `is protected` reads).
                data.is_raw = is_raw;
                Value::sub_value(crate::gc::Gc::new(data))
            }
            _ => sub_val,
        };
        for (trait_name, trait_arg) in traits {
            if is_parser_marker(trait_name) {
                continue;
            }
            let trait_arg_val = if let Some(arg_expr) = trait_arg {
                Some(self.eval_block_value(&[crate::ast::Stmt::Expr(arg_expr.clone())])?)
            } else {
                None
            };
            if let Some(phase) = crate::ast::routine_trait::will_phase(trait_name) {
                let bindings = dynamics.bindings();
                self.apply_routine_will_trait(sub_val.clone(), trait_arg_val, phase, &bindings)?;
                continue;
            }
            if crate::ast::routine_trait::does_type(trait_name).is_some() {
                let role = trait_arg_val.unwrap_or(Value::NIL);
                self.apply_routine_does_trait(sub_val.clone(), role, &dynamics.bindings())?;
                continue;
            }
            let type_obj = self.resolve_type_object(trait_name);
            let mut args = vec![sub_val.clone()];
            if let Some(type_val) = type_obj {
                args.push(type_val);
                if let Some(arg_val) = trait_arg_val {
                    args.push(arg_val);
                }
            } else {
                let named_val = if let Some(arg_val) = trait_arg_val {
                    Value::pair(trait_name.clone(), arg_val)
                } else {
                    Value::pair(trait_name.clone(), Value::TRUE)
                };
                args.push(named_val);
            }
            // An exception the handler itself raises (`die` in a trait that
            // refuses its target) fails the declaration. Only "no candidate
            // matches" stays silent, as before.
            let bindings = dynamics.bindings();
            match self.with_trait_dynamics(&bindings, |interp| {
                interp.call_trait_mod_lexical_first("trait_mod:<is>", args)
            }) {
                Err(e) if !e.is_multi_no_match() => return Err(e),
                _ => {}
            }
        }
        // A role with a `CALL-ME` composed onto the method by a handler
        // decides what a call of the method runs.
        if !dynamics.is_proto() && cell.get().is_some() {
            self.bind_method_call_me_body(pkg, method_name, candidate_idx, &sub_val)?;
        }
        Ok(())
    }
}

impl crate::runtime::type_state::TypeState {
    /// Seal a declaration's wrapper snapshot before any initializer clones it.
    // Cost: O(w), w = wrappers installed on this declaration.
    pub(super) fn finish_method_value_prototype(
        &self, prototype: Option<&crate::value::RoutinePrototype>,
        owner: &str, name: &str, candidate: usize,
    ) -> Result<(), RuntimeError> {
        if let Some(prototype) = prototype {
            // The declaration's own cell holds what its traits wrapped
            // (ADR-21055 M1); a role's method is in no table yet.
            let wrappers = match prototype.cell.wrappers() {
                Some(chain) => chain,
                None => self.registry().method_wrap_chain(owner, name, candidate).unwrap_or_default(),
            };
            prototype.finish(wrappers).map_err(|_| RuntimeError::new("Method prototype completed twice"))?;
        }
        Ok(())
    }
}
