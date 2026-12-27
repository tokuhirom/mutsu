//! `__mutsu_trait_mod_does_apply` and `__mutsu_attribute_set_default` — the
//! native primitives behind the `trait_mod:<does>` and `trait_mod:<is>
//! (Attribute, :$default!)` CORE.setting preludes
//! (`runtime::run::TRAIT_MOD_DOES_PRELUDE`, `TRAIT_MOD_IS_DEFAULT_PRELUDE`,
//! injected via `runtime::run_prelude::inject_trait_mod_does_prelude`,
//! `inject_trait_mod_is_default_prelude`).
//!
//! `trait_mod:<does>` is Raku's callable form of the `does` mixin operator —
//! real Rakudo declares three overloads (verified against `raku`):
//!
//! ```text
//! multi sub trait_mod:<does>(Mu:U $doee, Mu:U $role)
//! multi sub trait_mod:<does>(Attribute:D $a, Mu:U $role)
//! multi sub trait_mod:<does>(Variable:D $v, Mu:U $role)
//! ```
//!
//! Dists like `Hash::Restricted` and `Injector` call the `Variable:D` overload
//! from inside a custom `trait_mod:<is>` handler to mix a role into a
//! *declared variable's* value at `is`-trait time (`my %h is restricted = ...`).
//! That overload is the one this primitive gives real behavior to: the other
//! two exist mainly so the three-candidate multi genuinely collides with a
//! user-declared candidate of the same name the way real Raku's does (see the
//! prelude's own doc comment) — nothing in the corpus that motivated this file
//! calls them, so they fall back to the plain `does` mixin with no
//! variable-reflection step.

use super::*;
use crate::runtime::registration_class_parents::not_composable_error;

impl Interpreter {
    /// The native primitives the CORE.setting preludes (`runtime::run`) call by
    /// a `__mutsu_` name. `None` for any other function name. Every way to call
    /// a routine by name ends here: the VM's own call and
    /// `call_function_arms`, which a body run as TRIR calls through.
    // Cost: O(1), besides the primitive's own.
    pub(crate) fn try_prelude_primitive(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        match name {
            "__mutsu_trait_mod_does_apply" => self.try_trait_mod_does_apply(name, args),
            "__mutsu_attribute_set_default" => self.try_trait_mod_set_default(name, args),
            "__mutsu_routine_export" => self.try_routine_export(name, args),
            "__mutsu_routine_set_returns" => self.try_routine_set_returns(name, args),
            "__mutsu_comp_lang" | "__mutsu_compiler_eval" => {
                self.try_repl_compiler_builtin(name, args)
            }
            _ => None,
        }
    }

    /// `__mutsu_trait_mod_does_apply($doee, $role)` — the Rust half of every
    /// `trait_mod:<does>` prelude candidate. `None` for any other function
    /// name, so the caller falls through to its remaining dispatch (matching
    /// the shape of `try_cglobal_fetch`/`try_nativecast` in
    /// `vm_call_func_ops`).
    pub(super) fn try_trait_mod_does_apply(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if name != "__mutsu_trait_mod_does_apply" {
            return None;
        }
        // CORE's candidates take types, variables and attributes only.
        if let [doee, _] = args
            && matches!(doee.view(), ValueView::Sub(_))
        {
            return Some(Err(crate::runtime::undefined_numeric::routine_no_match(
                crate::ast::var_does::HANDLER,
                args,
            )));
        }
        if args.len() != 2 {
            return Some(Err(RuntimeError::new(format!(
                "__mutsu_trait_mod_does_apply expects 2 arguments, got {}",
                args.len()
            ))));
        }
        Some(self.apply_trait_mod_does(args[0].clone(), args[1].clone()))
    }

    /// `__mutsu_attribute_set_default($attr, $default)` — the Rust half of
    /// the `trait_mod:<is>(Attribute:D $attr, :$default!)` prelude candidate
    /// (`runtime::run::TRAIT_MOD_IS_DEFAULT_PRELUDE`). `None` for any other
    /// function name, matching the shape of `try_trait_mod_does_apply` above.
    ///
    /// Records `$default` on the attribute meta-object, as CORE's `:rw` and
    /// `:built` candidates record theirs (`attribute_core_traits`): the
    /// declaration site reads it back after the attribute's custom traits ran
    /// and folds it into the attribute's compiled default. A call on an
    /// attribute no declaration is reading (a bare `trait_mod:<is>($attr,
    /// :default($v))` outside a `has` handler) leaves a value nobody reads,
    /// as on rakudo.
    pub(super) fn try_trait_mod_set_default(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if name != "__mutsu_attribute_set_default" {
            return None;
        }
        if args.len() != 2 {
            return Some(Err(RuntimeError::new(format!(
                "__mutsu_attribute_set_default expects 2 arguments, got {}",
                args.len()
            ))));
        }
        crate::runtime::attribute_core_traits::record_core_default(&args[0], &args[1]);
        Some(Ok(Value::NIL))
    }

    /// The `does TYPE` traits of the header of the type `target` that name a
    /// class (`deferred`, as [`crate::ast::routine_trait::does_type`] spells
    /// them): the program's own `trait_mod:<does>(Mu:U, TYPE)` takes each, or
    /// the type cannot be composed.
    // Cost: O(d * c), d = deferred traits, c = the handler's candidates, plus
    // the handler's runs.
    pub(super) fn apply_type_does_traits(
        &mut self,
        target: &str,
        deferred: &[String],
    ) -> Result<(), RuntimeError> {
        for composer in deferred
            .iter()
            .filter_map(|entry| crate::ast::routine_trait::does_type(entry))
        {
            let args = vec![
                Value::package(Symbol::intern(target)),
                Value::package(Symbol::intern(composer)),
            ];
            match self.call_trait_mod(crate::ast::var_does::HANDLER, args) {
                Ok(_) => {}
                Err(err) if Self::is_trait_mod_no_candidate(&err) => {
                    return Err(not_composable_error(
                        composer,
                        &crate::value::user_facing_type_name(target),
                    ));
                }
                Err(err) => return Err(err),
            }
        }
        Ok(())
    }

    /// Mix `role` into `doee`, the same way the `does` operator does
    /// (`vm_does_values`), with one extra step for the `Variable:D` overload:
    /// when `doee` is a `.VAR` reflection object (carries `__mutsu_var_target`,
    /// see `Interpreter::var_target_from_meta_value`), the mixin is applied to
    /// the CURRENT live value of the variable it reflects — read fresh from
    /// `env` rather than from whatever snapshot `doee` itself carries — and the
    /// result is written straight back into that same `env` slot. That write
    /// is what makes a same-handler re-read (`v.var` again, e.g.
    /// `Hash::Restricted`'s `v.var.WHAT.^set_name(...)` right after) already
    /// see the mixed value.
    ///
    /// Reaching the ORIGINAL CALLER's variable (several frames further up, at
    /// the `my %h is restricted = ...` declaration site) needs one more step
    /// this function cannot perform itself: it has no access to that frame's
    /// compiled local slot. So it reuses the existing `TraitWritebackCapture` `key`/
    /// `value` relay (`runtime::trait_capture`) — previously armed
    /// only around a Routine's `trait_mod:<is>` dispatch
    /// (`registration_sub.rs`) — which `vm_var_trait_ops::exec_apply_var_trait_op`
    /// now also arms around the Variable-trait dispatch, and drains after the
    /// call returns using its own `code`/slot context to perform the real
    /// local-slot write.
    pub(crate) fn apply_trait_mod_does(
        &mut self,
        doee: Value,
        role: Value,
    ) -> Result<Value, RuntimeError> {
        let attribute_target = match doee.view() {
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if crate::value::attribute_class::is_attribute_class(class_name) => {
                let map = attributes.as_map();
                match (map.get("__mutsu_attr_owner"), map.get("__mutsu_attr_name")) {
                    (Some(owner), Some(attr)) => {
                        let owner = crate::value::attribute_class::attr_owner_key(owner);
                        let attr = attr.to_string_value();
                        (!owner.is_empty() && !attr.is_empty()).then_some((owner, attr))
                    }
                    _ => None,
                }
            }
            _ => None,
        };
        let is_variable = Self::var_target_from_meta_value(&doee).is_some();
        // A class is no role: a type or a variable cannot compose it.
        if (is_variable || attribute_target.is_some() || doee.is_package_value())
            && let ValueView::Package(composer) = role.view()
            && self.types.names_a_class(composer.as_str())
        {
            let target = match doee.view() {
                ValueView::Package(name) if !is_variable => {
                    crate::value::user_facing_type_name(name.as_str()).into_owned()
                }
                _ if is_variable => "a variable".to_string(),
                _ => "an attribute".to_string(),
            };
            return Err(not_composable_error(composer.as_str(), &target));
        }
        // An attribute's role is one of its container, which every instance
        // gets on construction, not of the `Attribute` itself.
        if let Some(key) = attribute_target {
            let role = self.types.normalize_role_type_object(&role);
            let role = match role.view() {
                ValueView::Package(name) => name.resolve().to_string(),
                _ => crate::value::types::what_type_name(&role),
            };
            let mut registry = self.types.registry_mut();
            let roles = registry.class_attribute_does_roles.entry(key).or_default();
            if !roles.contains(&role) {
                roles.push(role);
            }
            return Ok(doee);
        }
        if let Some(var_name) = Self::var_target_from_meta_value(&doee) {
            let current = match doee.view() {
                ValueView::Instance { attributes, .. } => attributes
                    .as_map()
                    .get(crate::sym!("__mutsu_var_value"))
                    .cloned(),
                _ => None,
            }
            .or_else(|| self.get_env_with_main_alias(&var_name))
            .unwrap_or(Value::NIL);
            // A variable a closure captures is held in a shared cell; the role
            // composes onto the value the cell holds. Wrapping the cell itself
            // would store a Mixin around that same cell back into it, a cycle
            // every later read deadlocks on.
            let current = current.deref_container();
            let mixed = self.vm_does_values(current, role, false)?;
            self.set_env_with_main_alias(&var_name, mixed.clone());
            if self.types.trait_capture.key.is_some() {
                self.types.trait_capture.value = Some(mixed.clone());
                // See `TraitWritebackCapture::attr_value`'s doc comment.
                if Self::how_target_from_value(&mixed).is_none() {
                    self.types.trait_capture.attr_value = Some(mixed.clone());
                }
            }
            return Ok(mixed);
        }
        let mixed = self.vm_does_values(doee, role, false)?;
        if self.types.trait_capture.key.is_some()
            && crate::value::attribute_class::is_composed_meta_object(&mixed)
        {
            self.types.trait_capture.value = Some(mixed.clone());
            if Self::how_target_from_value(&mixed).is_none() {
                self.types.trait_capture.attr_value = Some(mixed.clone());
            }
        }
        Ok(mixed)
    }
}
