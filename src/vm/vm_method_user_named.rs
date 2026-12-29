//! A method's named parameters typed with a user type (`K :$x`,
//! `Mode :$m = fast`) on the fast and lean binders (#22802).
//!
//! `NamedFast` plans a named parameter whose type a value answers by its
//! shape. A class, role or enum needs the type the *method* means by the
//! name, so these parameters ask the method body's type cache
//! (`CompiledCode::param_type_cache`, ADR-21102), as the light sub call does
//! (`vm_call_light_nominal`). What the cache cannot answer -- a subset, a
//! coercion -- goes to the general binder.

use super::vm_call_light::arg_binding_value;
use super::*;
use crate::runtime::MethodDef;

/// How [`Interpreter::lean_args_ok`] tells whether an argument has the user
/// type of its positional parameter.
#[derive(Clone, Copy)]
pub(super) enum LeanArgTypes {
    /// A sub's twin def: the class is the one its constraint spells.
    Sub,
    /// A method `owner` declares, whose type cache answers. With `spelled`,
    /// every such constraint names the global class it spells
    /// ([`spelled_user_type`]), so the argument's class name is asked first.
    Method { owner: Symbol, spelled: bool },
}

/// Whether the constraint `tc` of `pd` names the plain class, or the subset
/// of one integer comparison, of that very spelling: nothing in the method's
/// scope renames it.
// Cost: O(1) lookups.
pub(super) fn spelled_user_type(
    interp: &mut Interpreter,
    pd: &crate::ast::ParamDef,
    tc: &str,
) -> bool {
    let class = tc.strip_suffix(":D").unwrap_or(tc);
    matches!(
        interp.resolved_param_constraint_cow(pd, tc),
        std::borrow::Cow::Borrowed(_)
    ) && (interp.types.is_lean_nominal_class(class) || interp.int_compare_subset(class).is_some())
}

impl Interpreter {
    /// The type keys of `def`'s parameters for `owner`, filled in the package
    /// the body runs in when they are not current.
    // Cost: one lock on a current entry; else one package switch and one
    // resolution and memo admission per typed parameter.
    fn method_param_keys(
        &mut self,
        def: &MethodDef,
        owner: Symbol,
    ) -> Option<crate::opcode::ParamTypeKeys> {
        let cc = def.compiled_code.as_deref()?;
        if let Some(keys) = cc
            .param_type_cache
            .get(self.types.registry_write_generation(), owner)
        {
            return Some(keys);
        }
        if !cc.param_types_capture_free || !super::vm_call_light_nominal::type_site_cache_enabled()
        {
            return None;
        }
        let _package = self
            .method_body_package(owner.as_str(), owner, def)
            .map(|package| self.enter_package_guarded_sym(package));
        self.routine_param_type_keys(cc, owner, &def.param_defs)
    }

    /// Whether the fast binders may bind the user-typed named parameter `idx`
    /// of `def` ([`MethodDef::user_typed`]) in a call with `args`: the
    /// value given is known to have the type, or an omitted one has a type
    /// object at hand or a default the prologue runs (and checks).
    // Cost: O(a), a = arguments, plus one lock and one memo probe; one full
    // type match for the first value of a class.
    pub(super) fn method_user_named_ok(
        &mut self,
        def: &MethodDef,
        owner: Symbol,
        idx: usize,
        args: &[Value],
    ) -> bool {
        let pd = &def.param_defs[idx];
        let given = crate::vm::vm_named_param_keys::named_arg_value(pd, args);
        if given.is_none() && (pd.required || pd.default.is_some()) {
            return !pd.required && def.default_prologue(idx);
        }
        let Some(keys) = self.method_param_keys(def, owner) else {
            return false;
        };
        let Some(Some(key)) = keys.get(idx) else {
            return false;
        };
        // A call plan is replayed for every value of the class, and nothing
        // asks this again: a check that looks at the value stays with the
        // general binder.
        if matches!(
            key.inline,
            Some(crate::opcode::inline_param_admission::InlineParamAdmission::IntCompare(_))
        ) {
            return false;
        }
        match given {
            Some(value) => {
                self.light_nominal_arg_admitted(key, &value)
                    || self.first_value_admitted(def, owner, key, &value)
            }
            None => key.omitted.is_some(),
        }
    }

    /// Whether `arg` is known to have the user type of the positional
    /// parameter `idx` of `def`.
    // Cost: one lock and one memo probe; one full type match for the first
    // value of a class.
    pub(super) fn method_user_arg_ok(
        &mut self,
        def: &MethodDef,
        owner: Symbol,
        idx: usize,
        arg: &Value,
    ) -> bool {
        let Some(keys) = self.method_param_keys(def, owner) else {
            return false;
        };
        let Some(Some(key)) = keys.get(idx) else {
            return false;
        };
        self.light_nominal_arg_admitted(key, arg) || self.first_value_admitted(def, owner, key, arg)
    }

    /// Whether `value`, whose class the instance memo has no answer for yet,
    /// has the type `key`, asked in the package the body runs in. The gate
    /// asks here, since its refusal is remembered as "no plan" for the call's
    /// argument types.
    // Cost: one package switch and one full type match; O(1) for a value the
    // memo knows or does not serve.
    fn first_value_admitted(
        &mut self,
        def: &MethodDef,
        owner: Symbol,
        key: &crate::opcode::ParamTypeKey,
        value: &Value,
    ) -> bool {
        let Some(memo) = key.memo else {
            return false;
        };
        let value = arg_binding_value(value);
        if self
            .remembered_keyed_match(&key.resolved, &value, memo)
            .is_some()
        {
            return false;
        }
        let _package = self
            .method_body_package(owner.as_str(), owner, def)
            .map(|package| self.enter_package_guarded_sym(package));
        matches!(
            self.type_matches_keyed(&key.resolved, &value, memo),
            Ok(true)
        )
    }

    /// The type object the omitted parameter `idx` of `def` binds, when it is
    /// a user-typed named one without a default.
    // Cost: O(1), one lock.
    pub(super) fn method_user_named_omitted(
        &mut self,
        def: &MethodDef,
        owner: Symbol,
        idx: usize,
    ) -> Option<Value> {
        if !def.user_typed(idx) || def.param_defs[idx].default.is_some() {
            return None;
        }
        self.method_param_keys(def, owner)?
            .get(idx)?
            .as_ref()?
            .omitted
            .clone()
    }

    /// The value of the default of parameter `idx` of `def`, checked as an
    /// argument is. A user type is asked by its key first, as
    /// [`Self::checked_light_default`] does for a sub.
    // Cost: O(1) expected for a value the memo knows; else a full type match,
    // and a coercion or a subset runs user code.
    pub(super) fn checked_method_default(
        &mut self,
        def: &MethodDef,
        owner: Symbol,
        idx: usize,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        if def.user_typed(idx) {
            let value = self.materialize_default_parametric_role(value)?;
            if self.method_user_arg_ok(def, owner, idx, &value) {
                return Ok(value);
            }
            return self.checked_default_param_value(&def.param_defs[idx], value);
        }
        self.checked_default_param_value(&def.param_defs[idx], value)
    }
}
