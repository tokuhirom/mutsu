//! What a role method mixed into a value defers to: the candidates behind it
//! (`callsame` / `nextsame` / `callwith` / `nextwith` out of the role's
//! method).
use super::methods_mixin_dispatch::{MixinRoles, mixin_roles_newest_first};
use super::*;
use crate::meta_ns::MetaNs;
use crate::symbol::Symbol;

impl Interpreter {
    /// Whether one of `roles`, mixed in through `mixins`, has a public method
    /// `method` with a body.
    // Cost: O(r * c), r = roles, c = candidates of the method in each.
    pub(super) fn mixin_role_answers(
        &self,
        mixins: &crate::value::MixinOverrides,
        roles: &[String],
        method: &str,
    ) -> bool {
        roles.iter().any(|role| {
            self.types
                .with_mixin_role_def(mixins, role, |def| {
                    def.methods.get(method).is_some_and(|overloads| {
                        overloads
                            .iter()
                            .any(|def| !def.is_private && !Self::is_runtime_stub_method_def(def))
                    })
                })
                .unwrap_or(false)
        })
    }

    /// `__mutsu_mixin_next(method, after, invocant, |args)`: the method of the
    /// newest role older than `after` mixed into the invocant, or the value's
    /// own.
    // Cost: O(r), r = roles mixed in, plus the call.
    pub(super) fn builtin_mixin_next(
        &mut self,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let mut args = args.into_iter();
        let (Some(method), Some(after), Some(invocant)) = (args.next(), args.next(), args.next())
        else {
            return Err(RuntimeError::new("__mutsu_mixin_next: bad arguments"));
        };
        let (method, after) = (method.to_string_value(), after.to_string_value());
        let args: Vec<Value> = args.collect();
        let from_role = self.dispatch_mixin_role_walk(
            &invocant,
            &method,
            args.clone(),
            None,
            MixinRoles::After(&after),
        );
        match from_role {
            Some(result) => result,
            None => self
                .mixin_base_native_entry(&invocant, &method, &args)
                .unwrap_or(Ok(Value::NIL)),
        }
    }

    /// Puts back what the role parameters `saved` hid, the newest binding first:
    /// a name saved twice gets its oldest value.
    // Cost: O(p), p = saved bindings.
    pub(super) fn restore_role_params(&mut self, saved: Vec<(String, Option<Value>)>) {
        for (name, previous) in saved.into_iter().rev() {
            match previous {
                Some(value) => self.env.insert(name, value),
                None => self.env.remove(&name),
            };
        }
    }

    /// Runs the `proto method` `method` that `role` declares, for a value
    /// `target` the role is mixed into. `None` when the role has none, or one
    /// without a body of its own.
    // Cost: O(1) when no proto method of the name exists; otherwise the call.
    pub(super) fn run_mixin_role_proto(
        &mut self,
        target: &Value,
        role: &str,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let proto = {
            let registry = self.types.registry();
            if !registry.has_proto_methods {
                return None;
            }
            registry.method_entry_proto(role, method)?
        };
        if !Self::proto_has_own_body(&proto) {
            return None;
        }
        Some(self.run_proto_method(target.clone(), role, role, method, args.to_vec(), proto))
    }

    /// `{*}` in the body of a proto that [`Self::run_mixin_role_proto`] runs:
    /// the candidate of `role` that takes `args`. `None` when `invocant` is not
    /// a value the role is mixed into.
    // Cost: O(c), c = candidates of the role, plus the call.
    pub(super) fn run_behind_mixin_role_proto(
        &mut self,
        invocant: &Value,
        role: Symbol,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Mixin(_, mixins) = invocant.view() else {
            return None;
        };
        if !mixins.contains_key(MetaNs::Role.str_key_for_str(role.as_str())) {
            return None;
        }
        let role = MixinRoles::Behind(role.as_str());
        let answer = self.dispatch_mixin_role_walk(invocant, method, args.to_vec(), None, role);
        Some(answer.unwrap_or_else(|| Err(self.multi_no_match_error(method, args))))
    }

    /// Every method `method` of a mixin around a value that is no instance,
    /// for `.+` and `.*`: each role's, the newest first, then the value's own.
    /// A core type's method declared at several levels of its MRO answers once
    /// for each: the first is the value's, and the ones above it ask the
    /// invocant again (`Any.elems` is `self.list.elems`), which is the mixin.
    // Cost: O(r) role calls and O(l) builtin calls, l = defining MRO levels.
    pub(super) fn call_mixin_method_all(
        &mut self,
        target: &Value,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        let ValueView::Mixin(inner, mixins) = target.view() else {
            return Ok(None);
        };
        if method.starts_with('!') || matches!(inner.view(), ValueView::Instance { .. }) {
            return Ok(None);
        }
        let roles: Vec<String> = mixin_roles_newest_first(mixins)
            .into_iter()
            .filter(|role| self.mixin_role_answers(mixins, std::slice::from_ref(role), method))
            .collect();
        // A value mixed in (`5 but "x"`) answers under its type's name.
        let mixed_value = if args.is_empty() {
            mixins.get(method).cloned()
        } else {
            None
        };
        let levels = self.builtin_mro_method_candidate_count(inner, method);
        let class = self.mixed_in_class_answering(target, method);
        if roles.is_empty() && mixed_value.is_none() && class.is_none() && levels < 2 {
            return Ok(None);
        }
        let mut out: Vec<Value> = mixed_value.into_iter().collect();
        for role in &roles {
            match self.dispatch_mixin_role_walk(
                target,
                method,
                args.clone(),
                None,
                MixinRoles::Only(role),
            ) {
                Some(result) => out.push(result?),
                None => return Ok(None),
            }
        }
        if let Some(class) = class {
            let answer = self.call_method_of_mixed_in_class(target, class, method, args)?;
            out.push(answer);
            return Ok(Some(out));
        }
        if let ValueView::Package(class) = inner.view()
            && self.has_user_method(class.as_str(), method)
        {
            let class_name = class.resolve();
            let (candidates, _) = self.resolve_methods_per_mro_level(&class_name, method, &args)?;
            for (owner, def) in candidates {
                let (result, _) = self.run_resolved_method_compiled_or_treewalk(
                    &class_name,
                    owner.as_str(),
                    method,
                    def,
                    crate::value::AttrMap::default(),
                    args.clone(),
                    Some(target.clone()),
                )?;
                out.push(result);
            }
            return Ok(Some(out));
        }
        if let Some(result) = self.mixin_base_native_entry(target, method, &args) {
            out.push(result?);
            for _ in 1..levels {
                out.push(self.call_method_with_values(target.clone(), method, args.clone())?);
            }
        }
        Ok(Some(out))
    }

    /// The candidates behind a role method of a mixin whose inner value is an
    /// instance of `base_class`, after the base class's own candidates
    /// (`ranked`, the deferral expansion).
    ///
    /// A candidate a mixed-in role owns is the role's own method, which the
    /// role walk already tried: a punned role's instance (`R.new`) wraps an
    /// instance of the pun class `R`, whose MRO answers `R`'s methods again,
    /// so a `nextwith` out of `R.clone` re-entered `R.clone` instead of
    /// reaching `Mu.clone` (Dan's `DataFrame.clone`). With nothing left, the
    /// `Mu` base answers the names `Mu` implements natively, as in an ordinary
    /// method frame (`build_method_dispatch_frame`'s `mu_base_override`).
    // Cost: O(c), c = ranked candidates (one hash probe each).
    pub(super) fn mixin_role_base_deferral(
        &self,
        mixins: &crate::value::MixinOverrides,
        method: &str,
        ranked: Vec<(Symbol, std::sync::Arc<MethodDef>)>,
    ) -> Vec<super::DeferralEntry> {
        let mut remaining: Vec<super::DeferralEntry> = ranked
            .into_iter()
            .filter(|(owner, def)| {
                !mixin_composes_role(mixins, owner.as_str())
                    && !def
                        .role_origin
                        .as_deref()
                        .is_some_and(|role| mixin_composes_role(mixins, role))
            })
            .map(|(owner, def)| super::DeferralEntry::Candidate {
                owner,
                def,
                wraps_spliced: false,
                unmatched: false,
            })
            .collect();
        if remaining.is_empty()
            && matches!(
                method,
                "clone" | "BUILDALL" | "POPULATE" | "gist" | "Str" | "raku" | "perl" | "defined" | "Bool" | "so"
                    | "not" | "WHICH" | "WHERE" | "WHAT" | "HOW" | "WHO"
            )
        {
            remaining.push(super::DeferralEntry::Native {
                name: method.to_string(),
                base: super::NativeBase::MuBase,
            });
        }
        remaining
    }
}

/// Whether `owner` is a role this mixin composes (`__mutsu_role__<owner>`).
// Cost: O(1), one hash probe.
pub(super) fn mixin_composes_role(mixins: &crate::value::MixinOverrides, owner: &str) -> bool {
    mixins
        .get(MetaNs::Role.str_key_for_str(owner))
        .is_some_and(Value::truthy)
}

impl crate::runtime::type_state::TypeState {
    /// The sigil of the attribute `name` a mixed-in role declares.
    // Cost: O(r * a), r = roles mixed in, a = attributes each declares.
    pub(super) fn mixin_role_attribute_sigil(
        &self,
        mixins: &crate::value::MixinOverrides,
        name: &str,
    ) -> Option<char> {
        mixins
            .iter()
            .filter_map(|(key, _)| key.strip_prefix("__mutsu_role__"))
            .find_map(|role| {
                self.registry().roles.get(role).and_then(|def| {
                    def.attributes
                        .iter()
                        .find(|attr| attr.name == name)
                        .map(|attr| attr.sigil)
                })
            })
    }
}
