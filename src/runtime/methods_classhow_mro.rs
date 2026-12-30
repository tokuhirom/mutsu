use super::*;
use crate::symbol::Symbol;
use crate::runtime::types::strip_type_smiley;

impl Interpreter {
    /// The type whose ancestors `.^mro` and `.^parents` of `invocant` list:
    /// `my int @a` is an `array[int]`, which is no `Array`.
    // Cost: O(1), plus the class of a value that is no array.
    pub(super) fn mop_type_name(&mut self, invocant: &Value) -> String {
        if matches!(invocant.view(), ValueView::Array(..))
            && let Some(info) = self.types.container_type_metadata(invocant)
            && let Some(declared) = info.declared_type
            && declared.starts_with("array[")
        {
            return declared.to_string();
        }
        self.mop_receiver_owner(invocant)
    }

    pub(super) fn classhow_mro_names(&mut self, invocant: &Value) -> Vec<String> {
        let class_name = match invocant.view() {
            ValueView::RakuAst(node) => node.class.printed_name().to_string(),
            _ => self.mop_type_name(invocant),
        };
        let refined_type = self
            .types
            .registry()
            .subsets
            .get(&class_name)
            .map(|subset| subset.base.clone());
        let mut mro = if let Some(mro) = crate::rakuast::type_object_mro(&class_name) {
            mro
        } else if self.types.registry().classes.contains_key(&class_name) {
            self.types.class_mro(&class_name)
                .iter()
                .map(|s| s.resolve())
                .collect()
        } else if let Some(base) = self.enum_base_type_mro(&class_name) {
            // An enum type inherits from its base type (#13667).
            std::iter::once(class_name.clone())
                .chain(base.iter().map(|name| name.to_string()))
                .collect()
        } else if let Some(base) = refined_type {
            // `subset Even of Int`: the subset, then the chain it refines.
            let (base, _) = strip_type_smiley(&base);
            let refined = Value::package(Symbol::intern(base));
            std::iter::once(class_name.clone())
                .chain(self.classhow_mro_names(&refined))
                .collect()
        } else if let Some(mro) = self.types.registry().role_pun_mro(&class_name) {
            // A role with an `is P` class parent: its pun inherits P's chain.
            mro.iter().map(|s| s.resolve()).collect()
        } else {
            // Built-in type hierarchies for types that are not user-defined
            // classes. `builtin_type_catalog` (ADR-0051 P1) is the single source
            // of truth for built-in type ancestry; its rows already include the
            // full chain up to and including `Any`/`Mu` (the unconditional
            // append below is a no-op for a catalog hit -- it only fires for a
            // name the catalog does not model).
            match crate::builtin_types::catalog::builtin_type_info(class_name.as_str()) {
                Some(info) => info.mro.iter().map(|s| s.to_string()).collect(),
                None => {
                    // A parametrized builtin type object (for example,
                    // `Array[Int]`) is not itself a catalog row.  Its MRO is
                    // the parametrized name followed by the base type's
                    // catalog chain, just as the registry and receiver
                    // classifier already model it.
                    // `L[Int]` of a class `L is Array`: the chain of `L`.
                    if let Some((base, _)) = class_name.split_once('[')
                        && class_name.ends_with(']')
                        && self.types.registry().classes.contains_key(base)
                    {
                        std::iter::once(class_name.clone())
                            .chain(self.types.class_mro(base).iter().map(|s| s.resolve()))
                            .collect()
                    } else if let Some((base, _)) = class_name.split_once('[')
                        && class_name.ends_with(']')
                        && let Some(info) = crate::builtin_types::catalog::builtin_type_info(base)
                    {
                        let mut mro = vec![class_name.clone()];
                        mro.extend(info.mro.iter().map(|s| s.to_string()));
                        mro
                    } else {
                        vec![class_name.clone()]
                    }
                }
            }
        };
        // An array or a hash with typed values is of the class `Array[Int]` or
        // `Hash[Int]`, on top of the one its dispatch goes by.
        if matches!(class_name.as_str(), "Array" | "Hash")
            && matches!(invocant.view(), ValueView::Array(..) | ValueView::Hash(..))
            && let Ok(what) = self.dispatch_what(invocant, Vec::new())
            && let ValueView::Package(own) = what.view()
            && own.as_str() != class_name
        {
            mro.insert(0, own.resolve());
        }
        // A RakuAST role's MRO is the role alone, as rakudo prints it.
        if crate::rakuast::type_object_is_role(&class_name) {
            return mro;
        }
        // A role mixin introduces a synthetic subtype ahead of the wrapped
        // class. The latter remains a distinct MRO level even when both have
        // the same display name after `.^set_name`.
        // When the owner already is that registered mixin class
        // (`Class.^mixin(R)`, see `mop_receiver_owner`), its own MRO starts
        // with it, so it is not inserted again (#20753).
        if is_role_mixed_type(invocant)
            && self.types.mixin_class_of_type_object(invocant).as_deref() != Some(class_name.as_str())
        {
            mro.insert(0, class_name.clone());
            let base = mro.iter().position(|name| name == "Any").unwrap_or(mro.len());
            for class in self.classes_from_mixed_in_roles(invocant).iter().rev() {
                if !mro.iter().any(|name| name == class.as_str()) {
                    mro.insert(base, class.resolve());
                }
            }
        }
        // A grammar's MRO threads through Grammar -> Match -> Capture -> Cool.
        // Trigger this whenever the type is (or inherits from) Grammar. A
        // `class`/role pun that merely *declares* a token/rule is not a
        // grammar (`class_is_grammar` walks the real `is`-parent chain, not
        // the presence of a `token_defs` entry), so it stays out of this
        // branch and keeps the ordinary Any/Mu tail below.
        if self.class_is_grammar(&class_name)
            || class_name == "Grammar"
            || mro.iter().any(|name| name == "Grammar")
        {
            for parent in ["Grammar", "Match", "Capture", "Cool", "Any", "Mu"] {
                if !mro.iter().any(|name| name == parent) {
                    mro.push(parent.to_string());
                }
            }
            return mro;
        }
        // Only append "Any" if the computed MRO doesn't already include it AND
        // the class does not explicitly bypass Any by inheriting directly from Mu.
        let has_any_in_mro = mro.iter().any(|name| name == "Any");
        let has_mu_in_mro = mro.iter().any(|name| name == "Mu");
        if class_name != "Mu" && !has_any_in_mro && !has_mu_in_mro {
            mro.push("Any".to_string());
        }
        if !has_mu_in_mro {
            mro.push("Mu".to_string());
        }
        mro
    }

    /// Turn an MRO name list (from [`Self::classhow_mro_names`] /
    /// [`Self::classhow_mro_unhidden_names`]) into `Value`s, one per level.
    ///
    /// A level whose name is ALSO a registered role is only possible when a
    /// role was punned into a class and used as an `is` parent (`class C is
    /// SomeRole { }` — a plain `does`-composed role never becomes a bare MRO
    /// entry, see `classhow_mro_unhidden_names`'s doc comment). That level
    /// resolves to the same composition-keyed type object `SomeRole.^pun`
    /// returns ([`Self::punned_role_type_object`]), not a bare `Package`, so
    /// an `is-deeply`/`eqv` comparison against a `.^pun` RHS holds
    /// (`roast/6.c/S12-class/mro-6c.t`). An ordinary class level is
    /// unaffected.
    pub(super) fn mro_names_to_values(
        &mut self,
        names: Vec<String>,
    ) -> Result<Vec<Value>, RuntimeError> {
        names
            .into_iter()
            .map(|name| {
                if self.types.registry().roles.contains_key(&name) {
                    self.punned_role_type_object(&name)
                } else if let Some(role) = crate::runtime::role_plain_pun::plain_role_pun_source(&name)
                    && self.types.registry().roles.contains_key(role)
                {
                    // The pun an `is R` parent inherits (#20633) is listed as
                    // `R.^pun`, the value `R.new.WHAT` is too.
                    // TODO: one pun representation -- `R.^pun`/`R.new` build a
                    // role-marked type object while `R.m` and `is R` use the
                    // `R\0pun` class; listing the latter as the former only
                    // keeps identity in `.^mro` (see #20789).
                    self.punned_role_type_object(role)
                } else {
                    Ok(Value::package(Symbol::intern(&name)))
                }
            })
            .collect()
    }

    /// Build MRO with roles interleaved (for :roles or :concretizations).
    /// For each class in the MRO, insert its composed roles right after it.
    /// For :roles mode, use base role names. For :concretizations, the types those
    /// roles have in the class (`role_concretizations`).
    pub(super) fn classhow_mro_with_roles(
        &mut self,
        invocant: &Value,
        concretizations: bool,
    ) -> Result<Vec<Value>, RuntimeError> {
        let class_name = self.mop_receiver_owner(invocant);
        let base_mro = self.classhow_mro_names(invocant);
        let mut result: Vec<Value> = Vec::new();
        let mut seen: HashSet<String> = HashSet::new();

        for (index, entry) in base_mro.iter().enumerate() {
            if index == 0 && is_role_mixed_type(invocant) {
                result.push(self.dispatch_what(invocant, Vec::new())?);
                if let ValueView::Mixin(_, mixins) = invocant.view() {
                    for role in
                        crate::value::types::mixin_roles_applied_last_first(mixins, &class_name)
                    {
                        // A base class may compose the same role. Rakudo lists
                        // it once at each MRO level, so leave the base level's
                        // ordinary `seen` accounting untouched here.
                        result.push(if concretizations {
                            self.role_concretization(&format!("{class_name}+{{{role}}}"), &role)
                        } else {
                            Value::package(Symbol::intern(&role))
                        });
                    }
                }
                continue;
            }
            // Check if this entry is a role (in the parents list because of `does`)
            let base_entry = entry
                .split_once('[')
                .map(|(b, _)| b)
                .unwrap_or(entry.as_str());
            if self.types.registry().roles.contains_key(base_entry)
                && entry != "Any"
                && entry != "Mu"
                && entry != &class_name
            {
                // This is a role in the class's parent list - include it with base name
                if seen.insert(base_entry.to_string()) {
                    result.push(Value::package(Symbol::intern(base_entry)));
                    // Also add the role's parent classes that aren't already in base MRO
                    self.add_role_parents_to_mro(base_entry, &base_mro, &mut result, &mut seen);
                }
            } else {
                // This is a class
                if seen.insert(entry.clone()) {
                    result.push(Value::package(Symbol::intern(entry)));
                    // Insert composed roles for this class
                    // A built-in whose roles are recorded only in the type
                    // catalog (`Promise`, `Date`, ...) answers from there, as
                    // `.^roles` already does.
                    // `Array`, `Hash` and `Slip` compose none of their own: a
                    // `List` and a `Map` bring them.
                    let composed = if matches!(entry.as_str(), "Array" | "Hash" | "Slip") {
                        Vec::new()
                    } else {
                        self.types
                            .registry()
                            .class_composed_roles
                            .get(entry)
                            .cloned()
                            .filter(|roles| !roles.is_empty())
                            .unwrap_or_else(|| self.catalog_roles(entry))
                    };
                    // Rakudo lists a role once at each MRO level that composes
                    // it: `D does R; ($d but R).^mro(:roles)` is
                    // `D+{R},R,D,R,Any,Mu` (#17890).
                    for role in self.merged_role_line(entry, &composed) {
                        result.push(if concretizations {
                            let spelled = self.composed_role_spelled(entry, &role);
                            self.role_concretization(entry, spelled.as_deref().unwrap_or(&role))
                        } else {
                            Value::package(Symbol::intern(&role))
                        });
                        seen.insert(role);
                    }
                }
            }
        }
        Ok(result)
    }

    /// The roles of one MRO level, in the order `.^mro(:roles)` lists them:
    /// the lines of the roles `composed` names, each followed by the roles it
    /// does itself, merged as C3 merges the lines of parent classes (`role D
    /// does B does C`, both doing `A`: `D B C A`). Roles that no such order
    /// fits are listed as they are reached.
    // Cost: O(n * k), n = roles of all the lines, k = `composed.len()`; each
    // role is merged once for each role that does it.
    pub(crate) fn merged_role_line(&self, owner: &str, composed: &[String]) -> Vec<String> {
        let mut lines: Vec<Vec<String>> = Vec::with_capacity(composed.len());
        for role in composed {
            let base = role.split_once('[').map_or(role.as_str(), |(base, _)| base);
            if lines.iter().any(|line| line.first().is_some_and(|first| first == base)) {
                continue;
            }
            let parents: Vec<String> = {
                let registry = self.types.registry();
                registry
                    .role_parents
                    .get(base)
                    .into_iter()
                    .flatten()
                    .map(|parent| parent.split_once('[').map_or(parent.as_str(), |(b, _)| b))
                    .filter(|parent| *parent != base && registry.roles.contains_key(*parent))
                    .map(str::to_string)
                    .collect()
            };
            let mut line = vec![base.to_string()];
            line.extend(self.merged_role_line(base, &parents));
            lines.push(line);
        }
        match crate::runtime::registry::Registry::c3_merge(owner, lines.clone()) {
            Ok(merged) => merged.into_iter().skip(1).collect(),
            Err(_) => {
                let mut seen = HashSet::new();
                lines
                    .into_iter()
                    .flatten()
                    .filter(|role| seen.insert(role.clone()))
                    .collect()
            }
        }
    }

    /// Add a role's parent roles/classes to the MRO result.
    pub(super) fn add_role_parents_to_mro(
        &self,
        role_name: &str,
        _base_mro: &[String],
        result: &mut Vec<Value>,
        seen: &mut HashSet<String>,
    ) {
        if let Some(parents) = self.types.registry().role_parents.get(role_name) {
            for parent in parents {
                let base = parent
                    .split_once('[')
                    .map(|(b, _)| b)
                    .unwrap_or(parent.as_str());
                if self.types.registry().roles.contains_key(base) && seen.insert(base.to_string()) {
                    result.push(Value::package(Symbol::intern(base)));
                    self.add_role_parents_to_mro(base, _base_mro, result, seen);
                }
                // Parent classes from roles are handled by the class MRO
            }
        }
    }

    /// Filter MRO to remove hidden classes and their associated roles.
    pub(super) fn filter_mro_unhidden(&mut self, invocant: &Value, mro: Vec<Value>) -> Vec<Value> {
        let class_name = self.mop_receiver_owner(invocant);
        // Collect hidden parent names for this class
        let hidden_parents: rustc_hash::FxHashSet<String> = self
            .types.registry()
            .hidden_defer_parents
            .get(&class_name)
            .cloned()
            .unwrap_or_default();
        // Also collect classes marked `is hidden`
        let mut hidden_set: HashSet<String> = HashSet::new();
        for hp in &hidden_parents {
            hidden_set.insert(hp.clone());
        }
        for hc in &self.types.registry().hidden_classes {
            hidden_set.insert(hc.clone());
        }
        if hidden_set.is_empty() {
            return mro;
        }
        fn base(full: &str) -> &str {
            full.split_once('[').map_or(full, |(base, _)| base)
        }
        let is_hidden =
            |name: &str| hidden_set.contains(name) || hidden_set.iter().any(|h| base(h) == name);
        // A role stands behind the class that composes it, and is left out
        // with that class only: `C1 hides C0 does R0` keeps its own R0.
        let classes = self.classhow_mro_names_without_does_roles(invocant);
        let mut next_class = 0;
        let mut class_kept = true;
        mro.into_iter()
            .filter(|v| {
                let ValueView::Package(name) = v.view() else {
                    return true;
                };
                let name = name.as_str();
                if let Some(at) = classes[next_class..].iter().position(|c| base(c) == name) {
                    next_class += at + 1;
                    class_kept = !is_hidden(name);
                    return class_kept;
                }
                class_kept && !is_hidden(name)
            })
            .collect()
    }

    /// [`Self::classhow_mro_names`] with the purely-`does`-composed roles
    /// dropped — what `.^mro` itself answers.
    ///
    /// mutsu keeps composed roles in a class's `parents`, because that list IS
    /// the method-resolution walk: a role's methods are found by walking it.
    /// Rakudo composes them INTO the class instead, so its MRO does not need
    /// them and does not list them — `class K does R2 {}` gives `K, Any, Mu`
    /// there, and the roles are reachable only through the `:roles` adverb
    /// (`K.^mro(:roles)` is `K, R2, Any, Mu`, which is exactly what mutsu's
    /// plain `.^mro` was returning). So this is not a filter that makes
    /// introspection disagree with dispatch behind rakudo's back: the split is
    /// rakudo's own, and the adverb is how it exposes the other half.
    ///
    /// An `is Role` PUN stays, in rakudo and here: `class C is R {}` is
    /// `C, R, Any, Mu` in both. Only the pure-`does` compositions are dropped,
    /// which is precisely what `class_does_only_roles` records — the same
    /// source [`Self::classhow_mro_unhidden_names`] has always used for the
    /// same distinction.
    pub(super) fn classhow_mro_names_without_does_roles(
        &mut self,
        invocant: &Value,
    ) -> Vec<String> {
        let mro = self.classhow_mro_names(invocant);
        let mut composed: HashSet<String> = HashSet::new();
        for cls in &mro {
            if let Some(roles) = self.types.registry().class_does_only_roles.get(cls) {
                for r in roles {
                    composed.insert(r.clone());
                }
            }
        }
        if composed.is_empty() {
            return mro;
        }
        mro.into_iter()
            .filter(|name| !composed.contains(name))
            .collect()
    }

    /// MRO without hidden classes (no roles)
    pub(super) fn classhow_mro_unhidden_names(&mut self, invocant: &Value) -> Vec<String> {
        let mro = self.classhow_mro_names(invocant);
        let mut hidden_set: HashSet<String> = HashSet::new();
        // `hides P` is recorded per-declaring-class in `hidden_defer_parents`, so a
        // parent hidden by an ANCESTOR (`class C3 hides C2; class C4 is C3`) must
        // still be filtered from `C4.^mro_unhidden`. Aggregate the hidden-parent
        // sets of every class along the MRO, not just the invocant's.
        for cls in &mro {
            if let Some(hps) = self.types.registry().hidden_defer_parents.get(cls) {
                for hp in hps {
                    hidden_set.insert(hp.clone());
                }
            }
            // A `does`-composed role contributes methods but is NOT an MRO entry in
            // Rakudo's `.^mro_unhidden` (unlike an `is Role` pun, which stays). mutsu
            // keeps composed roles in `parents` for introspection, so drop the
            // pure-`does` ones (tracked in `class_does_only_roles`); `is Role` puns
            // are not recorded there.
            if let Some(roles) = self.types.registry().class_does_only_roles.get(cls) {
                for r in roles {
                    hidden_set.insert(r.clone());
                }
            }
        }
        for hc in &self.types.registry().hidden_classes {
            hidden_set.insert(hc.clone());
        }
        if hidden_set.is_empty() {
            return mro;
        }
        mro.into_iter()
            .filter(|name| !hidden_set.contains(name))
            .collect()
    }
}

pub(super) fn is_role_mixed_type(invocant: &Value) -> bool {
    let ValueView::Mixin(inner, mixins) = invocant.view() else {
        return false;
    };
    let base = crate::value::what_type_name(inner.as_ref());
    crate::value::types::role_mixin_suffix_excluding(mixins, &base).is_some()
}
