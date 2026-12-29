//! Resolving an enum type's source spelling to its registry key.
//!
//! A package-scoped enum is registered under its package-qualified identity
//! (`module A { enum E <x> }` is `A::E`, see
//! [`Interpreter::enum_registry_key`]), so a lookup by the spelling the source
//! wrote -- a type constraint `E`, a coercion call `E(1)` -- has to resolve
//! that spelling first, the way a bareword term does (#9654).

use super::*;

/// The key of the `my enum` type object `value`, when it has one of its own
/// site ([`crate::runtime::type_state::TypeState::enum_storage_key`]).
// Cost: O(n), n = length of the type's name.
fn site_enum_key(value: &Value) -> Option<String> {
    match value.view() {
        ValueView::Package(sym) => {
            let key = sym.as_str();
            (key.contains('\u{0}') && crate::value::enum_display_name(key).is_some())
                .then(|| key.to_string())
        }
        _ => None,
    }
}

impl crate::runtime::type_state::TypeState {
    /// The registry key of the enum declared at site `decl_id` whose
    /// package-qualified name is `base`: the name itself, or, for a `my enum`
    /// whose name another declaration's type holds already, a key of its own
    /// site (`E\u{0}<decl_id>`, like a `my class`), so that it neither
    /// replaces that type nor counts as it (#23541). A core type's name is
    /// always taken: `{ my enum Str ... }` must leave `Str` alone (#24384).
    // Cost: O(n) for a `my enum`, n = length of the name; hash probes.
    pub(crate) fn enum_storage_key(&self, base: String, is_my: bool, decl_id: u64) -> String {
        if !is_my || decl_id == 0 || base.is_empty() {
            return base;
        }
        format!("{base}\u{0}{decl_id}")
    }

    /// Record that the `my enum` registered under `key` is declared at
    /// `decl_id`, or that `key` is a package's enum again.
    // Cost: O(1) amortized; writes nothing when it is recorded already.
    pub(crate) fn note_enum_site(&mut self, key: &str, is_my: bool, decl_id: u64) {
        // A stash asks by the name a package's symbol would have.
        let key = key.split_once('\u{0}').map_or(key, |(name, _)| name);
        let site = (is_my && decl_id != 0).then_some(decl_id);
        if self.registry().enum_sites.get(key).copied() == site
            // The package's own enum of the name is what a stash lists.
            || (site.is_some() && self.registry().enum_types.contains_key(key))
        {
            return;
        }
        match site {
            Some(site) => {
                self.registry_mut().enum_sites.insert(key.to_string(), site);
            }
            None => {
                self.registry_mut().enum_sites.remove(key);
            }
        }
    }
}

impl Interpreter {
    /// The `enum_types` key the enum spelled `name` resolves to here: the name
    /// itself when an enum is registered under it, else the type its lexical
    /// or imported binding names, else the one the current package chain
    /// holds. `None` when `name` names no enum.
    // Cost: O(d) hash probes, d = depth of the current package chain.
    pub(crate) fn resolve_enum_type_key(&self, name: &str) -> Option<String> {
        // A `my enum` beside another type of its name goes by its site-specific
        // key, which only the scope's binding of the name tells.
        let shadowed_by = Symbol::lookup(name).and_then(|head| {
            self.env.get_sym(head).and_then(site_enum_key).or_else(|| {
                if !crate::symbol::may_have_lexical_storage(head) {
                    return None;
                }
                // Not a plain read of the key: while parameters are bound, that
                // one sees the caller's scope, where the name may be imported.
                self.lexical_type_binding_sym(head)
                    .as_ref()
                    .and_then(site_enum_key)
            })
        });
        if shadowed_by.is_some() {
            return shadowed_by;
        }
        if self.types.registry().enum_types.contains_key(name) {
            return Some(name.to_string());
        }
        // `Symbol::lookup`, not `env.get`: this runs on every coercion to a
        // non-enum type (`Bool(Mu)` on each `Test` assertion), and a name that
        // was never interned cannot be an env key, so a miss must not intern.
        if let Some(ValueView::Package(sym)) = Symbol::lookup(name)
            .and_then(|key| self.env.get_sym(key))
            .map(Value::view)
        {
            let key = sym.resolve();
            if self.types.registry().enum_types.contains_key(key.as_str()) {
                return Some(key.to_string());
            }
        }
        // A module routine naming an enum by the short alias its module's own
        // `use` installed (`use A::Level; ... Level($n)`), after the load
        // restored the importer's env. `package_type_alias` answers `None` in
        // one probe for a name no package aliases.
        if let Some(target) = self.package_type_alias(name)
            && self.types.registry().enum_types.contains_key(target.as_str())
        {
            return Some(target);
        }
        // `my enum Pk::Endian` of the running code's own module, whose scope
        // the env does not show: a role of the module composed by another file
        // (Native::Packing).
        if crate::qualified::is_qualified_str(name)
            && let Some(sym) = Symbol::lookup(name)
            && let Some(key) = self.module.unit_lexical_type(self.current_unit, sym)
            && self.types.registry().enum_types.contains_key(key.as_str())
        {
            return Some(key.resolve());
        }
        // Only a package-scoped enum lives under a qualified key, so the
        // package-chain probe (which interns) runs only for a name one was
        // declared under -- this is reached on every unresolved call.
        if !crate::value::is_package_enum_declared_name(name) {
            return None;
        }
        self.resolve_type_in_current_package(name)
            .filter(|key| self.types.registry().enum_types.contains_key(key.as_str()))
    }

    /// The MRO of the base type the enum `name` inherits from, as Rakudo
    /// builds it (`enum E <a b>` is `(E Int Cool Any Mu)`): the catalog chain
    /// of its first value's type. `None` when `name` names no enum, or its base
    /// type has no catalog entry.
    // Cost: O(d) to resolve the key (see `resolve_enum_type_key`), plus one
    // catalog lookup.
    pub(crate) fn enum_base_type_mro(&self, name: &str) -> Option<&'static [&'static str]> {
        let key = self.resolve_enum_type_key(name)?;
        let base: String = match &self.types.registry().enum_types.get(key.as_str())?.first()?.1 {
            EnumValue::Int(_) => "Int".to_string(),
            EnumValue::Str(_) => "Str".to_string(),
            EnumValue::Generic(value) => crate::value::what_type_name(value),
        };
        Some(crate::builtin_types::catalog::builtin_type_info(&base)?.mro)
    }
}
