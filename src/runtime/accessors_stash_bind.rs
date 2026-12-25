//! Binding a symbol into a package stash under its qualified name: the
//! package half of `Stash.BIND-KEY` (`Interpreter::bind_stash_key`), shared
//! with merging a unit's `GLOBALish` stash into `GLOBAL` (#21291).

use super::*;

impl Interpreter {
    /// Install `binding` under `raw_key` of the package stash `package`: the
    /// symbol's fully-qualified environment / `our` name, and the export
    /// bookkeeping when the package is an export tag.
    // Cost: O(n), n = the qualified name's length, plus the export tables'
    // copy-on-write.
    pub(crate) fn bind_package_stash_entry(&mut self, package: &str, raw_key: &str, binding: &Value) {
        let binding = binding.clone();
        if crate::qualified::is_literal_stash_key(raw_key) {
            self.lexicals.our_table_set_literal_member(
                &Self::normalize_stash_package(package),
                raw_key,
                binding,
            );
            return;
        }
        {
            let package = Self::normalize_stash_package(package);
            let (sigil, bare) = match raw_key.chars().next() {
                Some(sigil @ ('$' | '@' | '%' | '&')) => (Some(sigil), &raw_key[1..]),
                _ => (None, raw_key),
            };
            let qualified = Self::qualify_stash_name(&package, bare);
            let env_name = match sigil {
                Some('$') | None => qualified,
                Some(sigil) => format!("{sigil}{qualified}"),
            };
            let env_sym = Symbol::intern(&env_name);
            if sigil.is_none() {
                // An unsigiled key is the stash entry itself, not a `$` scalar.
                self.lexicals.our_table_mark_term(env_sym, true);
            } else if sigil == Some('$') {
                // `$Baz` is stored as `Pkg::Baz`; record that it is the scalar
                // and not a term of that spelling (#17364).
                self.lexicals.our_table_mark_term(env_sym, false);
            }
            self.env_mut().insert(env_name.clone(), binding.clone());
            self.set_our_var_exact(env_name, binding.clone());
            // A routine bound into a module's own export stash
            // (`OUR.WHO.BIND-KEY: .key, .value for Other::` inside `package
            // EXPORT::MANDATORY`) is one of its exports, as for `OUR::{'&name'}
            // := &name`.
            if sigil == Some('&') {
                self.publish_our_pseudo_stash_symbol(&format!("&OUR::{bare}"), &binding);
                // A routine bound into an export tag's stash through its
                // `.WHO` (`$WHO<DEFAULT>.WHO<&foo> := ...`, CompUnit::Util's
                // `set-unit('EXPORT::DEFAULT::&foo', ...)`) is also an export of
                // that tag, as `EXPORT::DEFAULT::<&foo> := ...` makes it (#15371).
                if Self::export_stash_tag(&package).is_some() {
                    self.publish_package_stash_symbol(package.clone(), "&", bare, &binding);
                }
            } else if Self::export_stash_tag(&package).is_some() {
                // A type or variable copied across (`ANN`, `$var`) is an export
                // of the module just the same.
                let sigil = match sigil {
                    Some(sigil @ ('@' | '%')) => sigil.to_string(),
                    _ => String::new(),
                };
                self.publish_package_stash_symbol(package.clone(), &sigil, bare, &binding);
            }
        }
    }

    /// The entries of a `Stash` value: those its bindings materialized
    /// (`symbols`), then those a `Stash.new` holds in its hash storage
    /// (`$unit<Name> := ...` on a stash a program built).
    // Cost: O(s), s = the stash's entries.
    pub(crate) fn stash_entries(stash: &Value) -> Vec<(String, Value)> {
        let ValueView::Instance { attributes, .. } = stash.view() else {
            return Vec::new();
        };
        let attrs = attributes.as_map();
        let mut entries = Vec::new();
        for key in ["symbols", super::instance_backing::InstanceBacking::Hash.attr()] {
            if let Some(ValueView::Hash(map)) = attrs.get(key).map(|v| v.deref_container()).as_ref().map(Value::view) {
                entries.extend(map.iter().map(|(k, v)| (k.to_string(), v.clone())));
            }
        }
        entries
    }
}
