//! Keyed assignment into a named package's stash: `Foo::{'&bar'} = sub {...}`,
//! `Foo::<&bar> := &f`, and above all the re-export idiom
//!
//! ```raku
//! my package EXPORT::DEFAULT { }
//! BEGIN for <&tags &bash> { EXPORT::DEFAULT::{$_} = ::($_) }
//! ```
//!
//! (`Sparrow6::DSL` re-exports its helper subs this way). The generic
//! index-assign writes into the throwaway hash `GetPseudoStash` builds, so a
//! routine stored there never became callable as `Foo::bar` nor exported.
use super::*;

impl Interpreter {
    /// Whether a store under `key` through a stash value goes to the package:
    /// a plain symbol's key, or one the stash holds as written.
    // Cost: O(|key|).
    pub(super) fn is_stash_entry_key(key: &str) -> bool {
        !crate::qualified::is_qualified_str(key) || crate::qualified::is_literal_stash_key(key)
    }

    /// Store `val` under `key` in the stash of the package the constant
    /// `stash_name_idx` names (`Foo::`).
    ///
    /// A `&`-sigiled key installs the routine as that package's symbol -- the
    /// same slot `our &bar := ...` inside `package Foo` writes -- and, when
    /// the package is the loading module's `EXPORT::<tag>` stash, records it
    /// as one of that module's exports. Every other key keeps the generic
    /// index-assign it always had. (A literal `$` key, `Foo::<$x> = 42`, never
    /// reaches here: the compiler routes it through the `$Foo::x` assignment.)
    // Cost: O(m + k·p + c·log c), m = key bytes, k = registry keys sharing the name's base name,
    // p = enclosing packages, c = the multi's candidates (sorted); amortized over the base-name
    // key index's shared refill pass (`runtime::fn_keys_index`).
    pub(super) fn index_assign_named_package_stash(
        &mut self,
        code: &CompiledCode,
        stash_name_idx: u32,
        key: Value,
        val: Value,
    ) -> Result<(), RuntimeError> {
        let raw_key = key.to_string_value();
        let stash_name = crate::vm::vm_value_helpers::const_str(code, stash_name_idx);
        let package = Self::normalize_stash_package(stash_name);
        // `UNIT::EXPORT::<tag> := Other::EXPORT::<tag2>` re-exports a whole tag.
        if !package.is_empty()
            && (package == "EXPORT" || package.ends_with("::EXPORT"))
            && !raw_key.is_empty()
            && !raw_key.starts_with(['&', '$', '@', '%'])
        {
            let (bound, _) = Self::unwrap_bind_index_value(val.clone());
            if let Some((src_module, src_tag)) = Self::export_stash_source(&bound) {
                self.reexport_module_tag(&raw_key, &src_module, &src_tag);
                self.stack.push(bound);
                return Ok(());
            }
        }
        if crate::qualified::is_literal_stash_key(&raw_key)
            && !matches!(package.as_str(), "CORE" | "SETTING" | "PROCESS")
        {
            let (val, _) = Self::unwrap_bind_index_value(val);
            // `T::` names a lexical `my class T` by its storage name.
            let target = self
                .named_pseudo_stash_target(stash_name)
                .unwrap_or(package);
            self.bind_package_stash_entry(&target, &raw_key, &val);
            self.stack.push(val);
            return Ok(());
        }
        let Some(bare) = raw_key.strip_prefix('&').filter(|_| !package.is_empty()) else {
            self.push_pseudo_stash_for_key(code, stash_name_idx, &key)?;
            self.stack.push(key);
            self.stack.push(val);
            return self.exec_index_assign_generic_op(code, false);
        };
        let (val, _) = Self::unwrap_bind_index_value(val);
        // The setting holds a routine bound into it under its own key, which
        // the calls of the name consult; it declares nothing in the program.
        if package != "CORE" {
            self.register_package_code_alias(package.clone(), bare, &val);
        }
        self.publish_package_stash_symbol(package, "&", bare, &val);
        self.stack.push(val);
        Ok(())
    }
}
