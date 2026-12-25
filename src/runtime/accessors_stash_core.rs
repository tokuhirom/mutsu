//! Single-key reads of the `CORE::` / `SETTING::` stash and of the
//! per-revision `CORE::v6c` / `CORE::v6d` / `CORE::v6e` packages, answered
//! without materializing the whole core stash (#17698, #17776).
//!
//! The whole `CORE::` build (`package_stash_value_with`) lists one `&name`
//! entry per built-in routine; that is ~1000 `&name` resolutions plus a
//! `user_declares_routine` probe each, and a program that only wants
//! `CORE::{$rev}` (Rakudo-Type-Introspection reads
//! `CORE::{$rev}.WHO{$type}` for every type it inspects) paid all of it per
//! access. Everything a keyed read can observe is decided by the key alone:
//! the build holds exactly the `&name` entries, and the stash's `AT-KEY`
//! resolves every other core symbol (`v6c`, ...) lazily.
use super::*;

impl Interpreter {
    /// The one entry `package_stash_value(package_name)` holds under `key`
    /// for `CORE` / `SETTING`, or `None` when that build would hold none.
    ///
    /// The build lists `&name` for every built-in routine the program does
    /// not itself declare; a core type or term is answered here too, and the
    /// others (`CORE::<v6c>`) by the stash's lazy `AT-KEY`.
    // Cost: O(1) for a non-`&` key; O(log n), n = rakudo's core sub names, for
    // a name that is not a built-in;
    // otherwise one `user_declares_routine` probe plus one `&name` resolution.
    pub(super) fn core_stash_member(&self, package_name: &str, key: &str) -> Option<Value> {
        if key == "$_" {
            // The setting's own topic, which only a program that names it sets.
            let topic = self
                .env
                .get("CORE::_")
                .cloned()
                .or_else(|| self.get_our_var("CORE::_"))
                .map(|topic| topic.deref_container());
            return Some(topic.unwrap_or_else(|| Value::package(crate::sym!("Any"))));
        }
        let Some(bare) = key.strip_prefix('&') else {
            // `CORE::<IO>`, `CORE::<True>`: what the bareword `CORE::True` is.
            return self.core_setting_symbol(key);
        };
        if self
            .lexicals
            .our_table()
            .core_routine_bound(crate::qualified::known_symbol(bare))
            && let Some(bound) = self.get_our_var(&format!("&CORE::{bare}"))
        {
            return Some(bound);
        }
        if !crate::runtime::setting_routine_names::is_setting_routine(bare)
            || self.user_declares_routine(bare)
        {
            return None;
        }
        let value =
            self.resolve_code_var(crate::qualified::qualified_text(package_name, bare).as_str());
        (!value.is_nil()).then_some(value)
    }
}
