//! Seed an EVAL's parser with routines visible in its caller's package.

use crate::qualified::{is_global_package, last_segment, package_ancestors, split_qualified};
use crate::runtime::Interpreter;

impl Interpreter {
    /// Preserve caller routine parsing without exposing a loaded module's
    /// private short names as declarations in a later EVAL.
    // Cost: O(F * d + E), F = registered routines, d = caller package depth,
    // E = environment entries; plus O(N) lookups of the N names in a set of
    // the visible enum keys, if there are any.
    pub(crate) fn collect_eval_user_sub_names(&self) -> Vec<String> {
        let package = self.current_package_sym();
        let method_package = self.types.method_class_stack_top_sym();
        let mut names = Vec::new();
        for key in self.types.routines().functions.keys_including_pending() {
            if let Some((owner, _)) = split_qualified(*key)
                && !is_global_package(owner)
                && !package_ancestors(package).any(|ancestor| ancestor == owner)
                && !method_package.is_some_and(|class| {
                    package_ancestors(class).any(|ancestor| ancestor == owner)
                })
            {
                continue;
            }
            // Multi candidate keys carry `/arity...`; only their routine
            // name belongs in the parser's declaration preseed.
            let short = last_segment(*key).as_str();
            let short = short.split('/').next().unwrap_or(short);
            if !short.is_empty() && !short.contains(':') {
                names.push(short.to_string());
            }
        }
        // Lexical callable variables are visible independently of registry
        // ownership, including aliases imported into the caller's scope.
        for key in self.env.keys() {
            let text = key.resolve();
            if let Some(bare) = text.strip_prefix('&')
                && !bare.is_empty()
                && !bare.contains(':')
            {
                names.push(bare.to_string());
            }
        }
        // A word is read as an enum key before a sub of its name.
        let keys = self.visible_enum_keys();
        if !keys.is_empty() {
            names.retain(|name| !keys.contains(name));
        }
        names
    }
}
