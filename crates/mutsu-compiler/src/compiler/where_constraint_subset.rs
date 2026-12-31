//! The type of a variable declared with an inline `where`.

use super::*;

impl Compiler {
    /// An inline `where` constraint on a scalar/sigilless variable (e.g. `my
    /// $x where * > 0`, `my Int $n where { $_ %% 2 }`, `my $v where
    /// &predicate`) is desugared into an anonymous subset whose base is the
    /// declared type (or `Any`) and whose predicate is the `where` expression:
    /// declares it here and answers its name. Reusing the subset machinery
    /// means the type-constraint enforcement (TypeCheck on init and on every
    /// assignment) checks the predicate for free. The clause of an `@` or `%`
    /// variable is about its elements (`my Int @a where * > 1` is an
    /// `Array[<anon>]`), so the subset is their type; a key type stays
    /// (`my %h{Str} where ...`). Native elements keep their storage and have no
    /// subset (`None`): rakudo refuses the clause there.
    // Cost: O(w), w = the size of the `where` expression.
    pub(super) fn where_constraint_subset(
        &mut self,
        name: &str,
        where_constraint: Option<&Expr>,
        type_constraint: &Option<String>,
    ) -> Option<String> {
        let predicate = where_constraint?;
        let (base, key) = match type_constraint.as_deref() {
            Some(declared) if name.starts_with(['@', '%']) => {
                let at = match name.starts_with('%') && declared.ends_with('}') {
                    true => declared.find('{').unwrap_or(declared.len()),
                    false => declared.len(),
                };
                let (base, key) = declared.split_at(at);
                if crate::native_types::is_native_type_name(base) {
                    return None;
                }
                (Some(base), key)
            }
            declared => (declared, ""),
        };
        let anon = format!("__mutsu_anon_subset_{}", self.tmp_counter);
        self.tmp_counter += 1;
        let subset_stmt = Stmt::SubsetDecl {
            spans: Default::default(),
            name: Symbol::intern(&anon),
            base_is_explicit: base.is_some(),
            base: base.unwrap_or("Any").to_string(),
            predicate: Some(predicate.clone()),
            version: String::new(),
            is_export: false,
            export_tags: Vec::new(),
            custom_traits: Vec::new(),
            // Anonymous where-subsets are internal; never
            // alias them under the enclosing package.
            is_my: true,
            // The generated name is already unique per site.
            decl_id: 0,
        };
        self.emit_register_subset(subset_stmt, false, false);
        Some(anon + key)
    }
}
