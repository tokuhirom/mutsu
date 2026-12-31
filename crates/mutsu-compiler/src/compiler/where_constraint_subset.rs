//! The type of a variable declared with an inline `where`.

use super::*;

impl Compiler {
    /// An inline `where` constraint on a scalar/sigilless variable (e.g. `my
    /// $x where * > 0`, `my Int $n where { $_ %% 2 }`, `my $v where
    /// &predicate`) is desugared into an anonymous subset whose base is the
    /// declared type (or `Any`) and whose predicate is the `where` expression:
    /// declares it here and answers its name. Reusing the subset machinery
    /// means the type-constraint enforcement (TypeCheck on init and on every
    /// assignment) checks the predicate for free. Collection variables
    /// (`@`/`%`) are left untouched (`None`): a `where` there applies to the
    /// whole container, which we do not yet model this way.
    // Cost: O(w), w = the size of the `where` expression.
    pub(super) fn where_constraint_subset(
        &mut self,
        name: &str,
        where_constraint: Option<&Expr>,
        type_constraint: &Option<String>,
    ) -> Option<String> {
        let predicate = where_constraint.filter(|_| !name.starts_with(['@', '%']))?;
        let anon = format!("__mutsu_anon_subset_{}", self.tmp_counter);
        self.tmp_counter += 1;
        let subset_stmt = Stmt::SubsetDecl {
            spans: Default::default(),
            name: Symbol::intern(&anon),
            base_is_explicit: type_constraint.is_some(),
            base: type_constraint.clone().unwrap_or_else(|| "Any".to_string()),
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
        Some(anon)
    }
}
