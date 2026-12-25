//! The user `is` traits of a `regex`, `token` or `rule` declaration (#23411).

use super::*;
use crate::ast::Expr;
use crate::symbol::Symbol;
use std::hash::{Hash, Hasher};

/// A declaration whose traits are to run.
pub(crate) struct TraitedRegex<'a> {
    pub(crate) name: &'a str,
    pub(crate) param_defs: &'a [ParamDef],
    pub(crate) body: &'a [Stmt],
    pub(crate) source_line: Option<i64>,
    pub(crate) traits: &'a [(String, Option<Expr>)],
}

impl Interpreter {
    /// Hand each user trait of a regex just registered in the current package
    /// to `trait_mod:<is>`. Rakudo does so once, while it compiles the
    /// declaration: a routine that is entered again, or a role composed into
    /// a second grammar, does not run them again. Such a registration gets the
    /// roles the traits mixed into the first.
    // Cost: O(1) without traits; else O(b + t * c), b = size of the body,
    // t = traits, c = `trait_mod:<is>` candidates.
    pub(crate) fn apply_regex_is_traits(&mut self, decl: TraitedRegex<'_>) -> Result<(), RuntimeError> {
        if !decl.traits.iter().any(|(name, _)| super::unknown_traits::is_user_routine_trait(name)) {
            return Ok(());
        }
        let package = self.current_package();
        let owner = self
            .composing_role_body(&package)
            .unwrap_or_else(|| Symbol::intern(&package));
        let mut hasher = rustc_hash::FxHasher::default();
        (owner.as_str(), decl.name, decl.source_line, self.current_unit).hash(&mut hasher);
        format!("{:?}", decl.body).hash(&mut hasher);
        let declaration = hasher.finish();
        let regex = if crate::qualified::is_global_package(self.current_package_sym()) {
            self.resolve_code_var(decl.name)
        } else {
            let file = self.current_source_file();
            self.make_native_method_object_ex_loc(
                decl.name,
                &package,
                true,
                decl.source_line,
                file,
                Some(decl.param_defs),
            )
        };
        let cell = self.declaration_cell_of(&regex);
        if let Some(first) = self.dispatch.traited_regexes_run.get(&declaration) {
            if let (Some(first), Some(cell)) = (first, &cell)
                && !first.same(cell)
                && let Some(roles) = first.get()
            {
                cell.set(roles);
                cell.set_layers(first.layers());
            }
            return Ok(());
        }
        crate::runtime::cow_table_mut(&mut self.dispatch.traited_regexes_run)
            .insert(declaration, cell);
        let saved_package = self.bind_trait_package(&package);
        let result = self.run_regex_is_traits(&regex, decl.traits);
        self.restore_trait_package(saved_package);
        result
    }

    // Cost: O(t * c), t = traits, c = `trait_mod:<is>` candidates.
    fn run_regex_is_traits(
        &mut self,
        regex: &Value,
        traits: &[(String, Option<Expr>)],
    ) -> Result<(), RuntimeError> {
        for (name, argument) in traits {
            if !super::unknown_traits::is_user_routine_trait(name) {
                continue;
            }
            let argument = match argument {
                Some(expr) => self.eval_block_value(&[Stmt::Expr(expr.clone())])?,
                None => Value::TRUE,
            };
            let unknown = || super::unknown_traits::unknown_trait_error("is", name, "regex");
            if !self.has_registry_or_lexical_trait_mod("trait_mod:<is>")
                && !self.has_trait_mod_handler("trait_mod:<is>")
            {
                return Err(unknown());
            }
            let args = vec![regex.clone(), Value::pair(name.clone(), argument)];
            match self.call_trait_mod_lexical_first("trait_mod:<is>", args) {
                Err(e) if e.is_multi_no_match() || Self::is_trait_mod_no_candidate(&e) => {
                    return Err(unknown());
                }
                result => result?,
            };
        }
        Ok(())
    }
}
