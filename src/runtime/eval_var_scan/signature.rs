//! The parameters of a signature, declared from left to right.
//!
//! A parameter's default, `where` clause and shape see the parameter itself and
//! those to its left: `sub f($b = $a, $a = 1) { }` reads an undeclared `$a`
//! (#25534). The walk of the definitions declares them in that order; the AST
//! lists their names ahead of them as well, which declares nothing here.

use super::*;

impl UndeclaredVars<'_> {
    /// Runs `f` over a node whose parameters are `defs`.
    // Cost: O(p) besides `f`, p = parameters, nested ones included.
    pub(super) fn with_signature<'d>(
        &mut self,
        defs: impl IntoIterator<Item = &'d ParamDef>,
        f: impl FnOnce(&mut Self),
    ) {
        let mut names = HashSet::new();
        let mut pending: Vec<&ParamDef> = defs.into_iter().collect();
        while let Some(def) = pending.pop() {
            names.insert(declared_var_name(&def.name).to_string());
            let nested = [&def.sub_signature, &def.outer_sub_signature];
            pending.extend(nested.into_iter().flatten().flatten());
        }
        let outer = std::mem::replace(&mut self.defined_params, names);
        f(self);
        self.defined_params = outer;
    }
}
