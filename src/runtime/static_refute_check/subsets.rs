//! A parameter typed by a `subset` of the unit is judged, and shown, by what
//! the subset is made of: `P $n` with `subset P of Int` is an
//! `Int $n where { ... }` (#24636).

use std::borrow::Cow;

use crate::ast::{Expr, ParamDef};

use super::rules::Rules;
use super::{Declared, Survey};

impl<'ast> Survey<'ast> {
    /// `candidates` with their subset types spelled out; a `proto` and a core
    /// routine are judged as they are.
    // Cost: O(1) for a unit without a `subset`, else O(c * p), c = candidates,
    // p = parameters.
    pub(super) fn spell_subsets<'a>(
        &self,
        rules: Rules,
        candidates: &'a [Declared<'ast>],
    ) -> Cow<'a, [Declared<'ast>]> {
        if self.subsets.is_empty() || !matches!(rules, Rules::Only | Rules::Multi) {
            return Cow::Borrowed(candidates);
        }
        let spelled = candidates.iter().map(|declared| {
            let mut declared = declared.clone();
            if declared.params.iter().any(|param| self.subset_of(param).is_some()) {
                for param in declared.params.to_mut() {
                    self.spell(param);
                }
            }
            declared
        });
        Cow::Owned(spelled.collect())
    }

    /// The subset that types the scalar parameter `param`. A name declared
    /// twice may be another type where the routine is declared.
    // Cost: O(1).
    fn subset_of(&self, param: &ParamDef) -> Option<&'ast str> {
        let ty = param.type_constraint.as_deref()?;
        if param.name.is_empty() || param.name.starts_with(['@', '%', '&', '_']) {
            return None;
        }
        self.base_of(ty)
    }

    /// The base type of the subset `name`.
    // Cost: O(1).
    fn base_of(&self, name: &str) -> Option<&'ast str> {
        let base = self.subsets.get(name)?;
        (self.decls.get(name) == Some(&1)).then_some(base)
    }

    /// The class or role the type `name` is made of: itself, unless it is a
    /// subset of the unit.
    // Cost: O(d), d = subsets between the type and its class.
    pub(super) fn nominal_type(&self, name: &'ast str) -> &'ast str {
        let mut base = name;
        for _ in 0..self.subsets.len() {
            match self.base_of(base) {
                Some(next) => base = next,
                None => break,
            }
        }
        [":D", ":U", ":_"]
            .iter()
            .find_map(|smiley| base.strip_suffix(smiley))
            .unwrap_or(base)
    }

    // Cost: O(d), d = subsets between the parameter's type and its class.
    fn spell(&self, param: &mut ParamDef) {
        let Some(base) = self.subset_of(param) else {
            return;
        };
        let base = self.nominal_type(base);
        param.type_constraint = (base != "Any").then(|| base.to_string());
        param
            .where_constraint
            .get_or_insert_with(|| Box::new(Expr::Whatever));
    }
}
