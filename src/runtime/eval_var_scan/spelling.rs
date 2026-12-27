//! With or without its `$`: the syntax tree names both `my $x` and `my \x`
//! `x`, and so does it both `$x = 3` and `x = 3`.

use super::*;
use crate::ast::ConstantSigil;

/// The scalar names the unit has declared so far, by their spelling. A name
/// declared both ways, whatever the scopes, is not judged.
#[derive(Default)]
pub(super) struct ScalarSpellings {
    with_sigil: HashSet<String>,
    without_sigil: HashSet<String>,
    /// The terms that `my \x` and `constant x` declare.
    terms: HashSet<String>,
    /// The names that anything else declares: a parameter, an import, the
    /// alias of an attribute. Not all of them tell how they are spelled.
    others: HashSet<String>,
}

impl ScalarSpellings {
    /// Note what a `my`, `our`, `state` or `constant` declares.
    // Cost: O(l), l = length of the name.
    pub(super) fn note_declaration(&mut self, stmt: &Stmt) {
        if let Stmt::VarDecl {
            name,
            constant,
            marks,
            ..
        } = stmt
        {
            let bare = marks.sigilless_decl
                || marks.term != crate::ast::var_marks::TermMark::No
                || matches!(constant, Some(ConstantSigil::Term));
            if bare {
                self.terms.insert(declared_var_name(name).to_string());
            }
            self.note(name, bare);
        }
    }

    /// An enum declares each of its keys as a term.
    // Cost: O(v), v = keys of the enum.
    pub(super) fn note_enum(&mut self, variants: &[(String, Option<Expr>)]) {
        self.without_sigil
            .extend(variants.iter().map(|(key, _)| key.clone()));
    }

    // Cost: O(l), l = length of the name.
    pub(super) fn note_param(&mut self, param: &ParamDef) {
        self.note(&param.name, param.sigilless);
    }

    /// Note a name that something other than a variable declaration declares.
    // Cost: O(l), l = length of the name.
    pub(super) fn note_other(&mut self, name: &str) {
        self.others.insert(declared_var_name(name).to_string());
    }

    /// Whether the unit declares a term `x`.
    // Cost: O(1) expected.
    pub(super) fn is_term(&self, name: &str) -> bool {
        self.without_sigil.contains(name)
    }

    /// Whether the unit declares a term `x` and nothing that may be a `$x`.
    // Cost: O(1) expected.
    pub(super) fn is_only_term(&self, name: &str) -> bool {
        self.terms.contains(name)
            && !self.with_sigil.contains(name)
            && !self.others.contains(name)
    }

    fn note(&mut self, name: &str, bare: bool) {
        let set = if bare {
            &mut self.without_sigil
        } else {
            &mut self.with_sigil
        };
        set.insert(declared_var_name(name).to_string());
    }

    /// Whether `x`, written without a sigil, can only be a call of a routine
    /// `x`: the unit declares a `$x` and no term `x`.
    // Cost: O(1) expected.
    pub(super) fn is_only_sigiled(&self, name: &str) -> bool {
        self.with_sigil.contains(name)
            && !self.without_sigil.contains(name)
            && !super::super::eval_name_scans::is_core_term(name)
    }
}
