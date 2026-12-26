//! With or without its `$`: the syntax tree names both `my $x` and `my \x`
//! `x`, and so does it both `$x = 3` and `x = 3`.

use super::*;
use crate::ast::ConstantSigil;

/// The scalar names the unit has declared so far, by their spelling. A name
/// declared both ways, whatever the scopes, is not judged.
#[derive(Default)]
pub(in crate::runtime) struct ScalarSpellings {
    with_sigil: HashSet<String>,
    without_sigil: HashSet<String>,
}

impl ScalarSpellings {
    /// The scalars a whole unit declares.
    // Cost: O(n), n = size of the unit's AST.
    pub(in crate::runtime) fn of_unit(stmts: &[Stmt]) -> Self {
        let mut spellings = Self::default();
        walk_stmts(&mut spellings, stmts);
        spellings
    }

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
            self.note(name, bare);
        }
    }

    // Cost: O(l), l = length of the name.
    pub(super) fn note_param(&mut self, param: &ParamDef) {
        self.note(&param.name, param.sigilless);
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
    pub(in crate::runtime) fn is_only_sigiled(&self, name: &str) -> bool {
        self.with_sigil.contains(name) && !self.without_sigil.contains(name)
    }
}

impl<'ast> Visit<'ast> for ScalarSpellings {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        self.note_declaration(stmt);
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if let Expr::Lambda {
            param,
            param_sigilless,
            ..
        } = expr
        {
            self.note(param, *param_sigilless);
        }
        walk_expr(self, expr);
    }

    fn visit_param(&mut self, param: &'ast ParamDef) {
        self.note_param(param);
        crate::ast_visit::walk_param(self, param);
    }
}
