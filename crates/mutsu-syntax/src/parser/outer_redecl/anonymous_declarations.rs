//! Number anonymous callable declarations once, in the unit's scope walk.
//! Counting in the grammar would count speculative parses too. Rakudo
//! exposes the generated names in both calls and assignment errors (#24339).

use super::Ctx;
use crate::ast::{SignatureDecl, Stmt};

impl Ctx {
    // Cost: O(1).
    pub(super) fn number_anonymous_declaration(&mut self, stmt: &mut Stmt) {
        if let Stmt::VarDecl {
            name,
            anonymous: true,
            marks,
            ..
        } = stmt
            && !self.repeats_declaration
            && !marks.static_half
            && !marks.static_bind_half
            && !marks.begin_static
        {
            // A standalone declaration advances Rakudo's numbering twice.
            self.anonymous_variables += 2;
            // The lowered unit can be scanned again after groups have
            // expanded. Keep the number assigned on the source tree.
            if name == "&__ANON_CODE__" {
                *name = format!("&ANON_VAR_{}", self.anonymous_variables);
            }
        }
    }

    // Cost: O(n), n = elements of the declaration.
    pub(super) fn number_anonymous_group(&mut self, group: &mut SignatureDecl) {
        if self.repeats_declaration {
            return;
        }
        for var in &mut group.vars {
            if var.name == "&" {
                self.anonymous_variables += 1;
                var.name = format!("&ANON_VAR_{}", self.anonymous_variables);
            } else if matches!(
                var.name.as_str(),
                "__ANON_STATE#" | "@__ANON_ARRAY__" | "%__ANON_HASH__"
            ) {
                self.anonymous_variables += 1;
            }
        }
    }
}
