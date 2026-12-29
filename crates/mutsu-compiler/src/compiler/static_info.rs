//! The static descriptor a sub-compiler gives the code it compiles
//! (ADR-21159).

use super::*;

impl Compiler {
    /// Make `child` compile a code named `name` declared inside this
    /// compiler's code: `child`'s descriptor links to this one's.
    // Cost: O(1) at the top level of this code's body; else O(n log n), n =
    // the names the inline blocks open here declare.
    pub(super) fn nest_static_info(&self, child: &mut Compiler, name: &str) {
        child.code.static_info = Some(crate::static_code_info::StaticCodeInfo::nested(
            self.code.static_info.as_ref(),
            Symbol::intern(name),
            self.open_block_names(),
        ));
    }

    /// How many of `local_scopes` are the body's own; the rest are of inline
    /// blocks open here.
    // Cost: O(1).
    fn body_scope_depth(&self) -> usize {
        self.unit_root_scope + 1 + self.routine_body_extra_scopes
    }

    /// Whether the code being compiled stands in an inline block of the body.
    // Cost: O(1).
    pub(super) fn in_inline_block(&self) -> bool {
        self.local_scopes.len() > self.body_scope_depth()
    }

    /// The variables that the inline blocks open here declare, sorted
    /// (`StaticCodeInfo::outer_block_names`).
    // Cost: O(1) outside every block; else O(n log n), n = the names.
    fn open_block_names(&self) -> Vec<Symbol> {
        let blocks = self.local_scopes.get(self.body_scope_depth()..);
        let mut names: Vec<Symbol> = blocks
            .into_iter()
            .flatten()
            .flat_map(|frame| frame.all_declared_names())
            .filter(|name| {
                crate::env::is_eval_context_lexical(name)
                    || crate::env::is_user_lexical_or_term_key(name)
            })
            .map(|name| Symbol::intern(name))
            .collect();
        names.sort_unstable_by_key(|name| name.as_str());
        names.dedup();
        names
    }

    /// The descriptor a closure body's compiler gets: nested under this one,
    /// or this one itself when this compiler only hosts that body (a method,
    /// see `static_vessel`).
    // Cost: as `nest_static_info`.
    pub(super) fn nest_closure_static_info(&self, child: &mut Compiler) {
        if self.static_vessel {
            child.code.static_info = self.code.static_info.clone();
        } else {
            self.nest_static_info(child, "");
        }
    }
}
