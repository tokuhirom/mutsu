//! A routine that the body of a class or role declares hides an imported one of
//! its name in the body: `use M; class C { sub f { 3 }; method m { f } }`
//! answers 3 where `M` exports an `f` too. The methods and the statements of the
//! body are compiled by compilers of their own; they are handed the routines
//! declared around them with the marks of the import sets
//! (`Compiler::lexical_set_decl_mark`), as a nested routine is.

use super::Compiler;
use crate::ast::Stmt;
use crate::symbol::Symbol;

impl Compiler {
    /// The routines the body of a class, role or package declares at its top
    /// level that hide an imported routine of their name.
    // Cost: O(s), s = the body's top-level statements.
    pub fn import_hiding_routines(body: &[Stmt]) -> impl Iterator<Item = Symbol> + '_ {
        crate::ast::scope_members(body).filter_map(|stmt| match stmt {
            // The candidates of an imported family are registered too: a call
            // dispatches over them and those of the body by name.
            Stmt::SubDecl { name, .. }
            | Stmt::ProtoDecl {
                name,
                is_method: false,
                ..
            } => Some(*name),
            Stmt::VarDecl { name, .. } => name.strip_prefix('&').map(Symbol::intern),
            _ => None,
        })
    }

    /// Enter the body of a class or role for `lexical_import_chain_idx`.
    /// Returns the length to cut `type_body_import_hiders` back to behind it.
    // Cost: O(s), s = the body's top-level statements.
    pub(super) fn enter_type_body_routines(&mut self, body: &[Stmt]) -> usize {
        let around = self.type_body_import_hiders.len();
        self.type_body_import_hiders
            .extend(Self::import_hiding_routines(body));
        around
    }

    /// Hand `sub`, the compiler of a method or of a part of a type body, the
    /// routines declared around it, which hide the imports of the sets opened
    /// before them.
    // Cost: O(d + c), d = the routines around it, c = its import sets.
    pub(super) fn hand_down_import_hiders(&self, sub: &mut Compiler) {
        if self.lexical_import_chain.is_empty() {
            return;
        }
        let hiders = self.type_body_import_hiders.iter().map(|&name| (0, name));
        sub.inherited_scope_routine_decls = self
            .inherited_scope_routine_decls
            .iter()
            .chain(self.scope_routine_decls.iter())
            .copied()
            .chain(hiders)
            .collect();
        sub.hidden_imports = std::sync::Arc::clone(&self.hidden_imports);
        sub.lexical_set_decl_mark = self.lexical_set_decl_mark.clone();
        sub.unit_set_line = self.unit_set_line.clone();
        sub.unit_active_sets = self.unit_active_sets.clone();
    }

    /// `(set, name)` for each open import set and each routine of the scopes
    /// around the code compiled here that hides the set's `name`, sorted: what
    /// an `EVAL` called here must know of them.
    // Cost: O(c * d), c = open import sets, d = the routines declared around.
    pub(super) fn hidden_imports_here(&self) -> Vec<(Symbol, Symbol)> {
        let mut hidden = self.hidden_imports.to_vec();
        for &set in &self.lexical_import_chain {
            let mark = self.lexical_set_decl_mark.get(&set).copied().unwrap_or(0);
            hidden.extend(
                self.inherited_scope_routine_decls
                    .iter()
                    .chain(self.scope_routine_decls.iter())
                    .skip(mark)
                    .map(|&(_, name)| (set, name))
                    .filter(|&(set, name)| {
                        self.use_set_may_bind(set, name) && !Self::set_extends_family(set, name)
                    }),
            );
        }
        // The list is part of the precompiled unit: sorted by text.
        hidden.sort_unstable_by_key(|(set, name)| (set.as_str(), name.as_str()));
        hidden.dedup();
        hidden
    }

    /// Record [`Self::hidden_imports_here`] for a site that looks a routine up
    /// at run time: those of the routine `only`, or all of them
    /// (`CompiledCode::site_hidden_imports`).
    // Cost: O(1) without an import set; else as `hidden_imports_here`, plus
    // O(s * h), s = such sites of the chunk, h = the hidden imports.
    pub(super) fn note_site_hidden_imports(&mut self, only: Option<&str>) {
        if self.lexical_import_chain.is_empty() && self.hidden_imports.is_empty() {
            return;
        }
        let mut hidden = self.hidden_imports_here();
        hidden.retain(|&(_, of)| only.is_none_or(|name| of.as_str() == name));
        if hidden.is_empty() {
            return;
        }
        let chain = self.lexical_import_chain.iter().rev().copied().collect();
        let site = crate::opcode::SiteImports { chain, hidden };
        if !self.code.site_hidden_imports.contains(&site) {
            self.code.site_hidden_imports.push(site);
        }
    }

    /// Compile a unit from which `hidden` (`(set, name)`) imports are hidden.
    // Cost: O(h), h = `hidden`.
    pub fn seed_hidden_imports(&mut self, hidden: Vec<(Symbol, Symbol)>) {
        self.hidden_imports = std::sync::Arc::new(hidden);
    }

    /// Compile the code of a regex from which `routines`, those around its
    /// literal, hide every import of their names.
    // Cost: O(c * r), c = open import sets, r = `routines`.
    pub fn seed_routines_over_imports(&mut self, routines: &[Symbol]) {
        let hidden = self
            .lexical_import_chain
            .iter()
            .flat_map(|&set| routines.iter().map(move |&name| (set, name)))
            .collect();
        self.seed_hidden_imports(hidden);
    }
}
