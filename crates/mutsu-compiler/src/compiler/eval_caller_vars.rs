//! The `&name` variables around an `EVAL` call that a call by name reaches
//! (`EvalScope::code_vars`, #24149).
//!
//! `{ my &f = ...; EVAL 'f(3)' }` calls the variable, whatever `sub`, `multi`
//! or `proto` of the name the program declares further out. The calling chunk
//! decided that when it was compiled; the `EVAL`'d unit is told the names.

use super::*;

/// What an `EVAL`'d unit, and the code nested in it, knows of the call.
#[derive(Clone, Default)]
pub(super) struct EvalCallerVars {
    /// The names a call reaches through a `&name` variable at the `EVAL`.
    code_vars: std::rc::Rc<[Symbol]>,
    /// The import sets open at the `EVAL`. A set the unit opens itself is
    /// nearer than the caller's variables.
    import_sets: std::rc::Rc<[Symbol]>,
    /// In a body compiled again at run time: the names the `EVAL` calls
    /// written in it reach through a variable, as its first compile found.
    recompiled: std::rc::Rc<[Symbol]>,
    /// Likewise the package's routines that hide a variable of the name.
    pub(super) recompiled_routines: std::rc::Rc<[Symbol]>,
}

impl Compiler {
    /// Tell this `EVAL`'d unit which names its caller's `&name` variables
    /// mean, before the unit opens an import set of its own.
    // Cost: O(n + c), n = `names`, c = open import sets.
    pub fn seed_eval_nearest_code_vars(&mut self, names: &[Symbol]) {
        if names.is_empty() {
            return;
        }
        self.eval_caller_vars = EvalCallerVars {
            code_vars: names.into(),
            import_sets: self.lexical_import_chain.as_slice().into(),
            recompiled: Default::default(),
            recompiled_routines: Default::default(),
        };
    }

    /// Hand a recompile of `origin`'s body what each `EVAL` call in it reaches
    /// through a variable: this compiler does not see the scopes around it.
    // Cost: O(s * n), s = `EVAL` scopes of `origin`, n = names of each.
    pub(super) fn seed_eval_code_vars_from(&mut self, origin: &crate::opcode::CompiledCode) {
        let Some((first, rest)) = origin.eval_scopes.split_first() else {
            return;
        };
        // A `sub` of the package that hides a `&name` is no routine the block
        // holds (`note_eval_scope_names`).
        self.eval_caller_vars.recompiled_routines = first
            .routines
            .iter()
            .filter(|name| !origin.lexsub_refs.contains(name))
            .filter(|name| {
                let amp = crate::symbol::amp_sym(**name);
                first.names.iter().any(|known| known == amp.as_str())
            })
            .copied()
            .collect();
        self.eval_caller_vars.recompiled = first
            .code_vars
            .iter()
            .filter(|name| rest.iter().all(|scope| scope.code_vars.contains(name)))
            .copied()
            .collect();
    }

    /// What a call of `name` reaches when no scope of the `EVAL`'d unit binds
    /// `&name`: the caller's variable, unless the unit declares or imports a
    /// routine of the name. `None` when the caller has no such variable.
    // Cost: O(n) for a name the caller does not bind, n = the caller's names;
    // else also O(r + c), r = routine declarations, c = open import sets.
    pub(super) fn eval_caller_binding(&self, name: Symbol) -> Option<AmpBinding> {
        if !self.eval_caller_vars.code_vars.contains(&name) {
            return None;
        }
        let declared = self
            .inherited_scope_routine_decls
            .iter()
            .chain(self.scope_routine_decls.iter())
            .any(|&(_, decl)| decl == name);
        if declared {
            return Some(AmpBinding::ShadowedByRoutine);
        }
        let imported = self.lexical_import_chain.iter().any(|id| {
            !self.eval_caller_vars.import_sets.contains(id) && self.use_set_may_bind(*id, name)
        });
        Some(if imported {
            AmpBinding::None
        } else {
            AmpBinding::Visible
        })
    }

    /// Of the variables `names` in scope at an `EVAL` call, the routine names
    /// a call by name reaches one through ([`Self::amp_binding_state`]).
    // Cost: O(n) plus the lookup of each `&name`, n = `names`.
    pub(super) fn code_vars_called_by_name(&self, names: &[String]) -> Vec<Symbol> {
        let mut vars: Vec<Symbol> = names
            .iter()
            .filter_map(|name| name.strip_prefix('&'))
            .map(Symbol::intern)
            .chain(self.eval_caller_vars.code_vars.iter().copied())
            .filter(|name| self.amp_binding_in_active_scope(name.as_str()))
            .chain(self.eval_caller_vars.recompiled.iter().copied())
            .collect();
        // The list is part of the precompiled unit: sorted by text.
        vars.sort_unstable_by_key(|name| name.as_str());
        vars.dedup();
        vars
    }
}
