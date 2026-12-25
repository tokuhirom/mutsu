//! Which `&name` reads have no lexical `&name` binding in scope (#10997).
//!
//! A routine runs with its caller's by-name env visible, so the env lookup
//! behind `GetCodeVar` / `CallOnCodeVar` cannot tell "my enclosing scope's
//! `my &g`" from "my caller's `my &g`". The compiler can: it knows every scope
//! enclosing the read site. When none of them binds `&g`, the read names the
//! routine declared as `g`, and the VM must not substitute a caller's binding
//! for it (`Interpreter::imported_amp_over_inherited`).

use super::Compiler;
use crate::ast::Expr;
use crate::symbol::Symbol;

impl Compiler {
    /// Remember that `name` (a local being allocated) is a `&infix:<op>`
    /// lexical, so `compile_expr_binary` knows to look for it (#16967).
    // Cost: O(1) for any other name.
    pub(super) fn note_lexical_infix(&mut self, name: &str) {
        if let Some(op) = name
            .strip_prefix("&infix:<")
            .and_then(|rest| rest.strip_suffix('>'))
            && !self.lexical_infix_ops.iter().any(|known| known == op)
        {
            self.lexical_infix_ops.push(op.to_string());
        }
    }

    /// The name (`infix:<op>`) of the `&infix:<op>` lexical that `op` resolves
    /// to here, if a visible parameter or `my &infix:<op>` shadows the builtin
    /// operator: Raku resolves an operator lexically (#16967).
    // Cost: O(k * s), k = distinct `&infix:` lexicals declared (0 almost
    // always, which exits first), s = scopes in the chain.
    pub(super) fn lexical_infix_callable(
        &self,
        op: &crate::token_kind::TokenKind,
    ) -> Option<String> {
        for text in &self.lexical_infix_ops {
            // A word operator without a token of its own (`o`, `x`) is spelled
            // by an identifier.
            let spelled = matches!(op, crate::token_kind::TokenKind::Ident(word) if word == text);
            if !spelled && crate::parser::infix_spelling_to_token(text).as_ref() != Some(op) {
                continue;
            }
            let name = format!("infix:<{text}>");
            let key = format!("&{name}");
            if self.amp_binding_in_active_scope(&name)
                || self.prebound_amp_params.contains(&key)
                // A method body's only view of the enclosing `my &infix:<op>`
                // (it inherits no scope chain, #22172).
                || (self.lexically_in_method && self.code.outer_code_var_names.contains(&key))
                || (self.local_scopes.is_empty() && self.local_map.contains_key(&key))
            {
                return Some(name);
            }
        }
        None
    }

    /// Record `name` in `CompiledCode::unscoped_amp_reads` when this `&name`
    /// read site provably sees no lexical `&name`: no `&name` local in this
    /// frame (including a closed sibling block's -- `local_map` is monotonic,
    /// which only makes the test more conservative), none in an active or
    /// enclosing scope, none among the `&`-lexicals active in the enclosing
    /// compilations (`outer_code_var_names` -- a method body's only view of
    /// them, since it does not inherit `enclosing_scopes`), no class-body
    /// static `&name`, and no role `&name` type parameter.
    ///
    /// `enclosing_local_names` is deliberately not consulted: it is built from
    /// the enclosing frames' monotonic `local_map`, so it still lists a `my &g`
    /// of an already-closed sibling block -- exactly the caller-side binding
    /// this check exists to see past.
    ///
    /// Recorded only when `lexical_scope_known`: a body compiled out of its
    /// context does not see its enclosing scopes, so "no binding seen" proves
    /// nothing there.
    ///
    /// Cost: O(s), s = scopes in the chain (one hashed probe per scope).
    pub(super) fn note_unscoped_amp_read(&mut self, name: &str) {
        if !name.starts_with(|c: char| c.is_alphabetic() || c == '_') || name.contains(':') {
            return;
        }
        // A binding the active scopes hold is proof the read is lexical even
        // when the enclosing scopes were not seen (`lexical_scope_known`),
        // which only the negative proof below needs. `bound` below
        // over-approximates (a closed sibling block's `&name` still counts),
        // so only the active scopes count here. A body with no scope frame of
        // its own (a pointy block's parameters) has no closed sibling either,
        // so its `local_map` is exactly its active bindings.
        let key = format!("&{name}");
        if self.amp_binding_in_active_scope(name)
            || (self.local_scopes.is_empty() && self.local_map.contains_key(&key))
            || self.prebound_amp_params.contains(&key)
        {
            let sym = Symbol::intern(name);
            if !self.code.bound_amp_reads.contains(&sym) {
                self.code.bound_amp_reads.push(sym);
            }
        }
        if !self.lexical_scope_known {
            return;
        }
        let bound = self.local_map.contains_key(&key)
            || self.amp_binding_in_active_scope(name)
            || self.code.outer_code_var_names.contains(&key)
            || self.class_body_static_code_vars.contains(&key)
            || self
                .role_param_scope
                .as_ref()
                .is_some_and(|frame| frame.contains_key(&key));
        if bound {
            return;
        }
        let sym = Symbol::intern(name);
        if !self.code.unscoped_amp_reads.contains(&sym) {
            self.code.unscoped_amp_reads.push(sym);
        }
    }

    /// Seed the `&`-lexicals visible at an `EVAL` call site, so a routine or
    /// closure the EVAL'd text declares records a read of one (`&g()`, a bare
    /// `g()`) as a capture, exactly as it would written inline (#11154). The
    /// EVAL compiler is fresh and cannot see the caller's scopes; the caller
    /// passes the names from its env instead.
    ///
    /// Cost: O(n), n = `names`.
    pub fn seed_outer_code_var_names(&mut self, names: impl IntoIterator<Item = String>) {
        self.code.outer_code_var_names.extend(names);
    }

    /// Seed the enclosing variables that a nested block of this body hides
    /// with a declaration of its own, from the closure compile `origin` of the
    /// same body: past that block the name is the enclosing variable again
    /// (`gather { { my $x = 5 }; take $x }`), which a fresh compiler of the
    /// body alone takes for the block's slot (#23440).
    // Cost: O(f), f = such names (almost always none).
    pub fn seed_enclosing_variables_from(&mut self, origin: &crate::opcode::CompiledCode) {
        self.enclosing_local_names.extend(
            origin
                .forced_free_var_syms
                .iter()
                .map(|sym| sym.as_str().to_string()),
        );
    }

    /// Compile the code as a statement of a role body that composition runs
    /// on its own: a role body is a scope between its routines and the
    /// program scope, so a `sub` it declares does not link to the program
    /// scope (`CompiledCode::outer_is_unit`), as a role method does not.
    // Cost: O(1).
    pub fn enter_role_body(&mut self) {
        self.in_role_body = true;
    }

    /// Seed a recompile of `origin`'s body with the terms it reads from its
    /// enclosing scopes: a free variable under a term key (`\c`, a
    /// sigilless binding, ADR-12441) makes the recompiled bare `c` that
    /// binding, as it was in `origin`, instead of a bareword lookup.
    // Cost: O(f + a), f = `origin`'s free variables, a = its `&name` reads.
    pub fn seed_enclosing_terms_from(&mut self, origin: &crate::opcode::CompiledCode) {
        for sym in &origin.free_var_syms {
            sym.with_str(|key| {
                if let Some(term) = crate::term_names::term_spelling(key) {
                    self.enclosing_sigilless.insert(term.to_string());
                }
            });
        }
        self.enclosing_imported_terms
            .extend(origin.type_term_names.iter().cloned());
        // A `&name` of an enclosing scope hides an imported routine of that
        // name here as it did in `origin` (#23665).
        self.prebound_amp_params.extend(
            origin
                .bound_amp_reads
                .iter()
                .map(|name| format!("&{}", name.as_str())),
        );
    }

    /// Record which of the enclosing terms this closure reads name a type (an
    /// imported term, a `constant` of a type), for
    /// [`Self::seed_enclosing_terms_from`].
    // Cost: O(f), f = the closure's free variables.
    pub(super) fn record_type_term_reads(&mut self) {
        let mut names = std::collections::HashSet::new();
        for sym in &self.code.free_var_syms {
            sym.with_str(|key| {
                if let Some(term) = crate::term_names::term_spelling(key)
                    && self.bareword_names_type(&Expr::BareWord(term.to_string()))
                {
                    names.insert(term.to_string());
                }
            });
        }
        self.code.type_term_names = names;
    }
}
