//! Block-declared lexical types read from a closure body (#17711).
//!
//! A `my class Inner` / `my role Inner` binds its storage name in the
//! declaring scope's env, under the bare name and under its type-only key
//! (`term_names::lexical_type_key`). A bare `Inner` compiles to
//! `GetBareWord`, which resolves the name in the env that is live when it
//! runs. For the declaring block itself that is right. A closure written in
//! that block, however, may run after the block has exited, when its binding
//! is gone from the live env and the name falls through to a same-named
//! package type -- the closure answered the outer `class Inner` where Rakudo
//! resolves the name lexically, at the place the closure was written.
//!
//! So a closure body reads an enclosing block's lexical type the way it reads
//! an enclosing `my \x`: as a by-name read of the type-only key.
//! `GetGlobal` is in `op_name_const_idx`, so `compute_free_vars` records the
//! key as a free variable and the closure captures the binding of the frame
//! that created it.
//!
//! Only declarations below a unit's top scope are recorded. A file-scope
//! `my class` is visible to every routine of the unit through the unit's
//! scope, which the existing bareword resolution already reaches, including
//! from a routine called from another compilation unit, where a by-name read
//! of the creating frame's env would not find it.

use super::Compiler;
use crate::ast::core_named_type::is_core_type_name;
use crate::symbol::Symbol;

impl Compiler {
    /// The nearest already-declared type in the lexical scopes around a
    /// closure, or a `my` type around a routine. Its identity is fixed where
    /// the code is written, even if a later sigilless declaration shadows its
    /// spelling in that block, or a block that calls the routine declares a
    /// type of the same spelling.
    ///
    /// Cost: O(s), s = enclosing lexical scopes.
    pub(super) fn enclosing_declared_type_at_site(&self, name: &str) -> Option<String> {
        let shadowed_later = self
            .enclosing_scopes
            .iter()
            .any(|frame| frame.has_future_sigilless(name));
        if self.in_closure_body && shadowed_later {
            return self
                .enclosing_scopes
                .iter()
                .rev()
                .find_map(|frame| frame.declared_type(name).map(str::to_string));
        }
        // A routine reads a lexical (`my`) type of the scope it is written in
        // by the type's storage name: a block that declares a type of the
        // same spelling and calls the routine does not retarget it, nor does
        // a lookup the routine remembered while that block ran (#22076).
        // A method's or a role body's type may be per class or per
        // composition; those keep the run-time lookup.
        // The routine's own declaration of the spelling is the nearer one.
        // A closure does the same, unless a routine is around it: it may run
        // when a type of the same spelling is the one bound around it.
        if shadowed_later
            || (self.in_closure_body && self.lexically_in_routine)
            || self.lexically_in_method
            || self.in_role_body
            || self.local_scopes.iter().any(|frame| frame.names_type(name))
            // A type capture parameter (`::T $x`) binds the spelling too.
            || self.type_capture_locals.contains(name)
            || self.enclosing_type_captures.contains(name)
            // A type of the class or role body around the code is nearer.
            || self.class_body_type(name).is_some()
            || self.local_map.contains_key(name)
            // A type a routine declares is registered on each entry of
            // that routine; a routine nested in it keeps the run-time lookup.
            || self.code.declared_in_routine
        {
            return None;
        }
        self.enclosing_scopes
            .iter()
            .rev()
            .find(|frame| frame.names_type(name))
            .and_then(|frame| frame.declared_type(name))
            .filter(|registered| registered.contains('\u{0}'))
            .map(str::to_string)
    }

    /// Record a lexical type declared in the scope being compiled, unless that
    /// scope is the unit's top scope (see the module doc).
    ///
    /// Cost: O(b), b = lexical types recorded in the active scopes (a short list).
    pub(super) fn note_block_lexical_type(&mut self, name: Symbol) {
        let at_unit_top = !self.in_lexical_scope
            && self.local_scopes.len().checked_sub(1) == Some(self.unit_root_scope);
        if at_unit_top || name.with_str(crate::qualified::is_qualified_str) {
            return;
        }
        let level = self.local_scopes.len();
        if !self.block_lexical_type_decls.contains(&(level, name)) {
            self.block_lexical_type_decls.push((level, name));
        }
    }

    /// Hand a closure body's compiler the block-declared lexical types visible
    /// at its definition: the enclosing compilations' and this one's active
    /// records.
    ///
    /// Cost: O(e + b), e = inherited names, b = this compilation's records.
    pub(super) fn inherit_block_lexical_types(&self, sub: &mut Compiler) {
        if self.enclosing_lexical_types.is_empty() && self.block_lexical_type_decls.is_empty() {
            return;
        }
        let mut names = self.enclosing_lexical_types.clone();
        for &(_, name) in &self.block_lexical_type_decls {
            if !names.contains(&name) {
                names.push(name);
            }
        }
        sub.enclosing_lexical_types = names;
    }

    /// Hand a closure, method or sub body's compiler the `my enum` names
    /// visible at its definition: this compilation's own declarations so far
    /// and the ones it inherited (`CompiledCode::enclosing_enum_key_syms`).
    ///
    /// Cost: O(e + m), e = inherited names, m = this code's enum names.
    pub(super) fn inherit_enclosing_enum_keys(&self, sub: &mut Compiler) {
        let own = &self.code.my_declared_enum_sym;
        let inherited = &self.code.enclosing_enum_key_syms;
        if own.is_empty() && inherited.is_empty() {
            return;
        }
        let target = &mut sub.code.enclosing_enum_key_syms;
        target.extend(inherited.iter().copied());
        target.extend(own.iter().copied());
    }

    /// Whether a bare `name` read here names a lexical type an enclosing
    /// block declared: this closure body inherited it and binds nothing of
    /// that spelling itself (its own lexical type, a sigilless term, a local
    /// or a type capture).
    ///
    /// Cost: O(e + b), e = inherited names, b = this compilation's records;
    /// O(1) outside a closure nested in a declaring block.
    pub(super) fn reads_enclosing_lexical_type(&self, name: &str) -> bool {
        if self.enclosing_lexical_types.is_empty() {
            return false;
        }
        let sym = Symbol::intern(name);
        self.enclosing_lexical_types.contains(&sym)
            && !self.block_lexical_type_decls.iter().any(|&(_, d)| d == sym)
            && !self.sigilless_locals.contains(name)
            && !self.local_map.contains_key(name)
            && !self.type_capture_locals.contains(name)
    }

    /// Record a lexical type's env bindings -- its bare name and its
    /// type-only key -- as declarations of the scope-isolating block being
    /// compiled, so the block's exit reverts them like a `my $x` (#18178: a
    /// `do { my class Inner }` left `Inner` bound to the block's class).
    ///
    /// Cost: O(1).
    pub(super) fn record_block_lexical_type_decl(&mut self, name: Symbol) {
        if self.block_decl_tracker.is_empty() {
            return;
        }
        self.record_block_decl(name.as_str());
        self.record_block_decl(&crate::term_names::lexical_type_key_sym(name).resolve());
    }

    /// Record the bare name of an enum's key as a declaration of the
    /// scope-isolating block being compiled, whose exit takes it away again
    /// (`do { my enum E (CC => 5) }` hid a class `CC` after it).
    ///
    /// Cost: O(|key|).
    pub(super) fn record_block_enum_key_decl(&mut self, key: &str) {
        if !self.block_decl_tracker.is_empty() {
            let bare = format!("{}{key}", crate::meta_ns::ENUM_BARE_PREFIX);
            self.record_block_decl(&bare);
        }
    }

    /// Record a `class`/`role` declaration in the scope being compiled, by
    /// the name the registry will hold it under, so an `OUTER::` lookup of
    /// its spelling from a nested scope resolves to this very type (#18213).
    ///
    /// Cost: O(|name|).
    pub(super) fn record_scope_type_decl(&mut self, stmt: &crate::ast::Stmt) {
        if let Some((spelled, Some(registered))) = self.scope_type_ahead(stmt)
            && let Some(frame) = self.local_scopes.last_mut().map(std::rc::Rc::make_mut)
        {
            frame.record_type(&spelled, registered);
        }
    }

    /// The type `stmt` declares in the scope being compiled: its spelling and
    /// the name the registry will hold it under. That name is known for a
    /// `class`/`role`, a `my subset` or `my enum` that takes a core type's
    /// name, a `subset` or `enum` a package's own body declares, and not in a
    /// role body.
    /// `None` for a statement that declares no named type.
    ///
    /// Cost: O(|name|).
    pub(super) fn scope_type_ahead(
        &self,
        stmt: &crate::ast::Stmt,
    ) -> Option<(String, Option<String>)> {
        use crate::ast::Stmt;
        let (name, lexical_id) = match stmt {
            Stmt::ClassDecl {
                name,
                is_lexical,
                decl_id,
                ..
            }
            | Stmt::RoleDecl {
                name,
                is_lexical,
                decl_id,
                ..
            } => (*name, Some(is_lexical.then_some(*decl_id))),
            // A package's subset is registered as it is spelled; a block's `my
            // subset` may take the name over (#24157).
            Stmt::SubsetDecl {
                name, is_my: false, ..
            }
            // So is a package's enum.
            | Stmt::EnumDecl {
                name, is_my: false, ..
            } => (*name, Some(None)),
            // Under a core type's name it is registered by its site, too, and
            // checks go by that key (#24373).
            Stmt::SubsetDecl {
                name,
                is_my: true,
                decl_id,
                ..
            } if name.with_str(is_core_type_name) => (*name, Some(Some(*decl_id))),
            Stmt::SubsetDecl { name, .. } | Stmt::EnumDecl { name, .. } => (*name, None),
            _ => return None,
        };
        let spelled = name.resolve();
        if spelled.is_empty() || spelled.starts_with("__") {
            return None;
        }
        let in_global = self.runtime_current_package() == "GLOBAL" && !self.in_unit_package;
        // A `class P::q` in a package is one of that package's; only that the
        // scope declares the spelling is noted, for
        // `Self::written_package_member`.
        if !in_global && spelled.contains("::") {
            return Some((spelled, None));
        }
        let registered = match lexical_id {
            Some(None) if in_global => Some(spelled.clone()),
            // A `my role P::R` is registered as it is spelled.
            Some(Some(_))
                if in_global && matches!(stmt, Stmt::RoleDecl { .. }) && spelled.contains("::") =>
            {
                Some(spelled.clone())
            }
            Some(Some(id)) if in_global && id != 0 => Some(format!("{spelled}\u{0}{id}")),
            // A `my class` or `my role` of a package or of a routine in it is stored under
            // the package's name. A type of a role body belongs to a
            // composition, which gives it its name.
            Some(Some(id)) if id != 0 && !self.in_role_body => {
                // `spelled` is a plain name, in a unit package too.
                Some(self.declared_class_storage_name(&spelled, false, true, id))
            }
            Some(None) if !self.in_role_body => Some(self.declared_type_name(&spelled, false)),
            // As the registration of a `my subset` stores it.
            None if !self.in_role_body
                && let Stmt::SubsetDecl {
                    is_my: true,
                    decl_id: id @ 1..,
                    ..
                } = stmt =>
            {
                let qualified = self.declared_type_name(&spelled, false);
                Some(format!("{qualified}\u{0}{id}"))
            }
            // A `my enum` is registered by its site
            // (`TypeState::enum_storage_key`).
            None if !self.in_role_body
                && (in_global || !self.current_package.contains("::&"))
                && let Stmt::EnumDecl {
                    is_my: true,
                    decl_id: id @ 1..,
                    ..
                } = stmt =>
            {
                let qualified = if in_global {
                    spelled.clone()
                } else {
                    self.declared_type_name(&spelled, false)
                };
                Some(format!("{qualified}\u{0}{id}"))
            }
            None if in_global => None,
            // One a routine declares is that routine's lexical.
            None if !self.in_role_body
                && !self.current_package.contains("::&")
                && !matches!(
                    stmt,
                    Stmt::SubsetDecl { is_my: true, .. } | Stmt::EnumDecl { is_my: true, .. }
                ) =>
            {
                Some(self.declared_type_name(&spelled, false))
            }
            _ => None,
        };
        Some((spelled, registered))
    }

    /// [`Self::scope_type_ahead`] of the types `stmt` declares; an exported
    /// type is wrapped with its export.
    // Cost: O(t * n), t = types declared, n = length of a name.
    pub(super) fn scope_types_ahead(
        &self,
        stmt: &crate::ast::Stmt,
    ) -> Vec<(String, Option<String>)> {
        let types = match stmt {
            crate::ast::sequence!(inner) => inner.as_slice(),
            _ => std::slice::from_ref(stmt),
        };
        types
            .iter()
            .filter_map(|ty| self.scope_type_ahead(ty))
            .collect()
    }

    /// Emit the hoist-pass registrations of the routines `stmts` declare. A
    /// signature names a type of the scope from the type's declaration on, in
    /// this pass as in the source-order one: were a `multi` candidate spelled
    /// two ways, it would be registered twice.
    // Cost: O(n) plus that of `hoist_one_sub_decl` for each routine.
    pub(super) fn hoist_subs_in_order(&mut self, stmts: &[crate::ast::Stmt], lexical_hoist: bool) {
        use crate::ast::Stmt;
        let outer = (self.current_package.clone(), self.in_unit_package);
        let outer_types = std::mem::take(&mut self.hoist_types_seen);
        for stmt in stmts {
            if let Stmt::SubDecl { .. } = stmt {
                let inside = (
                    std::mem::replace(&mut self.current_package, outer.0.clone()),
                    std::mem::replace(&mut self.in_unit_package, outer.1),
                );
                self.hoist_one_sub_decl(stmt, lexical_hoist);
                (self.current_package, self.in_unit_package) = inside;
                continue;
            }
            // What follows a `unit module` is that package's.
            if let Some(Stmt::Package {
                name,
                is_unit: true,
                ..
            }) = crate::ast::package_header::declaration(stmt)
            {
                self.current_package = self.qualify_package_name(&name.resolve());
                self.in_unit_package = true;
            }
            let seen = self.scope_types_ahead(stmt);
            self.hoist_types_seen.extend(seen);
        }
        self.hoist_types_seen = outer_types;
        (self.current_package, self.in_unit_package) = outer;
    }

    /// The registered name of a lexical type that shadows a core type's
    /// spelling in the scopes around this point (`my class Int { }; my Int
    /// $x`), with the constraint's smiley kept. The run-time lexical type
    /// lookup leaves core spellings alone (`bound_lexical_type_storage`), so
    /// such a constraint is resolved here, where the declaration is known.
    /// `None` for any other constraint, including an undeclared core type.
    ///
    /// Cost: O(s), s = scope frames, after an O(1) core-type probe.
    pub(super) fn shadowed_core_type_constraint(&self, constraint: &str) -> Option<String> {
        let (base, smiley) = crate::value::missing_param::strip_type_smiley(constraint);
        if !is_core_type_name(base) {
            return None;
        }
        let hoisting = self
            .hoist_types_seen
            .iter()
            .rfind(|(spelled, _)| spelled == base)
            .and_then(|(_, registered)| registered.as_deref());
        let registered = hoisting.or_else(|| {
            self.local_scopes
                .iter()
                .rev()
                .chain(self.enclosing_scopes.iter().rev())
                .find_map(|frame| frame.declared_type(base))
        })?;
        registered
            .contains('\u{0}')
            .then(|| format!("{registered}{}", smiley.unwrap_or("")))
    }

    /// Whether the qualified `name` (`P::K`) is a type that a scope around this
    /// point declares for its package, which a `my class K` of a nearer block
    /// does not replace (#25414).
    ///
    /// Cost: O(s + |name|), s = scope frames.
    pub(super) fn names_package_type(&self, name: &str) -> bool {
        let Some((_, member)) = name.rsplit_once("::") else {
            return false;
        };
        self.local_scopes
            .iter()
            .chain(&self.enclosing_scopes)
            .any(|frame| frame.declared_type(member) == Some(name))
    }

    /// The type an `OUTER::` lookup of `bare` at `depth` names, when the
    /// scope it reaches declares one of that spelling.
    ///
    /// Cost: O(s), s = scope frames (the chain is cloned).
    pub(super) fn outer_declared_type(&self, bare: &str, depth: usize) -> Option<String> {
        if bare.starts_with(['$', '@', '%', '&', '\\']) {
            return None;
        }
        let chain = self.full_scope_chain();
        let at = chain.len().checked_sub(1 + depth)?;
        chain[at].declared_type(bare).map(str::to_string)
    }

    /// `OUTER::OUTER::Name` split into `Name` and the number of `OUTER::`
    /// steps; `None` for any other bareword.
    ///
    /// Cost: O(|name|).
    pub(super) fn outer_qualified_bareword(name: &str) -> Option<(&str, usize)> {
        let mut rest = name;
        let mut depth = 0;
        while let Some(after) = rest.strip_prefix("OUTER::") {
            rest = after;
            depth += 1;
        }
        (depth > 0 && !rest.is_empty() && !rest.contains("::")).then_some((rest, depth))
    }

    /// Record a `my subset` or `my enum` declared in a mainline block (not the unit's top
    /// scope, not a closure or routine body), so a unit-level routine called
    /// from the block keeps resolving the spelling to the unit's type
    /// (ADR-20766 §7, #21848).
    ///
    /// Cost: O(b), b = subsets recorded in the active scopes (a short list).
    pub(super) fn note_block_lexical_subset(&mut self, name: Symbol) {
        let at_unit_top = self.local_scopes.len().checked_sub(1) == Some(self.unit_root_scope);
        if self.in_lexical_scope || at_unit_top {
            return;
        }
        let level = self.local_scopes.len();
        if !self.block_lexical_subset_decls.contains(&(level, name)) {
            self.block_lexical_subset_decls.push((level, name));
        }
    }
}
