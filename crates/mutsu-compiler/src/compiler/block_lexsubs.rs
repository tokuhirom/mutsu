//! A routine declared in a block is a lexical binding of that block for the
//! closures nested in it (ADR-12529 phase 2, #12850, #12851).
//!
//! In rakudo `sub g { ... }` is `my &g`: a closure nested in the declaring
//! block captures the binding like any other lexical, so the closure keeps
//! calling the `g` of the activation it was created in, after the block has
//! exited and while a later activation runs:
//!
//! ```raku
//! my @a; for 1, 2 -> $v { my $q = $v; sub h { $q }; @a.push(-> { h() }) }
//! say @a.map({ $_() });   # (1 2)
//! ```
//!
//! mutsu resolved such a call by name through the routine registry, which an
//! inlined block restores on exit ("Unknown function") and which holds only
//! the latest activation's routine. Here the compiler treats the routine as
//! the binding it is, for the closures nested in its block only:
//!
//! - an inline block, a loop body or a closure body records the plain
//!   routines it declares ([`Compiler::note_block_lexsubs`]); a routine body's
//!   own top level does not (ADR-0113 keeps those frame-lexical, and a routine
//!   activation already binds its nested subs' free variables, ADR-0114);
//! - a closure body inherits the records of the scopes around it
//!   ([`Compiler::inherit_block_lexsubs`]); a bare call `g(...)` there compiles
//!   as `&g(...)`, and a `&g` read is noted, so `&g` becomes an upvalue
//!   (`CompiledCode::lexsub_refs`, `compute_upvalues`);
//! - the frame that creates the closure fills that upvalue with the code
//!   object of the activation that declared `g` (`bind_lexsub_upvalues` in
//!   the VM), which is what slice 9 of phase 3 gave a `&g` read in the
//!   declaring code itself.
//!
//! A closure built from a body compiled elsewhere (a runtime recompile of its
//! AST) has no upvalue array, so its `&g(...)` resolves by name as before.

use super::Compiler;
use super::frame_lexical_ast_scan::{AstScan, NamedApart, declares_stateful_routine, stmt_names};
use crate::ast::{Expr, Stmt};
use crate::ast_visit::{Visit, contains_word, walk_expr, walk_stmt, walk_stmts};
use crate::opcode::LexsubOrigin;
use crate::symbol::Symbol;
use mutsu_core::regex_syntax::rule_call_sites::calls_rule;

impl Compiler {
    /// Record the plain routines `stmts` declares at its top level as bindings
    /// of the scope it is compiled in: the innermost active scope, or the one
    /// about to be entered when its frame is still pending (a `for` body hoists
    /// before its frame is pushed).
    ///
    /// Cost: O(n * d), n = `stmts`, d = routines recorded so far (a short list).
    pub(super) fn note_block_lexsubs(&mut self, stmts: &[Stmt]) {
        let level = self.declaring_level();
        for name in self.hidden_routines_of(stmts) {
            self.note_hidden_decl(level, name);
        }
        for stmt in stmts {
            if let Some(name) =
                Self::plain_lexsub_name(stmt).or_else(|| self.hiding_our_sub(stmt, level))
                && !self.block_lexsub_decls.contains(&(level, name))
            {
                self.block_lexsub_decls.push((level, name));
                self.note_multi_decl(stmt, level);
                if matches!(stmt, Stmt::TokenDecl { .. } | Stmt::RuleDecl { .. })
                    && !self.lexical_rules.contains(&name)
                {
                    self.lexical_rules.push(name);
                }
            }
        }
    }

    /// Record the routines of a mainline that a scope
    /// further in declares again. The registry answers such a name with the
    /// block's routine while the block runs, so a closure of the mainline that
    /// is called from there has to hold the one it means (#26024).
    // Cost: O(1) for a unit that hides no routine; else as
    // `hidden_routines_of`.
    pub(super) fn note_hidden_lexsubs(&mut self, stmts: &[Stmt]) {
        if self.unit_writes.hidden_routines.is_empty() {
            return;
        }
        let level = self.declaring_level();
        self.hidden_lexsub_level = Some(level);
        let hidden = self.hidden_routines_of(stmts);
        for stmt in stmts {
            let Some(name) = Self::hideable_name(stmt).filter(|name| hidden.contains(name)) else {
                continue;
            };
            self.note_hidden_decl(level, name);
            self.note_multi_decl(stmt, level);
            if Self::plain_lexsub_name(stmt).is_some() {
                self.note_block_lexsubs(std::slice::from_ref(stmt));
            } else if !self.block_lexsub_decls.contains(&(level, name)) {
                self.block_lexsub_decls.push((level, name));
            }
        }
    }

    /// Record that `stmt`, a statement of `level`, declares a `multi`, if it
    /// does.
    // Cost: O(d), d = the `multi`s recorded.
    fn note_multi_decl(&mut self, stmt: &Stmt, level: usize) {
        if let Stmt::SubDecl {
            name, multi: true, ..
        } = stmt
            && !self.scope_multi_decls.contains(&(level, *name))
        {
            self.scope_multi_decls.push((level, *name));
        }
    }

    /// Record that a scope further in hides the routine `name` of `level`.
    // Cost: O(h), h = the names recorded.
    fn note_hidden_decl(&mut self, level: usize, name: Symbol) {
        if !self.hidden_lexsub_decls.contains(&(level, name)) {
            self.hidden_lexsub_decls.push((level, name));
        }
    }

    /// The name of a routine that a closure holds when a scope further in
    /// hides it: those of [`Self::plain_lexsub_name`], and an `our` or
    /// exported sub, whose code object is as fixed.
    // Cost: O(t), t = the traits.
    fn hideable_name(stmt: &Stmt) -> Option<Symbol> {
        Self::plain_lexsub_name(stmt).or_else(|| match stmt {
            Stmt::SubDecl {
                name,
                name_expr: None,
                signature_alternates,
                custom_traits,
                ..
            } if signature_alternates.is_empty()
                && custom_traits.iter().all(|(t, _)| t.starts_with("__"))
                && Self::plain_lexsub_ident(*name) =>
            {
                Some(*name)
            }
            _ => None,
        })
    }

    /// Which declaration the routine or rule `name` means here, for a body
    /// written here.
    // Cost: O(r), r = the routines and rules of the open scopes.
    pub(super) fn lexsub_origin_here(&self, name: Symbol) -> LexsubOrigin {
        let routines = self.scope_routine_decls.iter();
        let nearest = routines
            .chain(&self.scope_rule_decls)
            // A routine further down the scope is recorded here only.
            .chain(&self.block_lexsub_decls)
            .filter(|(_, decl)| *decl == name)
            .map(|(level, _)| *level)
            .max();
        match nearest {
            None => LexsubOrigin::Outer,
            Some(level) if self.scope_multi_decls.contains(&(level, name)) => LexsubOrigin::Multi,
            Some(_) => LexsubOrigin::Own,
        }
    }

    /// Record which declarations the routines mean that `nested`, a body
    /// written here, holds (`CompiledCode::lexsub_origins`).
    // Cost: O(n * r), n = the routines it holds, r = those of the open scopes.
    pub(super) fn note_lexsub_origins(&self, nested: &mut crate::opcode::CompiledCode) {
        nested.lexsub_origins = nested
            .lexsub_refs
            .iter()
            .map(|name| (*name, self.lexsub_origin_here(*name)))
            .filter(|(_, origin)| *origin != LexsubOrigin::Own)
            .collect();
    }

    /// The routines `body` declares that a scope further in hides. The
    /// declaration that hides one is not hidden itself.
    // Cost: O(1) for a unit that hides no routine; else O(d * h), d = the
    // statements of `body`, h = the names hidden in the unit, and for a body
    // that declares such a name O(n), n = its size.
    pub(super) fn hidden_routines_of(&self, body: &[Stmt]) -> Vec<Symbol> {
        let of_unit = &self.unit_writes.hidden_routines;
        if of_unit.is_empty() {
            return Vec::new();
        }
        let named: Vec<Symbol> = body
            .iter()
            .filter_map(Self::hideable_name)
            .filter(|name| of_unit.contains(name))
            .collect();
        if named.is_empty() {
            return named;
        }
        let (hidden, _) = hidden_routines(body);
        named
            .into_iter()
            .filter(|name| hidden.contains(name))
            .collect()
    }

    /// Whether the sub `name` declared in this block holds the routines around
    /// it, as an `our sub` does: one of them is hidden by a scope further in,
    /// from which the sub may be called (#26024). Not when `name` is hidden
    /// too: what a sub holds is kept by its name and body, which a hiding sub
    /// of the same text shares.
    // Cost: O(1) for a unit that hides no routine; else O(d * (h + s)), d = the
    // routines recorded, h = the names hidden in the unit, s = the routines of
    // the active scopes.
    pub(super) fn holds_hidden_lexsubs(&self, name: Symbol) -> bool {
        let hidden = &self.unit_writes.hidden_routines;
        if hidden.is_empty() || hidden.contains(&name) {
            return false;
        }
        // A sub of the unit's own scope sees the unit's routines while a block
        // or a type hides one (`runtime/block_routine_shadow.rs`), but not its
        // operators and rules.
        let of_unit = self.decl_scope_depth == 0
            && !self.in_eval_unit
            && !self.lexically_in_block
            && !self.in_closure_body
            && !self.is_routine
            && !self.lexically_in_routine;
        let is_hidden = |decl: Symbol| {
            hidden.contains(&decl)
                && (!of_unit
                    || self.unit_writes.hidden_in_routines.contains(&decl)
                    || self.lexical_rules.contains(&decl)
                    || !Self::plain_lexsub_ident(decl))
        };
        let nearest = |level: usize, name: Symbol| {
            let mut nearer = self.scope_routine_decls.iter();
            !nearer.any(|&(at, decl)| decl == name && at > level)
        };
        self.block_lexsub_decls.iter().any(|&(level, decl)| {
            self.hidden_lexsub_decls.contains(&(level, decl))
                && is_hidden(decl)
                && nearest(level, decl)
        })
    }

    /// Record all routines of a block in a package body at the block's entry
    /// when it declares an `our` or exported sub: that one holds the bindings
    /// of its siblings, those declared after it too. So does every sub of a
    /// block with a routine that a scope further in hides, or that hides one
    /// around the block itself: a closure before the declaration would hold
    /// the hidden one.
    // Cost: O(n) as `note_block_lexsubs`, and one pass over `stmts`.
    pub(super) fn note_lexsubs_of_escaping_subs(&mut self, stmts: &[Stmt]) {
        let escapes = |stmt: &Stmt| {
            matches!(stmt, Stmt::SubDecl { scope, is_export, .. }
                if *scope == crate::ast::SubScope::Our || *is_export)
        };
        if (self.decl_scope_depth > 0 || self.is_closure_block)
            && (self.our_sub_outlives_block() && stmts.iter().any(escapes)
                || !self.hidden_routines_of(stmts).is_empty()
                || self.hides_held_lexsub(stmts))
        {
            self.note_block_lexsubs(stmts);
        }
    }

    /// Whether `stmts`, the statements of a block, declare a routine of a name
    /// that closures here hold for a scope around the block.
    // Cost: O(1) when they hold none; else O(n * r), n = `stmts`, r = those held.
    fn hides_held_lexsub(&self, stmts: &[Stmt]) -> bool {
        if self.enclosing_lexsubs.is_empty() && self.block_lexsub_decls.is_empty() {
            return false;
        }
        let held = |name: &Symbol| {
            self.enclosing_lexsubs.contains(name)
                || self.block_lexsub_decls.iter().any(|(_, decl)| decl == name)
        };
        stmts
            .iter()
            .filter_map(Self::hideable_name)
            .any(|name| held(&name))
    }

    /// Record the routines the routine body `body` declares that the
    /// frame-lexical pass (ADR-0113) will leave to the registry, as an `EVAL`
    /// or a `gather` in the body makes it do. Their registry entries go when
    /// the call returns, so the closures of the body read them as bindings,
    /// like a block's.
    // Cost: O(1) for a body that declares no routine, else O(n), n = size of
    // `body`'s AST.
    pub(super) fn note_registered_lexsubs(&mut self, body: &[Stmt]) {
        let declares = |stmt: &Stmt| {
            matches!(
                stmt,
                Stmt::SubDecl { .. } | Stmt::TokenDecl { .. } | Stmt::RuleDecl { .. }
            )
        };
        if !body.iter().any(declares) {
            return;
        }
        let frame_lexical = self.frame_lexical_names(body).0;
        let registered = self.registered_for_state(body);
        let mut names: Vec<Symbol> = body
            .iter()
            .filter(|stmt| declares(stmt))
            .filter_map(Self::plain_lexsub_name)
            .filter(|name| !frame_lexical.contains(name) || registered.contains(name))
            .collect();
        if names.is_empty() {
            return;
        }
        let mut apart = NamedApart::of(&names);
        for stmt in body {
            apart.visit_stmt(stmt);
        }
        // A rule reaches the rules around it through its captured scope, so a
        // rule's name is served by the binding everywhere.
        let is_rule = |name: &Symbol| {
            body.iter().any(|stmt| {
                matches!(stmt, Stmt::TokenDecl { name: own, .. } | Stmt::RuleDecl { name: own, .. } if own == name)
            })
        };
        let apart = apart.found;
        names.retain(|name| !apart.contains(name) || is_rule(name));
        let level = self.declaring_level();
        for name in names {
            if !self.block_lexsub_decls.contains(&(level, name)) {
                self.block_lexsub_decls.push((level, name));
                self.registered_lexsubs.push(name);
            }
        }
    }

    /// The routines `body` declares that need a registration for each call of
    /// the body because of a `state` variable (`registers_its_activation`), and
    /// those that call one of them.
    // Cost: O(n) without a stateful routine, n = size of `body`'s AST; else
    // O(r^2 * n), r = the routines.
    fn registered_for_state(&self, body: &[Stmt]) -> Vec<Symbol> {
        // The candidates of a `multi` are bound through their family.
        let subs = || {
            body.iter()
                .filter(|s| matches!(s, Stmt::SubDecl { multi: false, .. }))
        };
        let mut found: Vec<Symbol> = subs()
            .filter(|stmt| declares_stateful_routine(stmt))
            .filter_map(Self::plain_lexsub_name)
            .collect();
        let mut at = 0;
        while let Some(called) = found.get(at).copied() {
            at += 1;
            for stmt in subs() {
                if let Some(name) = Self::plain_lexsub_name(stmt)
                    && !found.contains(&name)
                    && called.with_str(|called| stmt_names(stmt, called))
                {
                    found.push(name);
                }
            }
        }
        found
    }

    /// Let this unit's code reach the routines `names` of the scopes around
    /// it through their `&name` bindings: an `EVAL`'s unit
    /// (`CompiledCode::eval_scopes`), a body compiled again at run time.
    // Cost: O(n * m), n = `names`, m = the names seeded.
    pub fn seed_enclosing_lexsubs(&mut self, names: impl IntoIterator<Item = Symbol>) {
        for name in names {
            if !self.enclosing_lexsubs.contains(&name) {
                self.enclosing_lexsubs.push(name);
                self.note_lexsub_ref(name);
            }
        }
    }

    /// [`Self::seed_enclosing_lexsubs`] for a compiler that compiled another
    /// unit before, whose names it forgets.
    // Cost: as `seed_enclosing_lexsubs`.
    pub fn reseed_enclosing_lexsubs(&mut self, names: Vec<Symbol>) {
        self.enclosing_lexsubs.clear();
        self.seed_enclosing_lexsubs(names);
    }

    /// [`Self::seed_enclosing_lexsubs`] for an `EVAL`'s unit `body`: a routine
    /// the unit declares itself hides the outer one.
    // Cost: O(n * (m + s)), n = `names`, m = the names seeded, s = the unit's
    // top-level statements.
    pub fn seed_eval_lexsubs(&mut self, names: impl IntoIterator<Item = Symbol>, body: &[Stmt]) {
        let own = |name: &Symbol| {
            crate::ast::scope_members(body).any(|stmt| match stmt {
                Stmt::SubDecl { name: own, .. }
                | Stmt::ProtoDecl { name: own, .. }
                | Stmt::TokenDecl { name: own, .. }
                | Stmt::RuleDecl { name: own, .. } => own == name,
                _ => false,
            })
        };
        self.seed_enclosing_lexsubs(names.into_iter().filter(|name| !own(name)));
    }

    /// The name of a declaration a closure may read as a lexical binding: a
    /// `sub` or `multi` with a plain identifier name,
    /// not `our`-scoped, exported, or carrying a user
    /// trait or alternate signatures. Anything else keeps the by-name
    /// dispatch. A `multi`'s binding is its family's dispatcher value, which
    /// holds every candidate visible at the block, an outer scope's included
    /// (`sub_value_from_multi_candidates`; ADR-12529 phase 2, slice 6).
    fn plain_lexsub_name(stmt: &Stmt) -> Option<Symbol> {
        // A `my token` / `my rule` is a `my &name` binding as well (#21762):
        // its Regex is read through the binding like a routine's code object.
        if let Stmt::TokenDecl {
            name,
            multi: false,
            is_my: true,
            is_export: false,
            ..
        }
        | Stmt::RuleDecl {
            name,
            multi: false,
            is_my: true,
            is_export: false,
            ..
        } = stmt
        {
            return Self::plain_lexsub_ident(*name).then_some(*name);
        }
        let Stmt::SubDecl {
            name,
            name_expr: None,
            is_export: false,
            signature_alternates,
            scope,
            custom_traits,
            ..
        } = stmt
        else {
            return None;
        };
        if !signature_alternates.is_empty()
            || *scope == crate::ast::SubScope::Our
            || custom_traits.iter().any(|(t, _)| !t.starts_with("__"))
        {
            return None;
        }
        (Self::plain_lexsub_ident(*name) || name.with_str(is_new_operator)).then_some(*name)
    }

    /// The name of an `our sub` declared at `level` that hides a routine of a
    /// scope around it: past the block the name means that one again, so the
    /// closures of the block read this one as a binding too.
    // Cost: O(r), r = the routines declared around; O(1) for another statement.
    fn hiding_our_sub(&self, stmt: &Stmt, level: usize) -> Option<Symbol> {
        let Stmt::SubDecl {
            name,
            name_expr: None,
            is_export: false,
            multi: false,
            scope: crate::ast::SubScope::Our,
            signature_alternates,
            custom_traits,
            ..
        } = stmt
        else {
            return None;
        };
        let hides = self
            .scope_routine_decls
            .iter()
            .any(|(at, decl)| *at < level && decl == name)
            || self
                .inherited_scope_routine_decls
                .iter()
                .any(|(_, decl)| decl == name);
        (hides
            && signature_alternates.is_empty()
            && custom_traits.iter().all(|(t, _)| t.starts_with("__"))
            && Self::plain_lexsub_ident(*name))
        .then_some(*name)
    }

    /// Whether `name` is a plain identifier. A builtin's name counts: past the
    /// block the call would reach the builtin instead (#23668).
    fn plain_lexsub_ident(name: Symbol) -> bool {
        name.with_str(|n| {
            n.starts_with(|c: char| c.is_alphabetic() || c == '_')
                && n.chars()
                    .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''))
        })
    }

    /// Hand a closure body's compiler the block-declared routines visible at
    /// its definition: the enclosing compilations' and this one's active
    /// records, minus a name an active scope here redeclares as something
    /// else (a `multi`, an `our sub`), which shadows the outer binding.
    ///
    /// Cost: O(e + b * r), e = inherited names, b = this compilation's
    /// records, r = its active routine declarations.
    pub(super) fn inherit_block_lexsubs(&self, sub: &mut Compiler) {
        sub.enclosing_lexsubs = self.lexsubs_in_scope();
        sub.lexical_rules.clone_from(&self.lexical_rules);
        sub.enclosing_rules.clone_from(&self.enclosing_rules);
    }

    /// Hand a named sub's compiler the `my regex`es of the blocks around it.
    /// It reaches their routines by name.
    // Cost: O(1) without one, else as `lexsubs_in_scope`.
    pub(super) fn inherit_lexical_rules(&self, sub: &mut Compiler) {
        if self.lexical_rules.is_empty() {
            return;
        }
        let mut names = self.lexsubs_in_scope();
        names.retain(|name| self.lexical_rules.contains(name));
        sub.enclosing_lexsubs = names;
        sub.lexical_rules.clone_from(&self.lexical_rules);
    }

    /// Note the enclosing blocks' routines among the `captures` of a regex
    /// literal compiled here ([`Self::note_lexsub_ref`]).
    // Cost: O(c * r), c = the captures, r = as `reads_enclosing_lexsub`.
    pub(super) fn note_regex_lexsubs(&mut self, captures: &[(Symbol, u32)]) {
        for (amp, slot) in captures {
            if *slot != crate::opcode::LEXSUB_BINDING {
                continue;
            }
            let name = amp.with_str(|n| Symbol::intern(n.trim_start_matches('&')));
            if self.reads_enclosing_lexsub(name) {
                self.note_lexsub_ref(name);
            }
        }
    }

    /// The block-declared routines visible here, as
    /// [`Self::inherit_block_lexsubs`] hands them on.
    // Cost: O(e + b * r + n * s), as `inherit_block_lexsubs`, plus the scope
    // frames `s` per name kept.
    pub(super) fn lexsubs_in_scope(&self) -> Vec<Symbol> {
        if self.enclosing_lexsubs.is_empty() && self.block_lexsub_decls.is_empty() {
            return Vec::new();
        }
        let mut names: Vec<Symbol> = self
            .enclosing_lexsubs
            .iter()
            .copied()
            .filter(|n| !self.scope_routine_decls.iter().any(|(_, d)| d == n))
            .collect();
        for &(_, name) in &self.block_lexsub_decls {
            if !names.contains(&name) {
                names.push(name);
            }
        }
        // `my &g` of a nearer scope is what the name means here.
        names.retain(|name| {
            name.with_str(|n| self.amp_binding_state(n) != super::AmpBinding::Visible)
                && !self.import_hides_operator(*name)
        });
        names
    }

    /// The routines an `EVAL` called here gets bindings of. The mainline's own
    /// get none: the binding stays in the env, where it would be taken for the
    /// routine of a scope further in that hides the mainline's.
    // Cost: as `lexsubs_in_scope`, plus O(n * r), n = its names, r = the
    // routines recorded.
    pub(super) fn lexsubs_for_eval_site(&self) -> Vec<Symbol> {
        let mut names = self.lexsubs_in_scope();
        self.leave_out_mainline_lexsubs(&mut names);
        names
    }

    /// Take the mainline's own hidden routines out of `names`.
    // Cost: O(1) for a unit that hides none; else O(n * r), n = `names`, r =
    // the routines recorded.
    pub(super) fn leave_out_mainline_lexsubs(&self, names: &mut Vec<Symbol>) {
        let Some(level) = self.hidden_lexsub_level else {
            return;
        };
        names.retain(|name| {
            let mut decls = self.block_lexsub_decls.iter();
            self.enclosing_lexsubs.contains(name) || decls.any(|(at, n)| n == name && *at != level)
        });
    }

    /// The block-declared routines a method of the type being compiled reaches:
    /// those visible at the type, minus what its body or a `my &name` hides.
    // Cost: O(n * (t + s)), n = the visible routines, t = the routines of the
    // type body, s = the code variables in scope.
    pub(super) fn lexsubs_for_methods(&self) -> Vec<Symbol> {
        let mut names = self.lexsubs_in_scope();
        if names.is_empty() {
            return names;
        }
        let vars = self.visible_code_var_names();
        names.retain(|name| {
            !self.type_body_routine_names.contains(name)
                && !name.with_str(|n| vars.contains(format!("&{n}").as_str()))
        });
        names
    }

    /// The routines, code variables and terms (`constant c`, `my \c`) of the
    /// scopes around a regex literal that its code may name, the former by
    /// `&name` and a term by its key, and the rules it may call as `<name>`:
    /// the code is compiled when it first runs, wherever the regex is matched,
    /// so the literal holds their bindings as a closure would. A name the
    /// pattern merely mentions is captured too, which costs an entry and
    /// changes nothing. A `my regex` of those scopes is held as well when the
    /// pattern calls it (`<name>`), for the call to reach that very rule
    /// (`regex_held_rules`).
    // `<&name>` calls one too.
    // Cost: O(1) for a pattern without a block, an interpolation or a rule
    // call, else O(n * p), n = the routines, rules, code variables and terms in
    // scope, p = `pattern`.
    pub(super) fn regex_code_routine_captures(&self, pattern: &str) -> Vec<(Symbol, u32)> {
        let runs_code = pattern.contains(['{', '(', '&']);
        if !runs_code && !pattern.contains('<') {
            return Vec::new();
        }
        let vars = self.visible_code_var_names();
        let mut captures: Vec<(Symbol, u32)> = vars
            .iter()
            .filter(|amp| {
                runs_code
                    && contains_word(pattern, &amp[1..])
                    && Self::plain_lexsub_ident(Symbol::intern(&amp[1..]))
            })
            .map(|amp| {
                let slot = self.local_map.get(amp.as_str()).copied();
                (
                    Symbol::intern(amp),
                    slot.unwrap_or(crate::opcode::NOT_A_LOCAL),
                )
            })
            .collect();
        let mut names = self.lexsubs_in_scope();
        for &rule in &self.enclosing_rules {
            if !names.contains(&rule) {
                names.push(rule);
            }
        }
        for name in names {
            let amp = format!("&{name}");
            if !vars.contains(&amp)
                && ((runs_code && contains_word(pattern, name.as_str()))
                    || calls_rule(pattern, name.as_str()))
            {
                captures.push((Symbol::intern(&amp), crate::opcode::LEXSUB_BINDING));
            }
        }
        let terms = [
            &self.sigilless_locals,
            &self.enclosing_sigilless,
            &self.constant_vars_in_scope,
            &self.enclosing_term_constants,
        ];
        for name in terms.into_iter().flatten() {
            if runs_code && contains_word(pattern, name) {
                let key = crate::term_names::term_key(name);
                let slot = self.local_map.get(key.as_str()).copied();
                captures.push((
                    Symbol::intern(&key),
                    slot.unwrap_or(crate::opcode::NOT_A_LOCAL),
                ));
            }
        }
        // A routine of the package that hides a code variable around it.
        if runs_code {
            let scopes = self.enclosing_scopes.iter().chain(&self.local_scopes);
            for name in scopes
                .flat_map(|frame| frame.keys())
                .filter_map(|key| key.strip_prefix('&'))
                .filter(|name| contains_word(pattern, name) && self.hides_package_variable(name))
            {
                let amp = crate::symbol::amp_sym(Symbol::intern(name));
                if !captures.iter().any(|(held, _)| *held == amp) {
                    captures.push((amp, crate::opcode::PACKAGE_SUB_BINDING));
                }
            }
        }
        // A set's order must not reach the compiled code.
        captures.sort_by_key(|(name, _)| name.as_str());
        captures.dedup();
        captures
    }

    /// Those of [`Self::regex_code_routine_captures`] that `pattern` calls as
    /// a rule (`<name>`). A body compiled again at run time (the inline `map`
    /// path) knows the names of the scopes around it but not which of them is
    /// a `my regex`: the binding says so when the pattern runs
    /// (`hold_rule_binding`).
    // Cost: O(1) for a pattern without a `<`, else as
    // `regex_code_routine_captures`.
    pub(super) fn regex_rule_captures(&self, pattern: &str) -> Vec<(Symbol, u32)> {
        if !pattern.contains('<') {
            return Vec::new();
        }
        let mut captures = self.regex_code_routine_captures(pattern);
        captures.retain(|(amp, slot)| {
            *slot == crate::opcode::LEXSUB_BINDING
                && amp.with_str(|amp| calls_rule(pattern, amp.trim_start_matches('&')))
        });
        captures
    }

    /// Whether a regex written here holds the rule `name` it calls
    /// ([`Self::regex_rule_captures`]).
    // Cost: O(r), r = the rules noted, plus `lexsubs_in_scope` for a block's.
    pub(super) fn is_scope_rule(&self, name: Symbol) -> bool {
        self.enclosing_rules.contains(&name)
            || (self.lexical_rules.contains(&name) && self.lexsubs_in_scope().contains(&name))
    }

    /// The `captures` of the rule `name`'s declaration, minus its own binding
    /// and its `params`.
    // Cost: O(c * p), c = the captures, p = the parameters.
    pub(super) fn without_own_names(
        captures: Option<std::sync::Arc<Vec<(Symbol, u32)>>>,
        name: Symbol,
        params: &[String],
    ) -> Option<std::sync::Arc<Vec<(Symbol, u32)>>> {
        let own_binding = crate::symbol::amp_sym(name);
        let own = |held: Symbol| {
            held == own_binding
                || held.with_str(|held| {
                    params
                        .iter()
                        .any(|param| held == param.trim_start_matches('$'))
                })
        };
        let mut captures = captures?;
        if captures.iter().any(|(held, _)| own(*held)) {
            std::sync::Arc::make_mut(&mut captures).retain(|(held, _)| !own(*held));
        }
        (!captures.is_empty()).then_some(captures)
    }

    /// Compile the body of the routine `sub`, whose rules (`my regex g`) and
    /// those of the routines around it its regex literals may call.
    // Cost: O(r + n), r = the rules around it, n = the body's statements.
    pub(super) fn hand_rules_to(&self, sub: &mut Compiler, body: &[Stmt]) {
        sub.enclosing_rules.clone_from(&self.enclosing_rules);
        sub.note_body_rules(body);
    }

    /// Note the rules `body`, the body being compiled, declares.
    // Cost: O(n * r), n = the body's statements, r = the rules noted.
    pub(super) fn note_body_rules(&mut self, body: &[Stmt]) {
        for stmt in body {
            if super::helpers_ast_utils::is_lexical_rule_decl(stmt)
                && let Some(name) = Self::plain_lexsub_name(stmt)
                && !self.enclosing_rules.contains(&name)
            {
                self.enclosing_rules.push(name);
            }
        }
    }

    /// Whether `name` (with its `&`) is a routine's name rather than a code
    /// variable in scope here, so that an assignment to it is refused. A
    /// `my &k` of an enclosing frame or package body is an ordinary container.
    // Cost: a few set probes, and that of `declares_routine_here`.
    pub(super) fn code_name_is_routine(&self, name: &str) -> bool {
        name.starts_with('&')
            && !name.contains("::")
            && !self.local_map.contains_key(name)
            && (self.declares_routine_here(name)
                || (!self.enclosing_local_names.contains(name)
                    && !self.code.outer_code_var_names.contains(name)))
            && !self.package_body_lexicals.contains(name)
            && !self.class_body_static_code_vars.contains(name)
            && !self.class_body_our_code_vars.contains(name)
            && !name.starts_with("&!")
    }

    /// Whether this body declares the routine of `name` (with its `&`), which
    /// hides a variable of a scope further out.
    // Cost: O(r), r = active routine declarations.
    fn declares_routine_here(&self, name: &str) -> bool {
        let bare = Symbol::intern(&name[1..]);
        let mut own = self.scope_routine_decls.iter();
        own.any(|(_, decl)| *decl == bare)
    }

    /// Whether a bare `name` read here names a routine an enclosing block
    /// declared (see the module doc): this closure body inherited it and
    /// declares no routine or `&name` binding of that name itself.
    ///
    /// Cost: O(e + r), e = inherited names, r = active routine declarations;
    /// O(1) outside a closure nested in a declaring block.
    pub(super) fn reads_enclosing_lexsub(&self, name: Symbol) -> bool {
        !self.enclosing_lexsubs.is_empty()
            && self.enclosing_lexsubs.contains(&name)
            && !self.scope_routine_decls.iter().any(|(_, d)| *d == name)
            && !self.scope_rule_decls.iter().any(|(_, d)| *d == name)
            && !self
                .local_map
                .contains_key(crate::symbol::amp_sym(name).as_str())
    }

    /// Whether `&name` read here means a routine of this body that hides one
    /// of a block around the body. Another read of the body can mean the hidden
    /// one, whose binding the body holds under the same name.
    // Cost: as `reads_enclosing_lexsub`.
    pub(super) fn hides_enclosing_lexsub(&self, name: &str) -> bool {
        if self.enclosing_lexsubs.is_empty() {
            return false;
        }
        let name = Symbol::intern(name);
        let mut own = self
            .scope_routine_decls
            .iter()
            .chain(&self.scope_rule_decls);
        self.enclosing_lexsubs.contains(&name) && own.any(|(_, decl)| *decl == name)
    }

    /// Whether `&name` read here means a routine that hides a code variable or
    /// a held routine of a scope around it: one of this body
    /// ([`Self::hides_enclosing_lexsub`]) or of the package it stands in.
    // Cost: as `reads_enclosing_lexsub` and `amp_binding_state`.
    pub(super) fn hides_held_code(&self, name: &str) -> bool {
        self.hides_enclosing_lexsub(name)
            || self.amp_binding_state(name) == super::AmpBinding::ShadowedByRoutine
                && !self.reads_enclosing_lexsub(Symbol::intern(name))
    }

    /// Whether `&name` here means a routine of the package that hides a code
    /// variable around the package, not a routine of this body.
    // Cost: as `hides_held_code`, plus O(r), r = this body's routines.
    pub(super) fn hides_package_variable(&self, name: &str) -> bool {
        let sym = Symbol::intern(name);
        !self
            .scope_routine_decls
            .iter()
            .any(|(_, decl)| *decl == sym)
            && !self.enclosing_lexsubs.contains(&sym)
            && self.hides_held_code(name)
    }

    /// The slot a `&name` read or call here takes its value from: the one of
    /// the `my &name` of this body. A routine of a nearer block hides the
    /// variable, and the read resolves it ([`OpCode::NO_CODE_SLOT`]).
    // Cost: O(1) without a slot, else as `amp_binding_state`.
    pub(super) fn code_var_slot(&self, name: &str) -> Option<u32> {
        let amp = crate::symbol::amp_sym(Symbol::intern(name));
        let slot = self.local_map.get(amp.as_str()).copied()?;
        let hidden = self.amp_binding_state(name) == super::AmpBinding::ShadowedByRoutine;
        Some(if hidden {
            crate::opcode::OpCode::NO_CODE_SLOT
        } else {
            slot
        })
    }

    /// Note that this chunk reads the enclosing block's routine `name`
    /// through its binding (`CompiledCode::lexsub_refs`).
    pub(super) fn note_lexsub_ref(&mut self, name: Symbol) {
        if !self.code.lexsub_refs.contains(&name) {
            self.code.lexsub_refs.push(name);
        }
    }

    /// [`Self::note_lexsub_ref`] for a `&name` read or call when `name` is an
    /// enclosing block's routine.
    ///
    /// Cost: O(1) outside a closure nested in a declaring block, else as
    /// [`Self::reads_enclosing_lexsub`].
    pub(super) fn note_lexsub_code_var(&mut self, name: &str) {
        if self.enclosing_lexsubs.is_empty() {
            return;
        }
        let sym = Symbol::intern(name);
        if self.reads_enclosing_lexsub(sym) {
            self.note_lexsub_ref(sym);
        }
    }

    /// Note the enclosing blocks' operators a metaoperator `expr` applies
    /// (`[§]`, `X§`, `>>§`): the run time finds an operator by its spelling, so
    /// the closure holds the binding. An operator the spelling merely contains
    /// is held too, which costs an entry and changes nothing.
    // Cost: O(1) for any other expression, else O(e * n), e = the enclosing
    // routines, n = the spelling's length.
    pub(super) fn note_metaop_lexsubs(&mut self, expr: &Expr) {
        let (category, spelled) = match expr {
            Expr::Reduction { op, .. } | Expr::HyperOp { op, .. } | Expr::MetaOp { op, .. } => {
                ("infix", op.as_str())
            }
            Expr::InfixFunc {
                name,
                modifier: Some(_),
                ..
            } => ("infix", name.as_str()),
            // `§«@a` is `__mutsu_hyper_prefix("§", @a)`.
            Expr::Call { name, args, .. } if name.as_str() == "__mutsu_hyper_prefix" => {
                match args.first() {
                    Some(Expr::Literal(op)) => ("prefix", op.as_str().unwrap_or_default()),
                    _ => return,
                }
            }
            Expr::HyperMethodCall { name, .. } => match name.as_str().strip_prefix("postfix:<") {
                Some(op) => ("postfix", op),
                None => return,
            },
            _ => return,
        };
        let applied: Vec<Symbol> = self
            .enclosing_lexsubs
            .iter()
            .copied()
            .filter(|name| {
                name.with_str(|name| {
                    is_new_operator(name)
                        && name
                            .strip_prefix(category)
                            .and_then(|rest| rest.strip_prefix(":<")?.strip_suffix('>'))
                            .is_some_and(|own| spelled.contains(own))
                })
            })
            .collect();
        for name in applied {
            self.note_lexsub_code_var(name.as_str());
        }
    }

    /// Compile the next whole compilation as a closure body's block (see
    /// `Compiler::top_level_is_block_body`).
    pub fn compile_as_block_body(&mut self) {
        self.top_level_is_block_body = true;
    }

    /// Compile the body's tail subscript as the element container it denotes
    /// (`rw_tail`, subscripts only), as for a `.map` block (#16919).
    pub fn compile_tail_subscript_as_container(&mut self) {
        self.rw_tail = true;
        self.rw_tail_elems_only = true;
    }

    /// With [`Self::compile_tail_subscript_as_container`]: a bare tail naming a
    /// plain `my` scalar the body declares at its top level
    /// (`.map(-> $k { my $x = 3; $x })`) is that variable's container too, as
    /// the closure compile hands it out (#17094). Each call declares a fresh
    /// one, so the containers a chunked map collects never alias. A `state`,
    /// `our`, dynamic or bound (`:=`) variable, an outer variable, the topic
    /// and a parameter stay values: the inline loop evaluates several
    /// elements before they are stored, so one shared container would be
    /// collected several times (`{ $acc += $_; $acc }`).
    // Cost: O(s), s = the body's top-level statements.
    pub fn compile_tail_local_var_as_container(&mut self, body: &[Stmt]) {
        self.rw_tail_fresh_vars = body
            .iter()
            .filter_map(|stmt| match stmt {
                Stmt::VarDecl {
                    name,
                    is_state: false,
                    is_our: false,
                    is_dynamic: false,
                    constant: None,
                    bind: None,
                    ..
                } if !name.starts_with(['@', '%', '&', '\\']) => Some(name.clone()),
                _ => None,
            })
            .collect();
    }
}

/// Whether `name` is the routine of an operator the language does not have
/// (`infix:<§>`): its uses call the routine by name, unlike those of a built-in
/// operator, which have their own lookup (`block_operator_sets`).
// Cost: O(n), n = `name`'s length.
fn is_new_operator(name: &str) -> bool {
    use crate::compiled_operator as op;
    let Some((category, spelled)) = name.split_once(":<") else {
        return false;
    };
    let Some(spelled) = spelled.strip_suffix('>') else {
        return false;
    };
    match category {
        "infix" => !op::is_builtin_infix(spelled),
        "prefix" => !op::is_builtin_prefix(spelled),
        "postfix" => !op::is_builtin_postfix(spelled),
        "circumfix" => !op::is_builtin_circumfix(spelled),
        "postcircumfix" => !matches!(
            spelled,
            "[ ]" | "{ }" | "< >" | "« »" | "<< >>" | "( )" | "[; ]" | "{; }"
        ),
        "term" => true,
        _ => false,
    }
}

/// The name of the routine a statement declares.
// Cost: O(1).
fn declared_routine(stmt: &Stmt) -> Option<Symbol> {
    match stmt {
        Stmt::SubDecl { name, .. } | Stmt::TokenDecl { name, .. } | Stmt::RuleDecl { name, .. } => {
            Some(*name)
        }
        _ => None,
    }
}

/// Collects the routines that a scope declares while a scope around it
/// declares one of the same name. A routine in the body of a named one is left
/// out where it goes in no registry, and so hides nothing from the code called
/// while it is there (`frame_lexical_routines.rs`).
#[derive(Default)]
struct HiddenRoutines {
    /// The routines of the scopes open around the visited node.
    open: Vec<Symbol>,
    found: Vec<Symbol>,
    /// Those of `found` that a scope in a routine or a closure hides.
    in_routines: Vec<Symbol>,
    /// How many routines and closures are open around the visited node.
    routines: usize,
    /// The body of the named routine that is visited next, by its address.
    routine_body: Option<*const Stmt>,
}

impl HiddenRoutines {
    /// Whether `name`, declared in the routine body `body`, can be reached by
    /// its name from outside of it while the routine runs.
    // Cost: O(n), n = size of `body`.
    fn is_registered(body: &[Stmt], name: Symbol) -> bool {
        let plain = |stmt: &Stmt| match stmt {
            Stmt::SubDecl {
                scope,
                custom_traits,
                is_export: false,
                ..
            } => scope.is_lexical() && custom_traits.is_empty() && !declares_stateful_routine(stmt),
            _ => false,
        };
        let mut decls = body.iter().filter(|s| declared_routine(s) == Some(name));
        if !decls.all(plain) {
            return true;
        }
        let mut scan = AstScan {
            names: std::iter::once(name.resolve()).collect(),
            ..AstScan::default()
        };
        scan.scan(body);
        scan.reject_all || scan.rejected.contains(name.as_str())
    }
}

impl<'ast> Visit<'ast> for HiddenRoutines {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::SubDecl { body, .. } | Stmt::MethodDecl { body, .. } = stmt {
            self.routine_body = Some(body.as_ptr());
            self.routines += 1;
            walk_stmt(self, stmt);
            self.routines -= 1;
            return;
        }
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        self.routines += 1;
        walk_expr(self, expr);
        self.routines -= 1;
    }

    fn visit_stmts(&mut self, body: &'ast [Stmt]) {
        let outer = self.open.len();
        let of_routine = self.routine_body == Some(body.as_ptr());
        for name in body.iter().filter_map(declared_routine) {
            let list = match self.routines {
                0 => &self.found,
                _ => &self.in_routines,
            };
            if self.open[..outer].contains(&name)
                && !list.contains(&name)
                && (!of_routine || Self::is_registered(body, name))
            {
                if self.routines > 0 {
                    self.in_routines.push(name);
                }
                if !self.found.contains(&name) {
                    self.found.push(name);
                }
            }
            self.open.push(name);
        }
        walk_stmts(self, body);
        self.open.truncate(outer);
    }
}

/// The names of `unit`'s routines that a routine of a scope further in hides,
/// and those of them that one in a routine or a closure does.
// Cost: O(n * r), n = size of `unit`, r = the routines of the scopes open at a
// declaration; plus a pass over each routine body that declares such a name.
pub(super) fn hidden_routines(unit: &[Stmt]) -> (Vec<Symbol>, Vec<Symbol>) {
    let mut scan = HiddenRoutines::default();
    scan.visit_stmts(unit);
    (scan.found, scan.in_routines)
}
