//! Compiling a [`Stmt::PackageRuntimeBody`]: the run-time part of a class or
//! package body whose declaration the BEGIN prologue moved ahead (ADR-0134
//! §7, #10332).

use super::*;
use crate::ast::PackageRuntimeDecl;

/// The env name of `$?CLASS`, which the run-time part of a class body binds
/// to the class (see `Interpreter::bind_package_body_lexicals`).
pub const CLASS_LEXICAL: &str = "?CLASS";

/// A `constant` of a type body, for the body's other chunks. With neither
/// field set the look-up of the bare name has to find it.
#[derive(Debug, Clone, Default)]
pub struct BodyConstant {
    /// Its value, when the compiler can tell.
    pub(super) value: Option<Value>,
    /// The qualified name of an `our`-scoped one.
    pub(super) qualified: Option<String>,
    pub(super) body: ConstantBody,
    /// Whether it hides a sigilless term of a scope around the body.
    pub(super) hides_term: bool,
}

/// Where the body that declares a [`BodyConstant`] is compiled, as seen from
/// the chunk that holds the entry.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum ConstantBody {
    /// Around the chunk: what the chunk declares itself is nearer.
    #[default]
    Around,
    /// In chunks of its own, each compiled from here: what this chunk declares
    /// is outside the body.
    Within,
    /// In this chunk, whose scope of the index is the body's.
    Inline(usize),
}

impl Compiler {
    /// Re-enter the declared package and run its body's run-time statements.
    /// This is the same `PackageScope` a `package Foo { ... }` body runs in:
    /// the package is current, so the body's lexicals resolve through the
    /// package's static store as they do from its methods and subs.
    pub(super) fn compile_package_runtime_body(&mut self, stmt: &Stmt) {
        let Stmt::PackageRuntimeBody {
            name,
            body,
            lexicals,
            our_names,
            constants,
            routines,
            decl,
        } = stmt
        else {
            return;
        };
        let (name, decl) = (*name, *decl);
        // A package body takes no signature: a placeholder directly in it is
        // `X::Placeholder::Block`, as for a body that was not split.
        if self.emit_block_placeholder_die(body) {
            return;
        }
        let qualified_name = match decl {
            PackageRuntimeDecl::Class {
                is_lexical,
                decl_id,
            } => self.qualified_class_decl_name(name.as_str(), is_lexical, decl_id),
            PackageRuntimeDecl::Package => self.qualify_package_name(name.as_str()),
        };
        let name_idx = self.code.add_constant(Value::str(qualified_name.clone()));
        // `$?CLASS` is a lexical of a class body too.
        let mut bound: Vec<&str> = lexicals.iter().map(String::as_str).collect();
        // The declarations ran with the static part, which shared the cells
        // that `OUTER::` finds the variables by.
        let type_body = match decl {
            PackageRuntimeDecl::Class { decl_id, .. } => Some(Self::type_body_tag(name, decl_id)),
            PackageRuntimeDecl::Package => None,
        };
        let outer_keys = self.outer_cell_keys_of_next_scope(lexicals, type_body.as_deref());
        bound.extend(outer_keys.iter().map(String::as_str));
        if matches!(decl, PackageRuntimeDecl::Class { .. }) {
            bound.push(CLASS_LEXICAL);
        }
        let lexicals_idx = if bound.is_empty() {
            crate::opcode::NO_PACKAGE_LEXICALS
        } else {
            self.code.add_constant(Value::str(bound.join("\n")))
        };
        let pkg_idx = self.code.emit(OpCode::PackageScope {
            name_idx,
            body_end: 0,
            lexicals_idx,
            decls_idx: u32::MAX,
            own_slots_idx: u32::MAX,
            slots_idx: u32::MAX,
        });
        let locals_from = self.code.locals.len();
        // The body's constants hide the outer ones of the same names.
        let visible_constants = self.visible_type_body_constants();
        let saved_constants = std::mem::replace(&mut self.type_body_constants, visible_constants);
        let mut hidden_constants = Vec::new();
        for name in constants {
            let hides_term = self.names_outer_term(name);
            std::sync::Arc::make_mut(&mut self.type_body_constants).insert(
                name.clone(),
                BodyConstant {
                    value: None,
                    qualified: Some(format!("{qualified_name}::{name}")),
                    body: ConstantBody::Around,
                    hides_term,
                },
            );
            let slot = self
                .local_map
                .remove_entry(crate::term_names::term_key(name).as_str());
            let constant = self.constant_vars_in_scope.take(name);
            let enclosing = self.enclosing_term_constants.take(name);
            hidden_constants.push((slot, constant, enclosing));
        }
        let saved_package = std::mem::replace(&mut self.current_package, qualified_name);
        let saved_in_unit = std::mem::replace(&mut self.in_unit_package, false);
        let saved_package_kind = self.current_package_kind.take();
        // `$?PACKAGE` in the body is the body's package, also inside a
        // routine whose own enclosing package is set (#18480).
        let saved_enclosing = self.enclosing_package.take();
        let saved_our_names =
            self.enter_eval_package_ours(body, our_names.iter().cloned().collect());
        let saved_lexicals = std::mem::replace(
            &mut self.package_body_lexicals,
            lexicals.iter().cloned().collect(),
        );
        // The body's own lexicals shadow a same-named outer lexical: hide the
        // outer one's slot while the body compiles.
        let shadowed: Vec<(String, u32)> = lexicals
            .iter()
            .chain(our_names)
            .filter_map(|name| self.local_map.remove_entry(name))
            .collect();
        // A `my &k` the body declares is an assignable Callable container for
        // the body's own statements too (`&k = sub { ... }`), not a
        // routine-name assignment, though its slot is hidden just above. Its
        // declaration may have been compiled ahead of `body` (the prologue),
        // so the name comes from `lexicals`, which carries the body's code
        // variables ([`Compiler::package_body_runtime_lexical_names`]).
        let saved_static_code_vars = self.class_body_static_code_vars.clone();
        self.class_body_static_code_vars.extend(
            lexicals
                .iter()
                .filter(|name| name.starts_with('&'))
                .cloned(),
        );
        if !self.open_split_body_slots(body, lexicals) {
            self.push_local_scope();
        }
        if let Some(frame) = self.local_scopes.last_mut().map(std::rc::Rc::make_mut) {
            frame.type_body = type_body;
            // Each names the body's variable from here on, and hides the slot
            // an outer one of the name has.
            for name in lexicals {
                let hidden = shadowed.iter().find(|(outer, _)| outer == name);
                let entry = frame.entry(name.clone()).or_insert(None);
                if let Some((_, slot)) = hidden {
                    *entry = Some(*slot);
                }
            }
        }
        for &routine in routines {
            self.note_scope_routine(routine);
        }
        self.keys_shared_ahead.extend(outer_keys.iter().cloned());
        let has_handler = Self::has_catch_or_control(body);
        let outer_level = self.enter_package_body_level(body, has_handler);
        let saved_split = std::mem::replace(&mut self.package_body_split, true);
        self.compile_package_body_stmts(body, has_handler);
        self.package_body_level = outer_level;
        self.package_body_split = saved_split;
        self.pop_local_scope();
        for key in &outer_keys {
            self.keys_shared_ahead.remove(key);
        }
        self.class_body_static_code_vars = saved_static_code_vars;
        self.local_map.extend(shadowed);
        self.type_body_constants = saved_constants;
        for (slot, constant, enclosing) in hidden_constants {
            self.local_map.extend(slot);
            self.constant_vars_in_scope.extend(constant);
            self.enclosing_term_constants.extend(enclosing);
        }
        let declared: Vec<&str> = crate::ast::scope_members(body)
            .filter_map(|stmt| match stmt {
                Stmt::VarDecl { name, .. } => Some(name.as_str()),
                _ => None,
            })
            .collect();
        self.set_package_scope_own_slots(pkg_idx, locals_from, declared);
        self.package_body_lexicals = saved_lexicals;
        self.package_runtime_our_names = saved_our_names;
        self.current_package = saved_package;
        self.enclosing_package = saved_enclosing;
        self.in_unit_package = saved_in_unit;
        self.current_package_kind = saved_package_kind;
        self.code.patch_body_end(pkg_idx);
    }

    /// Compile the statements of a `module` or `package` body, whose values
    /// nothing reads. `has_handler`: the body has a `CATCH` or `CONTROL`, which
    /// handles the body's own exceptions, as a block's does (#22352).
    // Cost: O(n), n = size of `body`.
    pub(super) fn compile_package_body_stmts(&mut self, body: &[Stmt], has_handler: bool) {
        if has_handler {
            self.compile_implicit_try(body);
            self.code.emit(OpCode::Pop);
            return;
        }
        // The exit phasers run in the body's own scope, whose `my` variables
        // the package keeps for its routines.
        for (i, stmt) in body.iter().enumerate() {
            if !matches!(
                stmt,
                Stmt::Phaser {
                    kind: PhaserKind::Post,
                    ..
                }
            ) {
                // Rakudo drops what the last statement answers without
                // sinking it (#24815).
                self.compile_stmt_of_dropped_block(stmt, true, i + 1 == body.len());
            }
        }
        self.compile_exit_phasers(body, PhaserKind::Keep);
        Self::compile_post_phasers(self, body);
    }

    /// [`Self::enter_eval_package_ours`] for a package block compiled whole.
    // Cost: O(n), n = the body's top-level statements.
    pub(super) fn enter_eval_package_our_names(
        &mut self,
        body: &[Stmt],
    ) -> Option<HashSet<String>> {
        self.enter_eval_package_ours(body, Self::package_body_our_names(body))
    }

    /// Enter a package body that declares `ours`, returning the enclosing
    /// body's names to put back. In an EVAL'd unit a bare variable the body
    /// does not declare is the caller's lexical (the unit has no slot for
    /// it), so `qualify_variable_name` has to keep it bare. An `our` in a
    /// nested block declares a variable of the package too.
    // Cost: O(n) in an EVAL'd unit, n = size of `body`; O(1) elsewhere.
    fn enter_eval_package_ours(
        &mut self,
        body: &[Stmt],
        mut ours: HashSet<String>,
    ) -> Option<HashSet<String>> {
        if self.in_eval_unit && !self.eval_unit_lax {
            super::body_scans::collect_nested_our_names(body, &mut ours);
            self.package_runtime_our_names.replace(ours)
        } else {
            self.package_runtime_our_names.take()
        }
    }

    /// Tell an EVAL'd unit which bare names are package variables: the `our`
    /// names of its own `body` and `outer_ours`, those the package around the
    /// `EVAL` has declared so far. Every other variable the unit does not
    /// declare is the caller's lexical, in the package around the `EVAL` and
    /// after the unit's own `unit package P;` alike, so
    /// `qualify_variable_name` keeps it bare.
    // Cost: O(n), n = size of `body`.
    pub fn seed_eval_unit_package_ours(&mut self, body: &[Stmt], mut outer_ours: HashSet<String>) {
        if !self.eval_unit_lax {
            super::body_scans::collect_nested_our_names(body, &mut outer_ours);
            self.package_runtime_our_names = Some(outer_ours);
        }
    }

    /// Record on the `PackageScope` at `pkg_idx` the local slots its body
    /// binds itself (`own_slots_idx`): every slot allocated since
    /// `locals_from`, and every slot named by one of `declared`, the names the
    /// body's own scope declares (a body `my`/`our` reuses a same-named outer
    /// slot). Its exit restores at least these (#9171).
    // Cost: O(r + d * L), r = slots allocated by the body, d = declared names,
    // L = locals. Once per compiled package body.
    pub(super) fn set_package_scope_own_slots<'a>(
        &mut self,
        pkg_idx: usize,
        locals_from: usize,
        declared: impl IntoIterator<Item = &'a str>,
    ) {
        let mut own: Vec<usize> = (locals_from..self.code.locals.len()).collect();
        for name in declared {
            own.extend(
                self.code.locals[..locals_from]
                    .iter()
                    .enumerate()
                    .filter(|(_, local)| local.as_str() == name)
                    .map(|(slot, _)| slot),
            );
        }
        if own.is_empty() {
            return;
        }
        let idx = self.code.add_constant(Value::array(
            own.into_iter()
                .map(|slot| Value::int(slot as i64))
                .collect::<Vec<_>>(),
        ));
        if let OpCode::PackageScope { own_slots_idx, .. } = &mut self.code.ops[pkg_idx] {
            *own_slots_idx = idx;
        }
    }

    /// The `my` lexicals a class or package body declares at its top level,
    /// for [`Compiler::package_body_lexicals`].
    pub fn package_body_lexical_names(body: &[Stmt]) -> HashSet<String> {
        let mut names = HashSet::new();
        for stmt in crate::ast::scope_members(body) {
            match stmt {
                Stmt::VarDecl {
                    name,
                    is_our: false,
                    is_dynamic: false,
                    custom_traits,
                    constant,
                    ..
                } if !name.starts_with('&') && !constant.is_some() => {
                    names.insert(name.clone());
                }
                _ => {}
            }
        }
        names
    }

    /// The sigilless `constant`s a package body declares at its own top level:
    /// the name as spelled, whether it is `our`-scoped, and its initializer.
    // Cost: O(n), n = the body's top-level statements.
    fn package_body_constants(body: &[Stmt]) -> impl Iterator<Item = (&str, bool, &Expr)> {
        crate::ast::scope_members(body).filter_map(|stmt| match stmt {
            Stmt::VarDecl {
                name,
                is_our,
                constant,
                expr,
                ..
            } if crate::term_names::is_term_constant_decl(name, *constant) => {
                Some((name.as_str(), *is_our, expr))
            }
            _ => None,
        })
    }

    /// The `our`-scoped ones of [`Self::package_body_constants`].
    // Cost: as there.
    pub fn package_body_our_constants(body: &[Stmt]) -> Vec<String> {
        Self::package_body_constants(body)
            .filter(|(_, is_our, _)| *is_our)
            .map(|(name, ..)| name.to_string())
            .collect()
    }

    /// The names a package body declares at its own top level by `our \x`.
    // Cost: O(n), n = the body's top-level statements.
    fn package_body_our_terms(body: &[Stmt]) -> impl Iterator<Item = &str> {
        crate::ast::scope_members(body).filter_map(|stmt| match stmt {
            Stmt::VarDecl {
                name,
                marks,
                is_our: true,
                constant,
                ..
            } if marks.sigilless_decl && !constant.is_some() => Some(name.as_str()),
            _ => None,
        })
    }

    /// Enter the body of a package, class or role called `package` (`None` when the
    /// compiler does not know the name, or the constants belong to no single
    /// package), returning what [`Compiler::type_body_constants`] was.
    // Cost: O(n + c), n = size of the body's constants' initializers, c = the
    // constants of the bodies around it.
    pub(super) fn enter_type_body_constants(
        &mut self,
        body: &[Stmt],
        package: Option<&str>,
    ) -> std::sync::Arc<HashMap<String, BodyConstant>> {
        let visible = self.visible_type_body_constants();
        let saved = std::mem::replace(&mut self.type_body_constants, visible);
        for (name, is_our, init) in Self::package_body_constants(body) {
            let value = self.const_operand(init);
            let qualified = package
                .filter(|_| is_our)
                .map(|package| format!("{package}::{name}"));
            let constant = BodyConstant {
                value,
                qualified,
                body: ConstantBody::Within,
                hides_term: self.names_outer_term(name),
            };
            std::sync::Arc::make_mut(&mut self.type_body_constants)
                .insert(name.to_string(), constant);
        }
        let Some(package) = package else { return saved };
        for name in Self::package_body_our_terms(body) {
            let constant = BodyConstant {
                value: None,
                qualified: Some(format!("{package}::{name}")),
                body: ConstantBody::Within,
                hides_term: self.names_outer_term(name),
            };
            std::sync::Arc::make_mut(&mut self.type_body_constants)
                .insert(name.to_string(), constant);
        }
        saved
    }

    /// [`Self::enter_type_body_constants`] for the body of the current package,
    /// which is compiled inline in the innermost scope. Its routines find the
    /// constants among the cells of the package, so only one that hides a term
    /// of an outer scope is noted: the look-up of the name would find that one
    /// where the routine is called from outside.
    // Cost: as there.
    pub(super) fn enter_package_body_constants(
        &mut self,
        body: &[Stmt],
    ) -> std::sync::Arc<HashMap<String, BodyConstant>> {
        let package = self.current_package.clone();
        let saved = self.enter_type_body_constants(body, Some(&package));
        let own: Vec<String> = Self::package_body_constants(body)
            .map(|(name, ..)| name)
            .chain(Self::package_body_our_terms(body))
            .map(str::to_string)
            .collect();
        let scope = self.local_scopes.len().saturating_sub(1);
        let constants = std::sync::Arc::make_mut(&mut self.type_body_constants);
        for name in own {
            match constants.get_mut(&name) {
                Some(constant) if constant.hides_term => {
                    constant.body = ConstantBody::Inline(scope);
                }
                _ => {
                    constants.remove(&name);
                }
            }
        }
        saved
    }

    /// Whether the word `name` means a sigilless variable or a constant here.
    // Cost: O(1) expected.
    fn names_outer_term(&self, name: &str) -> bool {
        self.sigilless_locals.contains(name)
            || self.enclosing_sigilless.contains(name)
            || self.enclosing_term_constants.contains(name)
            || self.constant_vars_in_scope.contains(name)
            || self.outer_constant_names.contains(name)
            || self.eval_outer_term_names.contains(name)
    }

    /// Whether the nearest declaration of the term `name` in this chunk is that
    /// of the body `constant` belongs to.
    // Cost: O(s), s = the open scopes of the chunk.
    fn is_declared_by_body(&self, name: &str, constant: &BodyConstant) -> bool {
        let ConstantBody::Inline(own) = constant.body else {
            return false;
        };
        if self.lexical_type_shadows.contains(name) {
            return false;
        }
        let key = crate::term_names::term_key(name);
        let mut scopes = self.local_scopes.iter();
        scopes.rposition(|frame| frame.contains_key(key.as_str())) == Some(own)
    }

    /// `(word, qualified name)` of the `our` constants of the bodies around
    /// this code that hide an outer term, sorted.
    // Cost: O(c log c), c = the constants of the bodies around this code.
    pub(super) fn constants_over_terms(&self) -> Vec<(String, String)> {
        if self.type_body_constants.is_empty() {
            return Vec::new();
        }
        let visible = self.visible_type_body_constants();
        let mut hiding: Vec<(String, String)> = visible
            .iter()
            .filter(|(_, constant)| constant.hides_term)
            .filter_map(|(name, constant)| Some((name.clone(), constant.qualified.clone()?)))
            .collect();
        hiding.sort_unstable();
        hiding
    }

    /// Compile code that stands where `constants` hide the outer terms of
    /// their names ([`Self::constants_over_terms`]).
    // Cost: O(c), c = `constants`.
    pub fn seed_constants_over_terms(&mut self, constants: &[(String, String)]) {
        if constants.is_empty() {
            return;
        }
        let known = std::sync::Arc::make_mut(&mut self.type_body_constants);
        for (name, qualified) in constants {
            let constant = BodyConstant {
                value: None,
                qualified: Some(qualified.clone()),
                body: ConstantBody::Around,
                hides_term: true,
            };
            known.insert(name.clone(), constant);
        }
    }

    /// [`Self::visible_type_body_constants`] for a chunk compiled apart.
    // Cost: as there.
    pub(super) fn type_body_constants_of_chunk(
        &self,
    ) -> std::sync::Arc<HashMap<String, BodyConstant>> {
        let mut visible = self.visible_type_body_constants();
        let is_around = |constant: &BodyConstant| constant.body == ConstantBody::Around;
        if !visible.values().all(is_around) {
            for constant in std::sync::Arc::make_mut(&mut visible).values_mut() {
                constant.body = ConstantBody::Around;
            }
        }
        visible
    }

    /// [`Compiler::type_body_constants`] for code nested here: without those a
    /// constant or sigilless variable of this chunk shadows.
    // Cost: O(c), c = the constants of the type bodies around this code; O(1)
    // where there are none.
    pub(super) fn visible_type_body_constants(
        &self,
    ) -> std::sync::Arc<HashMap<String, BodyConstant>> {
        let mut visible = std::sync::Arc::clone(&self.type_body_constants);
        for (name, constant) in self.type_body_constants.iter() {
            if self.type_body_constant(name).is_none() && !self.is_declared_by_body(name, constant)
            {
                std::sync::Arc::make_mut(&mut visible).remove(name);
            }
        }
        visible
    }

    /// The constant of a type body around this code that the bare word `name`
    /// means, if another chunk declares it. A constant or sigilless variable
    /// of this chunk is nearer; one of a closure around it already took the
    /// entry away ([`Self::visible_type_body_constants`]).
    // Cost: O(|name|).
    pub(super) fn type_body_constant(&self, name: &str) -> Option<&BodyConstant> {
        let constant = self.type_body_constants.get(name)?;
        if constant.body == ConstantBody::Within {
            return Some(constant);
        }
        let nearer = self.constant_vars_in_scope.contains(name)
            || self.lexical_type_shadows.contains(name)
            || self.sigilless_locals.contains(name)
            || self
                .local_map
                .contains_key(crate::term_names::term_key(name).as_str());
        (!nearer).then_some(constant)
    }

    /// The names a package body declares `our` at its own top level, which
    /// stay package variables there even when an enclosing lexical of the
    /// same name is in scope.
    // Cost: O(n), n = the body's top-level statements.
    pub fn package_body_our_names(body: &[Stmt]) -> HashSet<String> {
        crate::ast::scope_members(body)
            .filter_map(|stmt| match stmt {
                Stmt::VarDecl {
                    name, is_our: true, ..
                } => Some(name.clone()),
                _ => None,
            })
            .collect()
    }

    /// The lexicals the run-time part of a split package body shares with its
    /// declaration through the package's static store: the `my` lexicals of
    /// [`Compiler::package_body_lexical_names`] plus its `my &code` variables,
    /// which a method of the type calls by bare name.
    // Cost: O(n), n = the body's top-level statements.
    pub fn package_body_runtime_lexical_names(body: &[Stmt]) -> HashSet<String> {
        let mut names = Self::package_body_lexical_names(body);
        for stmt in crate::ast::scope_members(body) {
            if let Stmt::VarDecl {
                name,
                is_our: false,
                is_dynamic: false,
                ..
            } = stmt
                && name.starts_with('&')
            {
                names.insert(name.clone());
            }
        }
        names
    }
}
