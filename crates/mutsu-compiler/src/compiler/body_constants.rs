//! The constants and `our \x` terms of a package, class or role body, as the
//! code nested in the body reads them: the bare word means the body's, which
//! hides a term of the name around the body (#25204).

use super::lex_scope::BodyTerm;
use super::*;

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
    /// Whether it is a term that a `use` in the body imports: the running
    /// package's binding of the word.
    pub(super) imported: bool,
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

    /// What a class or role body declares at its own top level besides its
    /// variables: its sigilless constants, its enums and their keys, its
    /// subsets, and its `my` rules (`&r`).
    // Cost: O(n + k), n = the body's top-level statements, k = the enums' keys.
    pub(super) fn type_body_terms(body: &[Stmt]) -> Vec<BodyTerm> {
        let plain = |name: String| BodyTerm {
            name,
            enum_key: None,
        };
        let mut terms: Vec<BodyTerm> = Self::package_body_constants(body)
            .map(|(name, ..)| crate::term_names::term_spelling(name).unwrap_or(name))
            .map(|name| plain(name.to_string()))
            .collect();
        for stmt in crate::ast::scope_members(body) {
            match stmt {
                Stmt::EnumDecl { name, variants, .. } => {
                    let name = Some(name.resolve()).filter(|name| !name.is_empty());
                    terms.extend(name.clone().map(plain));
                    terms.extend(variants.iter().map(|(key, _)| BodyTerm {
                        name: key.clone(),
                        enum_key: name.as_ref().map(|name| format!("{name}::{key}")),
                    }));
                }
                Stmt::SubsetDecl { name, .. } => terms.push(plain(name.resolve())),
                Stmt::TokenDecl {
                    name, is_my: true, ..
                }
                | Stmt::RuleDecl {
                    name, is_my: true, ..
                } => {
                    terms.push(plain(format!("&{name}")));
                }
                _ => {}
            }
        }
        terms
    }

    /// The full spelling (`E::a`) of the enum key `name`, when the nearest
    /// scope that declares the name is the run-time part of a class body: the
    /// declaration has ended, and with it the bare name of the key.
    // Cost: O(s), s = scope frames.
    pub(super) fn split_body_enum_key(&self, name: &str) -> Option<String> {
        if crate::qualified::is_qualified_str(name) {
            return None;
        }
        let term = crate::term_names::term_key(name);
        let nearest = self
            .enclosing_scopes
            .iter()
            .chain(&self.local_scopes)
            .rev()
            .find(|frame| {
                frame.enum_key(name).is_some()
                    || frame.names_type(name)
                    || frame.contains_key(&term)
                    || frame.contains_key(crate::symbol::amp_sym(Symbol::intern(name)).as_str())
            })?;
        let full = nearest.enum_key(name).filter(|full| *full != name)?;
        nearest.type_body.is_some().then(|| full.to_string())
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

    /// The terms that the `use`s of a type's body import, as
    /// `rakuast::body_imports` declares them.
    // Cost: O(n), n = the body's top-level statements.
    fn type_body_imports(body: &[Stmt]) -> impl Iterator<Item = &str> {
        crate::ast::scope_members(body).filter_map(|stmt| match stmt {
            Stmt::VarDecl { name, marks, .. }
                if marks.sigilless_decl && marks.imported_from.is_some() =>
            {
                Some(crate::term_names::term_spelling(name).unwrap_or(name))
            }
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
                imported: false,
            };
            std::sync::Arc::make_mut(&mut self.type_body_constants)
                .insert(name.to_string(), constant);
        }
        // A `my \x` of the body is nearer than a term of a body around it.
        for stmt in crate::ast::scope_members(body) {
            if let Stmt::VarDecl { name, marks, .. } = stmt
                && marks.sigilless_decl
                && let name = crate::term_names::term_spelling(name).unwrap_or(name)
                && saved.contains_key(name)
                && !Self::package_body_constants(body).any(|(own, ..)| own == name)
            {
                std::sync::Arc::make_mut(&mut self.type_body_constants).remove(name);
            }
        }
        // A term that a `use` of the body imports over one of the name around
        // the body.
        for name in Self::type_body_imports(body) {
            if !self.names_outer_term(name) {
                continue;
            }
            let constant = BodyConstant {
                body: ConstantBody::Within,
                hides_term: true,
                imported: true,
                ..Default::default()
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
                imported: false,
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
    /// where the routine is called from outside. What the body imports is
    /// found among the body's own variables.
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
            .chain(Self::type_body_imports(body))
            .map(str::to_string)
            .collect();
        let scope = self.local_scopes.len().saturating_sub(1);
        let constants = std::sync::Arc::make_mut(&mut self.type_body_constants);
        for name in own {
            match constants.get_mut(&name) {
                Some(constant) if constant.hides_term && !constant.imported => {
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
    pub(super) fn names_outer_term(&self, name: &str) -> bool {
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
                imported: false,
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

    /// Whether the bare word `name` means a constant of a type body around the
    /// one being compiled.
    // Cost: O(|name|).
    pub(super) fn is_constant_around_type_body(&self, name: &str) -> bool {
        self.type_body_constant(name)
            .is_some_and(|constant| constant.body == ConstantBody::Around)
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
}
