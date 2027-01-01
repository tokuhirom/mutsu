//! Types, packages and imports declared ahead of a lifted BEGIN (ADR-0134,
//! slice 2; #10394).
//!
//! A BEGIN is lifted to run in the unit prologue, before the scope it is
//! written in has been entered. A type, package or import that scope declares
//! ahead of the BEGIN does not exist there yet.
//!
//! - **An import** (`use Foo`, `need Foo`, `import Foo`) can bring in any name,
//!   operators included, so no scan of the body can say which ones it uses. The
//!   lifted body's block for that scope repeats the import. The module is loaded
//!   once either way, and the import binds the same exported objects, so this is
//!   what the body sees in place. Rakudo performs the import at BEGIN time too.
//! - **A type or package** is a single object, created once at BEGIN time, so
//!   it cannot simply be declared again. Most BEGINs do not name it at all, and
//!   whether one does is decided on the AST: the typed visitor
//!   ([`crate::ast_visit`]) reports every name the body and the routines it
//!   copies mention, in every position (a type constraint, a qualified name, a
//!   parameter's type, source text compiled later), and never a string
//!   literal's content. A BEGIN that names none of the scope's types is lifted
//!   without them.
//! - **A BEGIN that does name one** gets the declaration repeated in its block,
//!   when repeating it is unobservable: the body holds declarations only (no
//!   statement that runs, no trait that runs code, no BEGIN of its own), and it
//!   reads nothing of the inner scopes. A `my` type is stored under its
//!   declaration site (ADR-0047), so the repeat registers the same type the
//!   scope declares in place, as each call of the scope already does. Any other
//!   named type keeps the BEGIN on its pre-ADR path, and so does a BEGIN that
//!   may change the type it names through its metaobject (`.^add_method`):
//!   the scope's own declaration registers the type afresh, which would lose
//!   the change.
//!
//! Names reached dynamically (`EVAL`, `::($name)`, a pseudo-package) are not
//! visible to the scan, so a body that uses one names every type. An `EVAL` may
//! also change a type through its metaobject, so a body that uses one is not
//! lifted from a scope that declares a type. Nor is a body that calls a routine
//! that is neither the unit's own nor known (which may evaluate a string where
//! it is called from), as for a scope that declares a routine
//! ([`super::routines`]).

use super::pragmas::{Guard, Repeat};
use super::routines::{Access, Dependencies, FrameBlock};
pub(super) use super::mentions::Mentions;
use super::{BindingKind, TraitedType, Walker};
use crate::ast::Stmt;
mod shell;
pub(super) use shell::declared_names;
use shell::{can_be_early, declaration_copy, has_full_shell, has_user_trait, is_pure_declaration, without_traits};
use std::collections::{BTreeMap, BTreeSet};

/// A type or package declared in an inner scope.
pub(super) struct TypeDecl {
    /// The names it declares, as the code that refers to it spells them: the
    /// type's own name, and an enum's keys.
    names: Vec<String>,
    /// The declaration, repeated in a lifted body's block when the body names
    /// it. `None` when repeating it would be observable.
    copy: Option<Stmt>,
    /// The type's shell runs ahead of the BEGINs that follow it, with its user
    /// traits ([`super::Lifted::traited_types`]): a body finds the type there,
    /// as the traits left it, and gets no repeat.
    installed: bool,
}

impl TypeDecl {
    /// It is an enum whose keys the prologue computes: any term may be one.
    // Cost: O(n), n = the names.
    fn has_computed_keys(&self) -> bool {
        self.copy.is_some() && self.names.iter().any(|name| name == "__DYNAMIC__")
    }
}

/// An import an inner scope's lifted body repeats. A lowercase pragma is not
/// one: whether it can be repeated depends on the pragma
/// ([`super::pragmas`]).
fn is_copyable_import(stmt: &Stmt) -> bool {
    let module = match stmt {
        Stmt::Use {
            module,
            condition: None,
            ..
        }
        | Stmt::Need { module }
        | Stmt::Import { module, .. } => module,
        _ => return false,
    };
    !module.starts_with(|c: char| c.is_ascii_lowercase())
}

impl Walker<'_> {
    /// Note a type, package, import or pragma declared in the current scope.
    /// One the prologue cannot supply (most pragmas, `class ::($name)`) blocks
    /// the scope ([`super::pragmas`]).
    pub(super) fn declare_type_or_import(&mut self, decl: &Stmt) {
        self.declare_with_positions(decl, |_, _| {});
    }

    pub(super) fn declare_with_positions(
        &mut self,
        decl: &Stmt,
        place_effects: impl FnOnce(&mut Stmt, &mut Vec<Stmt>),
    ) {
        let Some(frame) = self.frames.last_mut() else {
            return;
        };
        if super::super::may_have_type_traits(decl)
            && let Some(decl_id) = super::super::type_decl_id(decl)
        {
            self.lifted
                .traited_types
                .push(TraitedType {
                    effects_ahead: self.lifted.effects.len(),
                    decl_id,
                    declared_early: false,
                });
        }
        if is_copyable_import(decl) {
            frame.imports.push(decl.clone());
            return;
        }
        if super::pragmas::is_pragma(decl) {
            let guard = |variables: bool| Guard {
                bindings: variables.then_some(frame.bindings.len()),
                routines: frame.routines.len(),
                types: frame.types.len(),
            };
            match super::pragmas::repeat_of(decl) {
                Some(Repeat::Anywhere) => {}
                Some(Repeat::BeforeRoutines) => frame.pragma_guards.push(guard(false)),
                Some(Repeat::BeforeDeclarations) => frame.pragma_guards.push(guard(true)),
                None => {
                    frame.blocked = true;
                    return;
                }
            }
            frame.imports.push(decl.clone());
            return;
        }
        let Some(names) = declared_names(decl) else {
            frame.blocked = true;
            return;
        };
        let mentions = Mentions::of([decl]);
        // The repeat runs in the lifted body's block, which declares only what
        // the body itself reads. A type whose methods read an inner lexical or
        // call an inner routine would not find it there.
        let reads_inner_scope = self.frames.iter().any(|f| {
            f.bindings
                .iter()
                .any(|b| mentions.names(b.name.trim_start_matches(['$', '@', '%', '&'])))
                || f.routines.iter().any(|r| mentions.names(&r.name))
        });
        if !reads_inner_scope
            && !mentions.has_begin
            && let Some(early) = self.package_traits_early(decl)
        {
            self.lifted.effects.push(early);
        }
        let traited = super::super::may_have_type_traits(decl);
        let installed = traited
            && !mentions.has_begin
            && !reads_inner_scope
            && has_full_shell(decl)
            // A handler of an inner scope is not known to the shell.
            && !self
                .frames
                .iter()
                .any(|f| f.declared.iter().any(|name| name.as_str() == "trait_mod:<is>"))
            // The shell of a type inside another is not placed among the BEGINs.
            && self
                .frames
                .iter()
                .all(|f| f.package.is_none() && f.role.is_none())
            && !self
                .frames
                .iter()
                .flat_map(|f| &f.types)
                .any(|t| !t.installed && t.names.iter().any(|n| mentions.names(n)));
        let mut copy = (!installed && !mentions.has_begin && !reads_inner_scope)
            .then(|| declaration_copy(decl))
            .flatten();
        if traited
            && !mentions.has_begin
            && !reads_inner_scope
            && let Some(early) = self.declared_early(decl, mentions, place_effects)
        {
            // It is the type itself, so its shell has nothing to add.
            if let Some(noted) = self.lifted.traited_types.last_mut() {
                noted.declared_early = true;
            }
            self.lifted.effects.extend(early);
            // A later BEGIN may repeat the declaration to resolve the
            // lexical name. Never repeat the run-time part of its body.
            if !installed {
                let plain = without_traits(decl);
                copy = if is_pure_declaration(&plain) {
                    Some(decl.clone())
                } else {
                    declaration_copy(&plain)
                };
            }
        }
        let frame = self.frames.last_mut().expect("checked above");
        frame.types.push(TypeDecl {
            names,
            copy,
            installed,
        });
    }

    /// The traits of the `module` or `package` `decl`, on its name alone, to run
    /// among the lifted BEGINs. Its body runs in place, and finds them done.
    // Cost: O(n + f), n = size of the traits, f = the scopes around it.
    fn package_traits_early(&self, decl: &Stmt) -> Option<Stmt> {
        let Stmt::Package {
            name,
            body,
            kind,
            custom_traits,
            is_unit: false,
            is_my,
            decl_id,
            ..
        } = decl
        else {
            return None;
        };
        let early = *decl_id != 0
            && has_user_trait(custom_traits)
            && !crate::compiler::Compiler::is_stub_class_body(body)
            && self.scopes_are_known()
            && self.frames.iter().all(|f| f.imports.is_empty());
        early.then(|| {
            Stmt::Block(vec![Stmt::Package {
                name: *name,
                body: Vec::new(),
                kind: *kind,
                custom_traits: custom_traits.clone(),
                is_unit: false,
                is_my: *is_my,
                decl_id: *decl_id,
                spans: None,
            }])
        })
    }

    /// Whether what a declaration of the current scope sees is all known: the
    /// scopes around it are code, none declares a trait handler, which exists
    /// once the scope runs.
    // Cost: O(f * d), f = the scopes, d = the names each declares.
    fn scopes_are_known(&self) -> bool {
        self.frames.iter().all(|f| {
            !f.blocked
                && f.package.is_none()
                && f.role.is_none()
                && !f
                    .declared
                    .iter()
                    .any(|name| name.as_str() == "trait_mod:<is>")
        })
    }

    /// The declaration `decl` of a lexical type with a user trait, to run among
    /// the lifted BEGINs: rakudo runs the trait where it compiles the
    /// declaration. The types and imports of the scopes around it are repeated,
    /// as for a BEGIN that names the type. The declaration in place finds the
    /// trait done. `None` when it has to stay there.
    // Cost: O(n + f * t), n = size of `decl`, f = the scopes around it, t =
    // their types.
    fn declared_early(
        &mut self,
        decl: &Stmt,
        mentions: Mentions,
        place_effects: impl FnOnce(&mut Stmt, &mut Vec<Stmt>),
    ) -> Option<Vec<Stmt>> {
        // A stub and its definition are one type, which the definition fills in.
        let names = declared_names(decl)?;
        let known_name = self.frames.last().is_some_and(|f| {
            f.types.iter().any(|t| t.names.iter().any(|n| names.contains(n)))
        });
        if !self.scopes_are_known() || known_name || !can_be_early(decl) {
            return None;
        }
        let full = is_pure_declaration(&without_traits(decl));
        // A lexical class has no package shell. When it has run-time
        // statements, apply its traits on the same nested shell that a
        // package class gets, leaving initialization to the actual entry.
        if !full && !matches!(decl, Stmt::ClassDecl { is_lexical: true, .. }) {
            return None;
        }
        let mut blocks = BTreeMap::new();
        for (index, frame) in self.frames.iter().enumerate() {
            if !frame.imports.is_empty() {
                let block: &mut FrameBlock = blocks.entry(index).or_default();
                block.imports = frame.imports.clone();
            }
        }
        self.add_types(mentions, &mut blocks)?;
        if !full {
            let shell = crate::ast::NestedTypeShell { homes: Vec::new(), ours: Vec::new(),
                body_types: Vec::new(), packages: Vec::new(),
                decl: decl.clone(),
            };
            return Some(FrameBlock::nest(blocks, vec![Stmt::Block(vec![
                Stmt::NestedTypeShells(vec![shell]),
            ])]));
        }
        let mut early = decl.clone();
        place_effects(&mut early, &mut self.lifted.effects);
        if let Stmt::ClassDecl { custom_traits, .. } | Stmt::RoleDecl { custom_traits, .. } =
            &mut early
        {
            // ClassTraits::split takes the trailing arguments for body traits.
            custom_traits.insert(0, (crate::ast::DECLARED_EARLY_MARKER.to_string(), None));
        }
        // The innermost block, so that the name stays inside.
        Some(FrameBlock::nest(blocks, vec![Stmt::Block(vec![early])]))
    }

    /// Note that the current scope declares a type a lifted body cannot be
    /// given: it has no copy ([`TypeDecl`]), so a body that names it is not
    /// lifted.
    pub(super) fn declare_unavailable_type(&mut self, names: Vec<String>) {
        if let Some(frame) = self.frames.last_mut() {
            frame.types.push(TypeDecl {
                names,
                copy: None,
                installed: false,
            });
        }
    }

    /// Whether a call of `name` reaches a type, enum key or package an inner
    /// scope declares: a coercion (`K(...)`) or a routine qualified by it
    /// (`P::x()`). The body then names it, and gets it.
    pub(super) fn calls_into_inner_type(&self, name: &str) -> bool {
        self.frames.iter().flat_map(|f| &f.types).any(|t| {
            t.names.iter().any(|n| {
                crate::qualified::package_ancestors(crate::symbol::Symbol::intern(name))
                    .any(|pkg| pkg.as_str() == n.as_str())
            })
        })
    }

    /// Whether the static declaration `static_decl` of an inner variable names
    /// a type or package an inner scope declared (`my K $v`), which the
    /// variable's static cell, declared at the unit's level, cannot.
    // Cost: O(n * t), n = the names `static_decl` mentions, t = the names the
    // inner scopes declare.
    pub(super) fn cell_names_inner_type(&self, static_decl: &Stmt) -> bool {
        self.names_inner_type(&Mentions::of([static_decl]))
    }

    /// Whether `mentions` names a type or package an inner scope declared.
    fn names_inner_type(&self, mentions: &Mentions) -> bool {
        self.frames
            .iter()
            .flat_map(|f| &f.types)
            .any(|t| t.names.iter().any(|n| mentions.names(n)))
    }

    /// Add the imports and types the lifted `body` needs to its frame blocks.
    /// `deps` are the routines and inner lexicals it was resolved to need.
    /// `None` when it names a type it cannot be given.
    pub(super) fn add_declarations(
        &self,
        body: &[Stmt],
        deps: &Dependencies,
        blocks: &mut BTreeMap<usize, FrameBlock>,
    ) -> Option<()> {
        for (index, frame) in self.frames.iter().enumerate() {
            if !frame.imports.is_empty() {
                blocks.entry(index).or_default().imports = frame.imports.clone();
            }
        }
        if self.frames.iter().all(|f| f.types.is_empty()) {
            return self.check_pragma_guards(deps, &BTreeSet::new());
        }
        let mut stmts: Vec<&Stmt> = body.iter().collect();
        stmts.extend(self.routine_decls(deps));
        for (&(frame, binding), access) in &deps.bindings {
            match (access, &self.frames[frame].bindings[binding].kind) {
                (Access::CopyIn(decl), _) => stmts.push(decl),
                // The copy-in declaration repeats the variable's type
                // constraint, so a type of the scope it names is repeated too.
                // (The cell itself is declared at the unit's level, where no
                // inner type exists, so it is left untyped:
                // [`Walker::cell_names_inner_type`].)
                (Access::Cell, BindingKind::Local { static_decl, .. }) => stmts.push(static_decl),
                (Access::Cell, _) => {}
            }
        }
        let types = self.add_types(Mentions::of(stmts), blocks)?;
        self.check_pragma_guards(deps, &types)
    }

    /// Whether the block of each scope can repeat its pragmas: none of them
    /// precedes a declaration the block copies (`deps` and the selected
    /// `types`) that it would affect ([`Guard`]).
    fn check_pragma_guards(
        &self,
        deps: &Dependencies,
        types: &BTreeSet<(usize, usize)>,
    ) -> Option<()> {
        let precedes = |frame: usize, guard: &Guard| {
            deps.bindings
                .keys()
                .any(|&(f, b)| f == frame && guard.bindings.is_some_and(|n| b < n))
                || deps
                    .routines
                    .iter()
                    .any(|&(f, r)| f == frame && r < guard.routines)
                || types.iter().any(|&(f, t)| f == frame && t < guard.types)
        };
        let violated = self
            .frames
            .iter()
            .enumerate()
            .any(|(frame, f)| f.pragma_guards.iter().any(|guard| precedes(frame, guard)));
        (!violated).then_some(())
    }

    /// Add the types `mentions` names to their frame blocks, with the ones
    /// those name in turn. Returns them, by frame and position.
    fn add_types(
        &self,
        mut mentions: Mentions,
        blocks: &mut BTreeMap<usize, FrameBlock>,
    ) -> Option<BTreeSet<(usize, usize)>> {
        // A repeated type may itself name an earlier one (`is Base`), so the
        // selection runs until nothing new is named.
        let mut selected = BTreeSet::new();
        let mut names_installed = false;
        loop {
            let mut added = Vec::new();
            for (f, frame) in self.frames.iter().enumerate() {
                for (t, ty) in frame.types.iter().enumerate() {
                    if selected.contains(&(f, t))
                        || !(ty.names.iter().any(|n| mentions.names(n))
                            || ty.has_computed_keys() && mentions.has_terms())
                    {
                        continue;
                    }
                    if ty.installed {
                        names_installed = true;
                        continue;
                    }
                    added.push((f, t, ty.copy.as_ref()?));
                }
            }
            if added.is_empty() {
                break;
            }
            for (f, t, decl) in added {
                selected.insert((f, t));
                let extra = Mentions::of([decl]);
                mentions.names.extend(extra.names);
                mentions.symbolic |= extra.symbolic;
            }
        }
        // The scope's own declaration registers the type afresh when the
        // scope runs, so a change the BEGIN makes to the repeat would be lost
        // (`BEGIN K.^add_method(...)`).
        if (names_installed || !selected.is_empty()) && mentions.changes_type {
            return None;
        }
        for &(f, t) in &selected {
            let decl = self.frames[f].types[t]
                .copy
                .clone()
                .expect("selected above");
            blocks.entry(f).or_default().types.push(decl);
        }
        Some(selected)
    }
}
