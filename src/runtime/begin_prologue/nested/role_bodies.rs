//! What the body of a role declared in code reads and writes of the scopes
//! around it (#25492).
//!
//! A class of a package composes its roles at BEGIN time, wherever it is
//! declared, and composing a role runs the role's body. The shell of the class
//! does that in the prologue, where a variable of an inner scope does not exist
//! yet: like a lifted `BEGIN`, the shell runs over the variables' static cells.

use super::{Binding, BindingKind, FrameBlock, Lifted, Scan, Walker};
use crate::ast::{NestedTypeShell, Stmt};
use std::collections::BTreeMap;

/// A role declared in code.
pub(super) struct RoleBody {
    name: String,
    /// The inner variables its body names, by frame and position.
    variables: Vec<(usize, usize)>,
    /// The roles it composes.
    roles: Vec<String>,
}

/// The variables the shell of a class needs, by the frame that declares them.
pub(super) struct ShellScope {
    decl_id: u64,
    blocks: BTreeMap<usize, FrameBlock>,
}

/// The base names of the roles a type composes: those of its header, `names`,
/// and those of its `body`'s `does` statements.
// Cost: O(n + b), n = `names`, b = members of `body`.
fn composed_roles(names: &[String], body: &[Stmt]) -> Vec<String> {
    let base = |name: &str| name.split('[').next().unwrap_or(name).to_string();
    let in_body = crate::ast::scope_members(body).filter_map(|member| match member {
        Stmt::DoesDecl { name, .. } => Some(base(name.as_str())),
        _ => None,
    });
    names.iter().map(|name| base(name)).chain(in_body).collect()
}

/// Whether composing a role runs its member `stmt`.
// Cost: O(1).
fn runs_at_composition(stmt: &Stmt) -> bool {
    !matches!(
        stmt,
        Stmt::MethodDecl { .. }
            | Stmt::HasDecl { .. }
            | Stmt::TokenDecl { .. }
            | Stmt::RuleDecl { .. }
            | Stmt::DoesDecl { .. }
            | Stmt::SetLine(..)
    )
}

impl Walker<'_> {
    /// Note the role or class `stmt`, declared in code, or those of the package
    /// `stmt`.
    // Cost: O(n * b), n = size of the declaration, b = bindings in scope.
    pub(super) fn note_role_composition(&mut self, stmt: &Stmt) {
        self.note_role_composition_in(stmt, &mut Vec::new());
    }

    /// [`Self::note_role_composition`], in a package that declares the
    /// variables `own`.
    // Cost: as there, with b the larger by `own`.
    // ast-walkers: allow -- looks at the top-level members of a package body only
    fn note_role_composition_in(&mut self, stmt: &Stmt, own: &mut Vec<String>) {
        match stmt {
            Stmt::Package {
                body,
                is_unit: false,
                ..
            } => {
                let outside = own.len();
                for member in crate::ast::scope_members(body) {
                    match member {
                        Stmt::VarDecl { name, .. } => own.push(name.clone()),
                        _ => self.note_role_composition_in(member, own),
                    }
                }
                own.truncate(outside);
            }
            Stmt::RoleDecl { name, body, .. } => {
                let run: Vec<Stmt> = crate::ast::scope_members(body)
                    .filter(|member| runs_at_composition(member))
                    .cloned()
                    .collect();
                let variables = Scan::of(&run)
                    .free()
                    .iter()
                    .filter(|sym| !own.iter().any(|name| sym.as_str() == name))
                    .filter_map(|sym| self.find_binding(sym.as_str(), None))
                    .filter(|&(frame, binding)| {
                        let frame = &self.frames[frame];
                        frame.package.is_none()
                            && frame.role.is_none()
                            && has_static_cell(&frame.bindings[binding])
                    })
                    .collect();
                let role = RoleBody {
                    name: name.resolve(),
                    variables,
                    roles: composed_roles(&[], body),
                };
                if let Some(frame) = self.frames.last_mut() {
                    frame.role_bodies.push(role);
                }
            }
            Stmt::ClassDecl {
                is_lexical: false,
                does_parents,
                body,
                decl_id,
                ..
            } if *decl_id != 0
                && !self
                    .lifted
                    .shell_scopes
                    .iter()
                    .any(|scope| scope.decl_id == *decl_id) =>
            {
                let variables = self.variables_of_roles(composed_roles(does_parents, body));
                if variables.is_empty() {
                    return;
                }
                let mut blocks: BTreeMap<usize, FrameBlock> = BTreeMap::new();
                for (frame, binding) in variables {
                    let (copy_in, copy_out) = self.cell_access(frame, binding);
                    let block = blocks.entry(frame).or_default();
                    block.copy_in.push(copy_in);
                    block.copy_out.push(copy_out);
                }
                self.lifted.shell_scopes.push(ShellScope {
                    decl_id: *decl_id,
                    blocks,
                });
            }
            _ => {}
        }
    }

    /// The inner variables that the bodies of `roles`, and of the roles those
    /// compose, name.
    // Cost: O(r * d), r = the roles reached, d = roles declared in code here.
    fn variables_of_roles(&self, mut roles: Vec<String>) -> Vec<(usize, usize)> {
        let mut variables = std::collections::BTreeSet::new();
        let mut next = 0;
        while let Some(name) = roles.get(next) {
            next += 1;
            let found = self
                .frames
                .iter()
                .rev()
                .find_map(|frame| frame.role_bodies.iter().rev().find(|role| role.name == *name));
            let Some(role) = found else { continue };
            variables.extend(role.variables.iter().copied());
            for name in &role.roles {
                if !roles.contains(name) {
                    roles.push(name.clone());
                }
            }
        }
        variables.into_iter().collect()
    }
}

/// Whether `binding` is a variable whose static value each entry of its scope
/// starts from. A native one starts from zero.
// Cost: O(1).
fn has_static_cell(binding: &Binding) -> bool {
    matches!(&binding.kind, BindingKind::Local { static_decl, .. }
        if !matches!(&**static_decl, Stmt::VarDecl { is_state: true, .. })
            && !matches!(&**static_decl, Stmt::VarDecl { type_constraint: Some(tc), .. }
                if crate::native_types::is_native_type_name(tc)))
}

impl Lifted {
    /// The statements that register `shells`, the types declared in the code of
    /// one statement, in order: a class whose roles need inner variables among
    /// the cells of those.
    // Cost: O(s * c), s = shells, c = classes that need cells.
    pub(in crate::runtime::begin_prologue) fn place_shells(
        &mut self,
        shells: Vec<NestedTypeShell>,
    ) -> Vec<Stmt> {
        let mut out = Vec::new();
        let mut plain = Vec::new();
        for shell in shells {
            let id = super::super::type_decl_id(&shell.decl);
            let Some(at) = self.shell_scopes.iter().position(|scope| Some(scope.decl_id) == id) else {
                plain.push(shell);
                continue;
            };
            if !plain.is_empty() {
                out.push(Stmt::NestedTypeShells(std::mem::take(&mut plain)));
            }
            let blocks = self.shell_scopes.swap_remove(at).blocks;
            out.extend(FrameBlock::nest(
                blocks,
                vec![Stmt::NestedTypeShells(vec![shell])],
            ));
        }
        if !plain.is_empty() {
            out.push(Stmt::NestedTypeShells(plain));
        }
        out
    }
}
