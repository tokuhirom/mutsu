//! A role's lexical captures, given to the classes that composed it before the
//! role's declaring scope ran (#13358).
//!
//! A class declaration can be composed ahead of its source position: an
//! `our class E does R {}` is registered at program start by its hoisted
//! forward shell, and a nested declaration by its compile-time shell. When the
//! role it composes is declared in a block (`{ my $h = 5; role R { method h {
//! $h } } }`), that composition ran before the block did, so the methods and
//! attribute defaults it copied out of the role carry no capture of the
//! block's variables. The role's own registration, when the block runs, files
//! those captures (`capture_declared_role_method_envs`,
//! `capture_attr_decl_lexicals`); this pass hands them on to the copies the
//! earlier composition made, as Rakudo's role methods close over the role
//! body's scope however early the composing class was composed.

use crate::runtime::Interpreter;
use crate::symbol::Symbol;

impl Interpreter {
    /// Give every class that composed `role` the captures the role's current
    /// registration holds: a composed method takes its role method's
    /// `captured_env` (matched by name and candidate order), a composed attribute its
    /// role attribute's default capture (matched by name and sigil).
    // Cost: O(c * (r + m + a)), c = classes with composed roles, r = roles each
    // composed, m = methods and a = attributes of a class composing `role`.
    pub(crate) fn give_role_captures_to_composed_classes(&mut self, role: &str, role_id: u64) {
        let (method_envs, attr_envs, family) = {
            let registry = self.registry();
            // A parametric family's candidates share the name: the captures
            // and bodies come from the candidate that `role_id` registered,
            // and go only to the copies a class took from that candidate
            // (#20911).
            let candidates = registry.role_candidates.get(role);
            let family = candidates.is_some_and(|candidates| candidates.len() > 1);
            let candidate = candidates.and_then(|candidates| {
                candidates
                    .iter()
                    .find(|candidate| candidate.role_def.role_id == role_id)
                    .map(|candidate| &candidate.role_def)
            });
            let Some(role_def) = candidate.or_else(|| registry.roles.get(role).map(|def| &**def))
            else {
                return;
            };
            // Per method name, the role's own candidates' captures in
            // declaration order (`None` for a candidate with no capture).
            // With each, the body the unit compiled, which a class the parse
            // composed took from the parse's compile (#20911).
            let method_envs: Vec<(Symbol, Vec<RoleMethodRow>)> = role_def
                .methods
                .iter()
                .map(|(name, defs)| {
                    let envs = defs
                        .iter()
                        .filter(|def| def.role_origin.is_none())
                        .map(|def| RoleMethodRow {
                            body: std::sync::Arc::clone(&def.body),
                            env: def.captured_env.clone(),
                            code: def.compiled_code.clone(),
                            fns: def.compiled_fns.clone(),
                        })
                        .collect::<Vec<_>>();
                    (Symbol::intern(name), envs)
                })
                .filter(|(_, envs)| {
                    envs.iter()
                        .any(|row| row.env.is_some() || row.code.is_some())
                })
                .collect();
            let attr_envs: Vec<(String, char, crate::env_capture_view::CapturedScope)> = role_def
                .attributes
                .iter()
                .filter_map(|attr| {
                    let env = attr.captured_env.clone()?;
                    Some((attr.name.clone(), attr.sigil, env))
                })
                .collect();
            (method_envs, attr_envs, family)
        };
        if method_envs.is_empty() && attr_envs.is_empty() {
            return;
        }
        let classes: Vec<String> = self
            .registry()
            .class_composed_roles
            .iter()
            .filter(|(_, roles)| {
                roles
                    .iter()
                    .any(|r| r.split_once('[').map_or(r.as_str(), |(base, _)| base) == role)
            })
            .map(|(class, _)| class.clone())
            .collect();
        let mut registry = self.registry_mut();
        if !method_envs.is_empty() {
            registry.bump_method_generation();
        }
        let receives = |attr: &crate::runtime::ClassAttributeDef| {
            attr_envs
                .iter()
                .find(|(name, sigil, _)| *name == attr.name && *sigil == attr.sigil)
        };
        for class in classes {
            // A class name nothing interned owns no method rows. Interning
            // it anyway made a symbol for each of the ~160 built-in
            // `X::Comp::*` classes whenever a module declared `role X::Comp`.
            let owner = Symbol::lookup(&class);
            for (name, envs) in &method_envs {
                let Some(defs) = owner.and_then(|owner| registry.user_methods_mut(owner, *name))
                else {
                    continue;
                };
                // The composed copies keep the role's candidate order.
                // In a family, a copy is this candidate's when it shares the
                // candidate method's body.
                let composed = defs.iter_mut().filter(|def| {
                    def.role_origin.as_deref() == Some(role)
                        && def.original_role.as_deref().is_none_or(|r| r == role)
                        && (!family
                            || envs
                                .iter()
                                .any(|row| std::sync::Arc::ptr_eq(&row.body, &def.body)))
                });
                for (def, row) in composed.zip(envs) {
                    if let Some(env) = &row.env {
                        def.captured_env = Some(env.clone());
                    }
                    if let Some(code) = &row.code {
                        def.compiled_code = Some(code.clone());
                        def.compiled_fns = row.fns.clone();
                    }
                }
            }
            // A built-in exception class's undeclared table rows have
            // literal defaults with no scope to receive (#18956). A class
            // with no receiving attribute is left alone: writing to it would
            // copy a built-in class out of the catalogue for nothing, and a
            // catalogue row that declares no attribute is not even built.
            let any_receives = !attr_envs.is_empty()
                && registry.classes.may_declare_attributes(&class)
                && registry.classes.get(&class).is_some_and(|class_def| {
                    class_def
                        .attributes
                        .without_table()
                        .iter()
                        .any(|attr| receives(attr).is_some())
                });
            if any_receives && let Some(class_def) = registry.classes.get_mut(&class) {
                for attr in class_def.attributes.without_table_mut().iter_mut() {
                    if let Some((_, _, env)) = receives(attr) {
                        attr.captured_env = Some(env.clone());
                    }
                }
            }
        }
    }
}

/// One of a role's own method candidates, as its composed copies receive it.
struct RoleMethodRow {
    body: std::sync::Arc<Vec<crate::ast::Stmt>>,
    env: Option<crate::env::Env>,
    code: Option<std::sync::Arc<crate::opcode::CompiledCode>>,
    fns: Option<std::sync::Arc<crate::opcode::CompiledFns>>,
}
