//! A role body's plain `sub`s, declared once more for each composing class.
//!
//! Rakudo runs a role body once per composing class, and a `sub` the body
//! declares closes over that run's lexicals. `role R { my $count = 10; method m
//! { f() }; sub f { ++$count } }` gives `K` and `L` a counter each, and a call
//! through `K.m` keeps incrementing `K`'s (#13957).
//!
//! mutsu persists the body's lexicals as statics of the composing class
//! (`persist_role_body_lexicals_except`), where the composed methods read and
//! write them. The body's `sub`s, though, are registered in the role's own
//! package and closed over the body run's plain values. So `++$count` read a
//! fresh `10` on every call and wrote to a copy nobody saw. Here each such
//! `sub` is declared again in the composing class's package, with the
//! class's static cells bound for the body's lexicals. A composed method,
//! which runs in that package, then finds the class's own copy first.

use super::*;
use std::collections::HashSet;

impl Interpreter {
    /// Whether the body of a role other than `role_name` declares a `sub` of
    /// one of the names of `candidates` (#23933).
    // Cost: O(r * s) for r = declared roles, s = the statements of their
    // bodies; O(1) for a role without subs.
    fn another_role_declares_sub(
        &self,
        role_name: &str,
        candidates: &[(&crate::opcode::DeferredBodyOp, Symbol)],
    ) -> bool {
        if candidates.is_empty() {
            return false;
        }
        self.types.registry().roles.iter().any(|(other, role)| {
            other.as_str() != role_name
                && role.deferred_body.iter().any(|op| {
                    matches!(&op.raw, Stmt::SubDecl { name, .. }
                        if candidates.iter().any(|(_, own)| own == name))
                })
        })
    }

    /// The registry keys of the routine `name` declared in `scope`: its own
    /// for a plain `sub`, one per candidate for a `multi`.
    // Cost: O(k), k = the keys of the base name.
    fn scope_routine_keys(&mut self, scope: Symbol, name: Symbol) -> Vec<Symbol> {
        let own = crate::qualified::qualified(scope, name);
        self.fn_keys_for_base(name.as_str())
            .iter()
            .copied()
            .filter(|key| {
                key.with_str(|key| {
                    key.strip_prefix(own.as_str())
                        .is_some_and(|rest| rest.is_empty() || rest.starts_with('/'))
                })
            })
            .collect()
    }

    /// Whether `package` is the composition scope of a role body.
    // Cost: O(1).
    pub(crate) fn is_composition_scope(&self, package: Symbol) -> bool {
        self.types
            .registry()
            .role_composition_scopes
            .contains(&package)
    }

    /// The package a type declared by the running code belongs to: the role,
    /// when that code is a role's body in a composition scope (`my class C` in
    /// a method of the role `R` is `R::C` in every class that does `R`).
    // Cost: O(1) outside a composition scope; in one O(n), n = its length.
    pub(crate) fn declaring_package_sym(&self) -> Symbol {
        use crate::runtime::registration_role_composition_scope::role_of_composition_scope;
        let current = self.current_package_sym();
        if !self.is_composition_scope(current) {
            return current;
        }
        role_of_composition_scope(current).unwrap_or(current)
    }

    /// Whether `current` is a composition scope of the role `role`.
    // Cost: O(1) outside a composition scope; in one O(n), n = its length.
    pub(crate) fn runs_in_composition_of(&self, role: Symbol, current: Symbol) -> bool {
        use crate::runtime::registration_role_composition_scope::role_of_composition_scope;
        self.is_composition_scope(current) && role_of_composition_scope(current) == Some(role)
    }

    /// The composition scope (`role_composition_scope`) that the routine `cf`,
    /// called for its declaration in `package`, runs in; `None` when it is not
    /// written in a role's body or the role has no such scope there.
    ///
    /// A role body's code compiles once, for the package the role is declared
    /// in, and each composition declares its `sub`s again in its own scope
    /// (#24437). A `sub` nested in one of them is declared as it runs, so the
    /// scope is the running package then.
    // Cost: O(1); O(n), n = the length of the scopes' names, when `package` and
    // the running package are two scopes.
    pub(crate) fn composition_scope_of(
        &self,
        cf: &crate::opcode::CompiledFunction,
        package: Symbol,
    ) -> Option<Symbol> {
        if !cf.code.declared_in_role {
            return None;
        }
        let is_scope = |scope: &Symbol| self.is_composition_scope(*scope);
        // The composition's own declaration of a body `sub`.
        if is_scope(&cf.package_sym()) {
            return Some(cf.package_sym());
        }
        let current = Some(self.current_package_sym()).filter(is_scope);
        let Some(package) = Some(package).filter(is_scope) else {
            return current;
        };
        // A nested `sub` belongs to the run that declares it. `package` can come
        // from a call cache that another class's run filled.
        use crate::runtime::registration_role_composition_scope::role_of_composition_scope;
        current
            .filter(|current| {
                *current != package
                    && role_of_composition_scope(*current) == role_of_composition_scope(package)
            })
            .or(Some(package))
    }

    /// The code object `routine` of a `sub` nested in a role's code, made while
    /// a composition of the role runs: it keeps the composition's scope as its
    /// package, so that a call from anywhere finds the body's subs (#24528).
    // Cost: O(1).
    pub(crate) fn keep_composition_scope(&mut self, routine: Value) -> Value {
        if self.types.registry().role_composition_scopes.is_empty() {
            return routine;
        }
        let running = self.current_package_sym();
        let ValueView::Sub(data) = routine.view() else {
            return routine;
        };
        let nested = data.package != running
            && data.compiled_routine.as_ref().is_some_and(|cf| cf.code.declared_in_role)
            && self.is_composition_scope(running);
        if !nested {
            return routine;
        }
        let mut data = data.clone();
        data.make_mut().package = running;
        Value::sub_value(data)
    }

    /// Declare `role`'s (named `role_name`) plain body `sub`s again in the
    /// role's composition scope in `class` (`role_composition_scope`), closed
    /// over `class`'s statics for the names in `declared` (the body's
    /// lexicals). Only a non-exported `sub`, `multi` or `proto` is re-declared:
    /// an exported one belongs to the role (it is registered once, at
    /// declaration). A `sub` with custom traits is re-declared only when its
    /// traits did not wrap it or rebind its body (`role_body_sub_reclosable`),
    /// and its traits are not run again (#13645, #18721). The composed role
    /// methods run in that scope; the class's own methods keep calling the
    /// routines of the class and of its outer scopes (#14177).
    /// `home` is the package that holds the body's lexicals
    /// (`role_body_lexicals_home`).
    /// `params` are the composition's value parameters (`:$prefix`), bound in
    /// the env as well so a `sub` that reads one sees this composition's value
    /// (#15100). With `traited` false (the composition's parameters are only
    /// type captures), a sub with custom traits is left to the role's one
    /// routine, and only the untraited subs are re-declared with this
    /// composition's types bound (#22604).
    // Cost: O(s + v + p), s = the body's statements, v = `declared`, p = `params`; plus one
    // sub registration per re-declared sub.
    pub(super) fn register_role_body_subs_per_composer(
        &mut self,
        class: &str,
        class_body: &crate::opcode::ClassBodyNames,
        (role_name, role): (&str, &RoleDef),
        (home, declared): (Symbol, &HashSet<String>),
        params: &[(String, Value)],
        traited: bool,
    ) -> Result<(), RuntimeError> {
        let class_sym = Symbol::intern(class);
        let scope = crate::runtime::registration_role_composition_scope::role_composition_scope(
            class_sym,
            Symbol::intern(role_name),
        );
        let candidates: Vec<(&crate::opcode::DeferredBodyOp, Symbol)> = role
            .deferred_body
            .iter()
            .filter(|op| op.kind == crate::opcode::DeferredBodyOpKind::Plain)
            .filter_map(|op| match &op.raw {
                Stmt::ProtoDecl {
                    name,
                    is_method: false,
                    is_export: false,
                    custom_traits,
                    ..
                } if custom_traits.is_empty() => Some((op, *name)),
                Stmt::SubDecl {
                    name,
                    is_export: false,
                    name_expr: None,
                    custom_traits,
                    ..
                } if custom_traits
                    .iter()
                    .all(|(name, _)| crate::compiler::is_method_sub_form_mark(name) || crate::compile_time_loader::is_parse_stamp_trait(name))
                    || (traited && self.role_body_sub_reclosable(role_name, name.as_str())) =>
                {
                    Some((op, *name))
                }
                _ => None,
            })
            .collect();
        // When the class or another role declares a `sub` of one of the names,
        // the body's subs are declared again for this composer even when they
        // close over nothing of it, so they keep reaching each other and not
        // the other one's.
        let shadowed = candidates
            .iter()
            .any(|(_, name)| class_body.subs.contains(name)) || self.another_role_declares_sub(role_name, &candidates);
        let subs: Vec<&crate::opcode::DeferredBodyOp> = candidates
            .into_iter()
            .filter(|(_, name)| self.scope_routine_keys(scope, *name).is_empty())
            .map(|(op, _)| op)
            .collect();
        if subs.is_empty() {
            return Ok(());
        }
        // The class's cells for the body's lexicals, bound in place of the
        // body run's plain values while the subs are declared.
        let cells: Vec<(String, Value)> = match self.lexicals.package_lexicals.read().get(home.as_str()) {
            Some(statics) => declared
                .iter()
                .filter_map(|name| {
                    statics
                        .get(name.as_str())
                        // A scalar's static is its cell; an `@`/`%` static is
                        // the aggregate itself, whose storage every holder
                        // shares, so binding it closes the sub over this
                        // class's own aggregate (#17854).
                        .filter(|value| value.is_container_ref() || name.starts_with(['@', '%']))
                        .map(|cell| (name.clone(), cell.clone()))
                })
                .collect(),
            None => Vec::new(),
        };
        // A type of the body is bound beside them: its name means the type
        // where a variable has it too (`my role R {}; my $R`).
        let types: Vec<(String, Value)> = match self.lexicals.package_lexicals.read().get(home.as_str()) {
            Some(statics) => cells
                .iter()
                .filter_map(|(name, _)| {
                    let key = crate::term_names::lexical_type_key(name);
                    statics.get(key.as_str()).map(|value| (key, value.clone()))
                })
                .collect(),
            None => Vec::new(),
        };
        // The composition's value parameters (`:$prefix`) are bound the same
        // way: the role's own registration was made without them (#15100).
        let mut cells = cells;
        cells.extend(types);
        cells.extend(params.iter().cloned());
        // With no body lexicals to close over, the role's own registration
        // already serves every composer that does not shadow one of its subs.
        // A composer whose variables the role's code names has the scope already
        // (`scope_role_names_beside`): the body's methods run there.
        let scoped = self.is_composition_scope(scope);
        if cells.is_empty() && !shadowed && !scoped {
            return Ok(());
        }
        self.types.registry_mut().role_composition_scopes.insert(scope);
        if home != scope {
            self.lexicals
                .share_role_body_statics_with_scope(class, scope.as_str(), declared);
        }
        // A sub declaration also binds `&name` in the env, where the class's
        // own same-named sub is bound; that binding is put back afterwards.
        let mut redeclared: Vec<Symbol> = subs
            .iter()
            .filter_map(|op| match &op.raw {
                Stmt::SubDecl { name, .. } | Stmt::ProtoDecl { name, .. } => Some(*name),
                _ => None,
            })
            .collect();
        redeclared.sort_unstable_by_key(|name| name.as_str());
        redeclared.dedup();
        let amp_names: Vec<String> = redeclared.iter().map(|name| format!("&{name}")).collect();
        let saved: Vec<(String, Option<Value>)> = cells
            .iter()
            .map(|(name, _)| name)
            .chain(amp_names.iter())
            .map(|name| (name.clone(), self.env.get(name).cloned()))
            .collect();
        for (name, cell) in cells {
            self.env.insert(name, cell);
        }
        let saved_package = self.current_package().to_string();
        self.set_current_package(scope.as_str().to_string());
        let saved_file = self.enter_source_file(role.decl_file.as_deref());
        let mut result = Ok(());
        for op in subs {
            result = match &op.chunk {
                Some(chunk) => self.run_compiled_block_raw(&chunk.code, &chunk.fns),
                None => self.run_role_body_stmt(&op.raw),
            }
            .map(|_| ());
            if result.is_err() {
                break;
            }
        }
        self.leave_source_file(saved_file);
        self.set_current_package(saved_package);
        for (name, prior) in saved {
            crate::runtime::registration_class_compose_body::restore_env_entry(&mut self.env, &name, prior);
        }
        // The composition happens once per class but can run inside a routine
        // that declares inner routines. That routine's exit restores the
        // routine registry to its entry state, which would drop these
        // class-package subs while the composed class (cached) outlives them;
        // a later construction then finds only the role's own `sub`, closed
        // over none of the composition's parameters (#16899). They belong to
        // the class's package, so they are kept like an `our` sub.
        if result.is_ok() {
            for name in &redeclared {
                for key in self.scope_routine_keys(scope, *name) {
                    let def = self.types.routines().functions.get(&key).cloned();
                    if let Some(def) = def {
                        std::sync::Arc::make_mut(
                            &mut self.types.routines_mut().our_scoped_functions,
                        )
                        .insert(key, def);
                    }
                }
            }
        }
        if result.is_ok() {
            self.share_role_sub_captures(role_name);
        }
        // A parametric composition's lexical-package copy of each re-declared
        // sub knows nothing of the composition's parameters (#15100).
        if result.is_ok() && !params.is_empty() {
            for name in &redeclared {
                self.unseclude_role_lexical_routine(
                    name.as_str(),
                    class,
                    role_name,
                    role.decl_file.as_deref(),
                );
            }
        }
        result
    }

    /// Take the variables `names` out of the env; what each was bound to.
    // Cost: O(v), v = `names`.
    pub(crate) fn set_aside_env_names(
        &mut self,
        names: &HashSet<String>,
    ) -> Vec<(String, Option<Value>)> {
        names
            .iter()
            .map(|name| (name.clone(), self.env.remove(name)))
            .collect()
    }

    /// Take the variables `declared` of an earlier run of `role`'s body `ops`
    /// out of the role's package, where a later run of `my $v` would find and
    /// reuse them. The static containers of the body stay
    /// (`bind_role_body_static_aggregates`).
    // Cost: O(v + b), v = `declared`, b = the body's statements.
    pub(crate) fn set_aside_role_statics(
        &mut self,
        role: &str,
        ops: &[crate::opcode::DeferredBodyOp],
        declared: &HashSet<String>,
    ) -> Vec<(String, Value)> {
        let mut taken = Vec::new();
        self.lexicals.package_lexicals_write(|table| {
            if let Some(statics) = table.get_mut(role) {
                for name in declared {
                    if let Some(value) = statics.remove(name) {
                        taken.push((name.clone(), value));
                    }
                }
            }
        });
        self.restore_role_body_statics(role, ops);
        taken
    }

    /// Put back what [`Self::set_aside_role_statics`] took.
    // Cost: O(v), v = `statics`.
    pub(crate) fn put_back_role_statics(&mut self, role: &str, statics: Vec<(String, Value)>) {
        if statics.is_empty() {
            return;
        }
        self.lexicals.package_lexicals_write(|table| {
            table.entry(role.to_string()).or_default().extend(statics);
        });
    }

    /// Keep the lexicals `declared` that `role`'s body left in the env when it
    /// ran for a mixin type (`Int+{R}`). The first such type uses the role's
    /// own package. A `later` one gets the composition scope, with the body's
    /// subs closed over it, so that `1 but R` and `"x" but R` do not share the
    /// variables (#24528).
    // Cost: O(v) for the first type, else `register_role_body_subs_per_composer`.
    pub(crate) fn keep_mixin_body_lexicals(
        &mut self,
        role_name: &str,
        later: Option<(Symbol, &RoleDef)>,
        declared: &HashSet<String>,
    ) -> Result<(), RuntimeError> {
        let Some((mixin_type, role)) = later else {
            self.persist_role_body_lexicals(role_name, declared);
            return Ok(());
        };
        let scope = crate::runtime::registration_role_composition_scope::role_composition_scope(
            mixin_type,
            Symbol::intern(role_name),
        );
        self.types.registry_mut().role_composition_scopes.insert(scope);
        self.persist_role_body_lexicals(scope.as_str(), declared);
        self.register_role_body_subs_per_composer(
            mixin_type.as_str(),
            &Default::default(),
            (role_name, role),
            (scope, declared),
            &[],
            false,
        )
    }

    /// Give `role`'s body a composition scope of its own in `class` when the
    /// class's body declares a variable or constant of the name of one of the role's
    /// parameters `params`: the role's methods run in that scope, and read
    /// their parameter instead of the class's variable. The scope holds the
    /// parameters as its statics, over the class's, for the code that reads
    /// them there (attribute defaults, `TWEAK`, closures).
    // Cost: O(p * b), p = `params`, b = the variables of `class_body`.
    pub(super) fn scope_role_parameters_beside<'a>(
        &mut self,
        class: &str,
        role: &str,
        class_body: &crate::opcode::ClassBodyNames,
        params: impl Iterator<Item = (&'a String, &'a Value)>,
    ) {
        let shadowed: Vec<(String, Value)> = params
            .filter(|(name, _)| {
                let mut own = class_body.vars.iter().chain(&class_body.constants);
                own.any(|var| var.as_str() == *name)
            })
            .map(|(name, value)| {
                // A cell of its own: a write by name would go through to the
                // cell of the class's variable otherwise.
                let cell = crate::runtime::registration_class_body_exit::share_body_static_scalar(
                    name,
                    value.clone(),
                    Some(crate::ast::ReadonlyKind::Alias),
                );
                (name.clone(), cell)
            })
            .collect();
        if shadowed.is_empty() {
            return;
        }
        let scope = crate::runtime::registration_role_composition_scope::role_composition_scope(
            Symbol::intern(class),
            Symbol::intern(role),
        );
        self.types.registry_mut().role_composition_scopes.insert(scope);
        self.lexicals.hold_scope_statics(scope.as_str(), shadowed);
    }

    /// The package that holds the lexicals `role`'s body leaves in `class`:
    /// the class's, whose code reads its statics there, or the composition
    /// scope when the class's body or another role's declares one of the names
    /// too (`declared`: the role body's own), or the class's code names one,
    /// which is then a variable around the class. Each body then keeps its own
    /// variable, and the role's methods run in the scope
    /// (`role_method_scope`, #24086).
    // Cost: O(v + b), v = `declared`, b = the names of `class_body`.
    pub(super) fn role_body_lexicals_home(
        &mut self,
        class: &str,
        role: &str,
        class_body: &crate::opcode::ClassBodyNames,
        declared: &HashSet<String>,
    ) -> Symbol {
        let class_sym = Symbol::intern(class);
        let role_sym = Symbol::intern(role);
        if let Some(scope) = self.types.role_body_scope(class_sym, role_sym) {
            return scope;
        }
        // A sigilless name is held under its term or type key.
        let bare = |name: &str| {
            name.trim_start_matches(crate::term_names::TERM_PREFIX)
                .trim_start_matches(crate::term_names::LEXICAL_TYPE_PREFIX)
                .to_string()
        };
        let taken = !declared.is_empty()
            && (self
                .lexicals
                .class_body_static_names
                .read()
                .get(class)
                .is_some_and(|names| names.iter().any(|name| declared.contains(&bare(name))))
                || class_body
                    .vars
                    .iter()
                    .chain(&class_body.named)
                    .any(|name| declared.contains(name.as_str()))
                || class_body.enum_keys.iter().any(|key| {
                    declared.contains(&crate::runtime::enum_bare_names::enum_bare_key(key.as_str()))
                }));
        if !taken {
            return class_sym;
        }
        let scope = crate::runtime::registration_role_composition_scope::role_composition_scope(
            class_sym, role_sym,
        );
        self.types.registry_mut().role_composition_scopes.insert(scope);
        scope
    }
}

impl crate::runtime::lexical_state::LexicalState {
    /// Make the role body's lexicals that `class` holds as statics (`declared`)
    /// statics of the composition scope `scope` too, sharing the same cells: a
    /// role method or sub running in the scope reads and writes the body's
    /// lexicals there, and must see what one running in `class` did.
    /// So are the types and sigilless terms of the body, and the declared types
    /// of the variables: the scope does not see what else the class holds.
    // Cost: O(s), s = the statics of `class`.
    fn share_role_body_statics_with_scope(
        &mut self,
        class: &str,
        scope: &str,
        declared: &HashSet<String>,
    ) {
        let shared: Vec<(String, Value)> = match self.package_lexicals.read().get(class) {
            Some(statics) => statics
                .iter()
                .filter(|(key, _)| {
                    let name = key
                        .strip_prefix(crate::term_names::TERM_PREFIX)
                        .or_else(|| key.strip_prefix(crate::term_names::LEXICAL_TYPE_PREFIX))
                        .unwrap_or(key.as_str());
                    declared.contains(key.as_str()) || declared.contains(name)
                })
                .map(|(key, value)| (key.clone(), value.clone()))
                .collect(),
            None => return,
        };
        let types: Vec<(String, String)> = match self.class_body_static_types.read().get(class) {
            Some(types) => shared
                .iter()
                .filter_map(|(name, _)| {
                    let lane = match name.starts_with(['@', '%']) {
                        true => crate::runtime::runtime_var_meta::type_meta_key_for_sym(
                            Symbol::intern(name),
                        )
                        .resolve(),
                        false => name.clone(),
                    };
                    types.get(&lane).map(|tc| (lane, tc.clone()))
                })
                .collect(),
            None => Vec::new(),
        };
        if !types.is_empty() {
            self.class_body_static_types
                .write(|t| t.entry(scope.to_string()).or_default().extend(types));
        }
        if shared.is_empty() {
            return;
        }
        self.hold_scope_statics(scope, shared);
    }

    /// Make `statics` statics of the composition scope `scope`.
    // Cost: O(v), v = `statics`.
    fn hold_scope_statics(&mut self, scope: &str, statics: Vec<(String, Value)>) {
        self.class_body_static_names.write(|t| {
            let marks = t.entry(scope.to_string()).or_default();
            marks.extend(statics.iter().map(|(name, _)| name.clone()));
        });
        self.package_lexicals_write(|table| {
            table.entry(scope.to_string()).or_default().extend(statics);
        });
    }
}
