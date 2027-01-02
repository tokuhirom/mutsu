//! A role body's static aggregate lexicals (#21505).
//!
//! Rakudo compiles a role body once and runs it per specialization. A `sub`
//! of the body that runs before any specialization (an exported
//! `trait_mod:<is>` applied while the composing class is parsed) closes over
//! the body's *static* lexpad. Each specialization's frame starts from a
//! clone of that lexpad, and cloning an `Array`/`Hash` shares its element
//! storage once it has any. So what the sub stored before the composition is
//! what the composed methods read: Algorithm::Genetic's `is mutable` trait
//! fills `my @mutators`, and `method mutate` walks it.
//!
//! mutsu runs a role body per composition too, so it keeps one container per
//! (role, variable) for the body's subs to close over when the role is
//! declared, and a composition whose static container is non-empty binds its
//! variable to that container instead of a fresh one. An empty static
//! container still gives each composition its own variable, as on rakudo.

use super::*;

impl Interpreter {
    /// Bind each static aggregate of the role body `role_name` in the env for
    /// the body's `sub` declarations to close over, creating it at the role's
    /// first declaration. Returns the bindings it shadowed.
    // Cost: O(b), b = deferred body statements.
    pub(super) fn bind_role_body_static_aggregates(
        &mut self,
        role_name: &str,
        deferred_body_ops: &[crate::opcode::DeferredBodyOp],
    ) -> Vec<(String, Option<Value>)> {
        let mut shadowed = Vec::new();
        let mut statics: Vec<(String, Value)> = Vec::new();
        for op in deferred_body_ops {
            let Some(name) = static_aggregate_name(&op.raw) else {
                continue;
            };
            let fresh = if name.starts_with('@') {
                Value::real_array(Vec::new())
            } else {
                Value::hash(ValueMap::default())
            };
            let container = self
                .types.registry_mut()
                .role_body_static_aggregates
                .entry((role_name.to_string(), name.to_string()))
                .or_insert(fresh)
                .clone();
            statics.push((name.to_string(), container.clone()));
            shadowed.push((name.to_string(), self.env.insert(name.to_string(), container)));
        }
        if !statics.is_empty() {
            // The role's package statics are what its `sub`s read once the
            // env bindings are gone, as a class body's subs read theirs.
            self.lexicals.class_body_static_names.write(|t| {
                let marks = t.entry(role_name.to_string()).or_default();
                for (name, _) in &statics {
                    marks.insert(name.clone());
                }
            });
            self.lexicals.package_lexicals_write(|table| {
                let store = table.entry(role_name.to_string()).or_default();
                for (name, value) in statics {
                    store.insert(name, value);
                }
            });
        }
        shadowed
    }

    /// Put back what [`Self::bind_role_body_static_aggregates`] shadowed.
    // Cost: O(s), s = shadowed bindings.
    pub(super) fn restore_role_body_static_aggregates(
        &mut self,
        shadowed: Vec<(String, Option<Value>)>,
    ) {
        for (name, prior) in shadowed {
            match prior {
                Some(value) => {
                    self.env.insert(name, value);
                }
                None => {
                    self.env.remove(&name);
                }
            }
        }
    }

    /// After a composition ran the declaration `stmt`, bind the variable to
    /// the role's static container when something already stored into it.
    /// Otherwise the composition has a container of its own, and the rest of
    /// the body, which runs in the role's package, reads that one until
    /// [`Self::restore_role_body_statics`].
    // Cost: O(1) amortized (one map lookup and one env or store insert).
    pub(super) fn share_role_body_static_aggregate(&mut self, role_name: &str, stmt: &Stmt) {
        let Some(name) = static_aggregate_name(stmt) else {
            return;
        };
        let Some(container) = self
            .types.registry()
            .role_body_static_aggregates
            .get(&(role_name.to_string(), name.to_string()))
            .cloned()
        else {
            return;
        };
        if aggregate_is_filled(&container) {
            self.env.insert(name.to_string(), container);
        } else if let Some(own) = self.env.get(name).cloned() {
            self.lexicals.package_lexicals_write(|table| {
                if let Some(store) = table.get_mut(role_name) {
                    store.insert(name.to_string(), own);
                }
            });
        }
    }

    /// When a composition of the role is over, the role's package names its
    /// static containers again.
    // Cost: O(b), b = deferred body statements; plus a store insert for each
    // static aggregate among them.
    pub(super) fn restore_role_body_statics(
        &mut self,
        role_name: &str,
        deferred_body_ops: &[crate::opcode::DeferredBodyOp],
    ) {
        let statics: Vec<(String, Value)> = deferred_body_ops
            .iter()
            .filter_map(|op| static_aggregate_name(&op.raw))
            .filter_map(|name| {
                let key = (role_name.to_string(), name.to_string());
                let registry = self.types.registry();
                let container = registry.role_body_static_aggregates.get(&key)?.clone();
                Some((key.1, container))
            })
            .collect();
        if statics.is_empty() {
            return;
        }
        self.lexicals.package_lexicals_write(|table| {
            if let Some(store) = table.get_mut(role_name) {
                store.extend(statics);
            }
        });
    }
}

impl Interpreter {
    /// When the class `class` is complete, bind each role-body static
    /// aggregate its composition left empty to the role's static container,
    /// when something stored into that since. Rakudo specializes a role at
    /// the class's closing brace, after the class's own attribute traits, so
    /// a trait sub's stores land before the clone; mutsu composes the roles
    /// of the class header earlier, so the check is repeated here.
    // Cost: O(r * v), r = roles composed into `class`, v = their static
    // aggregates (a scan of the role statics only when any exist).
    pub(super) fn share_filled_role_body_statics(&mut self, class: &str) {
        if self.types.registry().role_body_static_aggregates.is_empty() {
            return;
        }
        let Some(roles) = self.types.registry().class_composed_roles.get(class).cloned() else {
            return;
        };
        let filled: Vec<(String, Value)> = {
            let registry = self.types.registry();
            registry
                .role_body_static_aggregates
                .iter()
                .filter(|((role, _), container)| {
                    roles.iter().any(|r| r == role) && aggregate_is_filled(container)
                })
                .map(|((_, name), container)| (name.clone(), container.clone()))
                .collect()
        };
        if filled.is_empty() {
            return;
        }
        self.lexicals.package_lexicals_write(|table| {
            let Some(store) = table.get_mut(class) else {
                return;
            };
            for (name, container) in filled {
                if store.get(name.as_str()).is_some_and(|v| !aggregate_is_filled(v)) {
                    store.insert(name, container);
                }
            }
        });
    }
}

/// Whether `container` is an `Array` or `Hash` holding anything.
// Cost: O(1).
fn aggregate_is_filled(container: &Value) -> bool {
    match container.view() {
        ValueView::Array(items, _) => !items.is_empty(),
        ValueView::Hash(map) => !map.is_empty(),
        _ => false,
    }
}

/// The name of an untyped `my @x` / `my %h` without an initializer, the only
/// declarations whose rakudo clone shares storage with the static lexpad.
// Cost: O(1).
fn static_aggregate_name(stmt: &Stmt) -> Option<&str> {
    match stmt {
        Stmt::VarDecl {
            name,
            anonymous: false,
            type_constraint: None,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            has_initializer: false,
            constant: None,
            bind: None,
            where_constraint: None,
            custom_traits,
            ..
        } if custom_traits.is_empty()
            && (name.starts_with('@') || name.starts_with('%'))
            && !name.contains('*')
            // `my ($p, $q) = 1, 2` reads the list it was just given.
            && !crate::ast::signature_decl::is_staging_name(name) =>
        {
            Some(name.as_str())
        }
        _ => None,
    }
}
