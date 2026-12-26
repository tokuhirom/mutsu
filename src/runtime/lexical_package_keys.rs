//! Package-qualified names whose head is a lexical package (`my package tmp`,
//! `my class X`): `tmp::Foo`, `$X::v`, `@X::a`.
//!
//! A lexical package is stored under a mangled name, its spelling plus the
//! declaration's id (`tmp\0<id>`, ADR-0047), so two declarations of the same
//! spelling in different scopes are two packages with two stashes (#17449).
//! Their members are keyed under that storage name (`tmp\0<id>::Foo`). The
//! qualified spelling the program writes resolves its head lexically, as
//! rakudo does: through the `tmp` the scope binds, to that declaration's
//! storage name. Mirroring the members under the facing spelling
//! (`tmp::Foo`) instead made every declaration of the spelling share one key,
//! so the last one written won everywhere.

use super::Interpreter;
use crate::symbol::Symbol;
use crate::value::ValueView;

/// The package `name` as the program writes it: without the declaration ids of
/// the lexical packages in it (`P\0<id>::R` is `P::R`).
// Cost: O(|name|).
pub(crate) fn written_package_name(name: &str) -> std::borrow::Cow<'_, str> {
    if !name.contains('\u{0}') {
        return name.into();
    }
    // An id ends where the next package separator or the name does.
    let mut parts = name.split('\u{0}');
    let mut written = parts.next().unwrap_or_default().to_string();
    for part in parts {
        written.push_str(part.find(':').map_or("", |end| &part[end..]));
    }
    written.into()
}

impl Interpreter {
    /// `key` (`tmp::Foo`, `$X::v`, `@X::a`) with its head replaced by the
    /// storage name of the lexical package the head is bound to here
    /// (`tmp\0<id>::Foo`); `None` when the key is not qualified or its head is
    /// not a lexical package in scope.
    // Cost: O(s) amortized, s = segments of the key (memoized splits, one env
    // probe for the head).
    pub(crate) fn lexical_package_key(&self, key: &str) -> Option<Symbol> {
        let key_sym = Symbol::intern(key);
        let var = crate::qualified::split_qualified_var(key_sym)?;
        let qualifier = Symbol::intern(var.pkg);
        let segments = crate::qualified::segments(qualifier);
        let (&head, rest) = segments.split_first()?;
        let storage = self.lexical_package_storage(head)?;
        let package = rest.iter().fold(storage, |pkg, &segment| {
            crate::qualified::qualified(pkg, segment)
        });
        let member = Symbol::intern(&format!("{}{}", var.sigil, var.bare));
        Some(crate::qualified::qualified_var(package, member))
    }

    /// The storage name (`tmp\0<id>`) of the lexical package `head` is bound
    /// to in the running scope, in the block of the running package or one
    /// around it, or at the top level of the running module, when it is one.
    // Cost: O(1) expected, one env probe; without a binding O(d), d = depth of
    // the running package.
    pub(crate) fn lexical_package_storage(&self, head: Symbol) -> Option<Symbol> {
        self.bound_lexical_package(head)
            .or_else(|| self.resolve_package_block_type(head.as_str()))
            // A module's routine called from another unit: the module's own.
            .or_else(|| {
                crate::symbol::may_have_lexical_storage(head)
                    .then(|| self.module.unit_lexical_type(self.current_unit, head))?
            })
    }

    /// The storage name of the lexical package `head` that the environment
    /// binds, when it does.
    // Cost: O(1) expected, one env probe.
    fn bound_lexical_package(&self, head: Symbol) -> Option<Symbol> {
        // The env binding only: the package-chain fallback of
        // `lexical_type_binding_sym` reads `our` variables, which ask here.
        let env = self.env();
        let bound = env
            .get_lexical_type_binding(crate::term_names::lexical_type_key_sym(head), head)
            .or_else(|| env.get_sym(head))?;
        let ValueView::Package(storage) = bound.view() else {
            return None;
        };
        let text = storage.as_str();
        (text.len() > head.as_str().len()
            && text.starts_with(head.as_str())
            && text.as_bytes()[head.as_str().len()] == 0)
            .then_some(storage)
    }

    /// The package the running scope itself declared under the bare name
    /// `head`: a lexical package's storage name (`tmp\0<id>`), or the
    /// package-qualified name a package declared inside another package
    /// gets (`my package Configuration { }` in `module M` is
    /// `M::Configuration`, as on rakudo). `None` when `head` is bound to no
    /// package here, or only to the global package of that very spelling --
    /// which a module merely loaded somewhere may have put in the env.
    // Cost: O(d) expected, d = depth of the running package (one env probe,
    // then one registry probe per enclosing package).
    pub(crate) fn own_package_binding(&self, head: Symbol) -> Option<Symbol> {
        if let Some(storage) = self.lexical_package_storage(head) {
            return Some(storage);
        }
        let env = self.env();
        let bound = env
            .get_lexical_type_binding(crate::term_names::lexical_type_key_sym(head), head)
            .or_else(|| env.get_sym(head));
        if let Some(bound) = bound
            && let ValueView::Package(package) = bound.view()
            && package != head
            && crate::qualified::unqualified_part(package).with_str(|short| {
                short.split_once('\u{0}').map_or(short, |(bare, _)| bare) == head.as_str()
            })
        {
            return Some(package);
        }
        // A package nested in the running package (or one of its enclosing
        // ones) is found through the package chain, not an env binding.
        if let Some(nested) = self.resolve_type_in_current_package(head.as_str())
            && nested != head.as_str()
        {
            return Some(Symbol::intern(&nested));
        }
        crate::qualified::package_ancestors(self.current_package_sym())
            .filter(|pkg| !crate::qualified::is_global_package(*pkg))
            .map(|pkg| crate::qualified::qualified(pkg, head))
            .find(|candidate| {
                candidate.with_str(|text| {
                    self.module.chain_declared_packages.contains(text)
                        || self.types.is_known_package(text)
                })
            })
    }

    /// Bind the short name of a package declared in the running package's
    /// block (`my package G { }` in `module M`, stored as `M::G`), as rakudo
    /// installs that lexical: it shadows a same-named outer type in the
    /// block, whose env tier drops the binding when it ends (#18481).
    /// `written_short` says the declaration spelled the short name itself (a
    /// `my package` with a storage name): it is bound whatever package is
    /// running, so a method body's `my package V` (compiled under its class,
    /// run under its caller's package) is reachable as `V` (#21335).
    // Cost: O(1) expected: one name split, one env probe and insert.
    pub(crate) fn bind_nested_package_short_name(
        &mut self,
        name: &str,
        value: &crate::value::Value,
        written_short: bool,
    ) {
        let name_sym = Symbol::intern(name);
        let Some(parent) = crate::qualified::package_parent(name_sym) else {
            return;
        };
        if (!written_short && parent != self.current_package_sym())
            || self.types.is_role(parent.as_str())
        {
            return;
        }
        let short = crate::qualified::unqualified_part(name_sym);
        self.save_lexical_type_binding_for_scope_exit(short.as_str());
        self.env_mut()
            .insert(short.as_str().to_string(), value.clone());
        if let ValueView::Package(storage) = value.view() {
            self.types.register_package_block_type(name_sym, storage);
            // Its package may be a lexical one, whose routines run under the
            // storage name (`A\0<id>::In`).
            if let Some(package) = crate::qualified::package_parent(storage)
                && package != parent
            {
                self.types.register_package_block_type(
                    crate::qualified::qualified(package, short),
                    storage,
                );
            }
        }
    }

    /// The storage name of the type or package `name` that the running
    /// package's block, or an enclosing package's, declared under that short
    /// name (#18481).
    // Cost: O(1) when no package block declared a type; else O(d), d = depth
    // of the running package (one qualify and one probe per package).
    pub(crate) fn resolve_package_block_type(&self, name: &str) -> Option<Symbol> {
        if self.types.package_block_types.is_empty() || name.is_empty() {
            return None;
        }
        let short = crate::qualified::known_symbol(name);
        if crate::qualified::is_qualified(short) {
            return None;
        }
        // A method runs under its caller's package or `GLOBAL`: the block it is
        // written in is its class's.
        let method_class = self.types.method_class_stack_top_str().map(Symbol::intern);
        method_class
            .into_iter()
            .flat_map(crate::qualified::package_ancestors)
            .chain(crate::qualified::package_ancestors(
                self.current_package_sym(),
            ))
            .filter(|pkg| !crate::qualified::is_global_package(*pkg))
            .find_map(|pkg| {
                self.types
                    .package_block_types
                    .get(&crate::qualified::qualified(pkg, short))
                    .copied()
            })
    }

    /// The storage name (`Inner\0<id>`) of the lexical type (`my class` /
    /// `my role`) the running scope binds under the type-only key of `name`
    /// -- also in a closure that captured that binding from the block that
    /// declared it, after the block exited (#18177). `None` for a qualified
    /// name or one no lexical type of this spelling is bound to here.
    // Cost: O(1) expected: the key's process-wide absence probe, else one
    // env walk of the type-only key and one registry probe.
    pub(crate) fn bound_lexical_type_storage(&self, name: &str) -> Option<Symbol> {
        // A core type's spelling keeps the existing resolution: a lexical
        // refinement of it (`my class DateTime is DateTime`) is handled where
        // it is declared, and code the runtime itself composes (the slang
        // host's `grammar Raku::Grammar`, implicitly `is Grammar`) must not
        // pick up a module's file-scope `my role Grammar`.
        if name.is_empty() {
            return None;
        }
        // One lookup of the text serves both the qualification flag and the
        // binding key below.
        self.bound_lexical_type_storage_sym(crate::qualified::known_symbol(name))
    }

    /// [`Self::bound_lexical_type_storage`] for a caller that already holds
    /// the spelling's symbol `head`.
    // Cost: O(1) when no lexical type of the spelling was ever declared (one
    // flag load); else as `bound_lexical_type_storage`.
    pub(crate) fn bound_lexical_type_storage_sym(&self, head: Symbol) -> Option<Symbol> {
        // No `name\0...` storage key was ever interned: no lexical type of
        // this spelling exists anywhere, so the walk below could only miss
        // (or find an ordinary package's own binding, which answers `None`).
        if !crate::symbol::may_have_lexical_storage(head) || crate::qualified::is_qualified(head) {
            return None;
        }
        let name = head.as_str();
        // An import of a type spelled like a core one is the exception: it is
        // what the importing scope reads (#24712).
        let imported_core = self.types.imported_core_type_names.contains(&head);
        if name.is_empty()
            || (!imported_core && crate::builtin_types::catalog::builtin_type_info(name).is_some())
        {
            return None;
        }
        let env = self.env();
        let bound = env
            .get_lexical_type_binding(crate::term_names::lexical_type_key_sym(head), head)
            .or_else(|| {
                // A `use` binds the type as a term of the scope holding it
                // (`Compiler::bind_block_imported_vars`), a hook under its name.
                imported_core.then(|| {
                    env.get_sym(crate::runtime::term_names::term_key_sym(head))
                        .or_else(|| env.get_sym(head))
                })?
            })?;
        let held;
        let bound = if imported_core {
            // A hook's map may hold the type in a container.
            held = bound.deref_container().into_descalarized();
            &held
        } else {
            bound
        };
        let ValueView::Package(storage) = bound.view() else {
            return None;
        };
        let text = storage.as_str();
        // A declaration binds its type-only key before its own header
        // resolves (`my class DateTime is DateTime`): until the type is
        // registered the spelling still names the outer one.
        (text.len() > name.len()
            && text.starts_with(name)
            && text.as_bytes()[name.len()] == 0
            && self.has_type_direct(text))
        .then_some(storage)
    }
}

impl Interpreter {
    /// Remember that an import bound `key` to `value`, a module's own type
    /// whose short name is a core type's (`class Failure is export`, a hook's
    /// `"int8" => int8`). A core name otherwise settles to the core type
    /// without a look at the scope.
    // Cost: O(1) for a key of any other name.
    pub(crate) fn note_imported_core_type_name(&mut self, key: &str, value: &crate::value::Value) {
        let core = crate::runtime::utils::is_known_type_constraint(key)
            || crate::builtin_types::catalog::builtin_type_info(key).is_some();
        if !core {
            return;
        }
        let bound = value.deref_container().into_descalarized();
        let ValueView::Package(storage) = bound.view() else {
            return;
        };
        if storage
            .as_str()
            .strip_prefix(key)
            .is_some_and(|rest| rest.starts_with('\u{0}'))
        {
            crate::runtime::cow_table_mut(&mut self.types.imported_core_type_names)
                .insert(Symbol::intern(key));
        }
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether an import bound the core type name `name` to another type.
    // Cost: O(1); one load when no import did.
    pub(crate) fn core_type_name_is_imported(&self, name: &str) -> bool {
        !self.imported_core_type_names.is_empty()
            && Symbol::lookup(name).is_some_and(|sym| self.imported_core_type_names.contains(&sym))
    }

    /// Note the type stored as `storage` when a lexical package declares it
    /// (`Shelf\0<id>::Iterable`); see `TypeState::lexical_package_members`.
    // Cost: O(1) amortized; a copy of the set when a thread clone shares it.
    pub(crate) fn note_lexical_package_member(&mut self, storage: Symbol) {
        let Some(package) = crate::qualified::package_parent(storage) else {
            return;
        };
        if !package.as_str().contains('\u{0}') {
            return;
        }
        let part = crate::qualified::unqualified_part(storage).as_str();
        let short = Symbol::intern(part.split_once('\u{0}').map_or(part, |(bare, _)| bare));
        if !self.lexical_package_members.contains(&short) {
            crate::runtime::cow_table_mut(&mut self.lexical_package_members).insert(short);
        }
    }

    /// Record that `qualified` (`M::G`) was declared inside its package's
    /// block, stored as `storage` (see `TypeState::package_block_types`).
    // Cost: O(1) expected; a copy of the table when a thread clone shares it.
    pub(crate) fn register_package_block_type(&mut self, qualified: Symbol, storage: Symbol) {
        if self.package_block_types.get(&qualified) == Some(&storage) {
            return;
        }
        crate::runtime::cow_table_mut(&mut self.package_block_types).insert(qualified, storage);
    }
}
