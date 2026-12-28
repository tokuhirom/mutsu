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
use crate::value::{Value, ValueView};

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
    /// (`tmp\0<id>::Foo`), or by the full name of a package nested in the
    /// running one (`$In::v` is `$Foo::In::v` in `module Foo`, #24694); `None`
    /// when the key is not qualified or its head is no such package.
    // Cost: O(s + d) amortized, s = segments of the key (memoized splits, one
    // env probe for the head), d = depth of the running package.
    pub(crate) fn lexical_package_key(&self, key: &str) -> Option<Symbol> {
        let key_sym = Symbol::intern(key);
        let var = crate::qualified::split_qualified_var(key_sym)?;
        let qualifier = Symbol::intern(var.pkg);
        let segments = crate::qualified::segments(qualifier);
        let (&head, rest) = segments.split_first()?;
        let storage = self
            .lexical_package_storage(head)
            .or_else(|| self.nested_package(head))?;
        if crate::qualified::is_full_name_near(var.pkg, storage) {
            return None;
        }
        let package = rest.iter().fold(storage, |pkg, &segment| {
            crate::qualified::qualified(pkg, segment)
        });
        let member = Symbol::intern(&format!("{}{}", var.sigil, var.bare));
        Some(crate::qualified::qualified_var(package, member))
    }

    /// The registered name of the type `name` (`O::I`) that the lexical
    /// package `O` of the running scope holds.
    // Cost: as `lexical_package_key`, plus one registry probe.
    pub(crate) fn lexical_member_type(&self, name: &str) -> Option<Symbol> {
        self.lexical_package_key(name)
            .filter(|key| self.has_type_direct(key.as_str()))
    }

    /// The store key (`P::q`) of the global package variable that `name`
    /// (`$GLOBAL::P::q`) means where `P` alone is a lexical package (#24689).
    /// `None` for any other name, whose head needs no telling apart.
    // Cost: O(1) for a name without `GLOBAL::`; else as `lexical_package_storage`.
    pub(crate) fn global_key_beside_lexical(&self, name: &str) -> Option<Symbol> {
        let sigil = usize::from(name.starts_with(['$', '@', '%', '&']));
        let (sigil, rest) = name.split_at(sigil);
        let global = rest.strip_prefix("GLOBAL::")?;
        let key = Symbol::intern(&[sigil, global].concat());
        let var = crate::qualified::split_qualified_var(key)?;
        let &head = crate::qualified::segments(Symbol::intern(var.pkg)).first()?;
        self.lexical_package_storage(head).map(|_| key)
    }

    /// The store key of the lexical `P`'s `q` for a name `P::q` that the store
    /// also holds as spelled, for a global `P` (#24689). `None` where `P` is
    /// no lexical package.
    // Cost: O(1) for an unqualified name and for a head no lexical package is
    // called; else as `lexical_package_storage`.
    pub(crate) fn lexical_key_over_global(&self, key: &str) -> Option<Symbol> {
        if !crate::qualified::is_qualified_str(key) {
            return None;
        }
        let var = crate::qualified::split_qualified_var(Symbol::intern(key))?;
        let &head = crate::qualified::segments(Symbol::intern(var.pkg)).first()?;
        if !crate::symbol::may_have_lexical_storage(head) {
            return None;
        }
        self.lexical_package_storage(head)?;
        self.lexical_package_key(key)
    }

    /// Whether the sigil-less `word` of the stash `OUR` or `GLOBAL` is only
    /// the bare name the store keeps an `our $word` under.
    // Cost: O(n), n = length of the names.
    pub(crate) fn names_our_scalar_only(&self, stash: &str, word: &str) -> bool {
        let package = match stash {
            "OUR" => self.current_package_sym(),
            "GLOBAL" => crate::symbol::wk::global_package(),
            _ => return false,
        };
        self.lexicals
            .is_our_scalar_key(&Self::qualify_stash_name(package.as_str(), word))
    }

    /// The constant `P::c` of the package `P`, the one of
    /// the lexical package `P` here, or the
    /// `GLOBAL::P::c` that its name hides: the store holds the global one
    /// under the plain spelling of both (#24689).
    // Cost: O(1) for an unqualified name; else as `lexical_package_key`.
    pub(crate) fn term_beside_lexical_package(&self, name: Symbol) -> Option<Value> {
        if !crate::qualified::is_qualified(name) {
            return None;
        }
        let own = self
            .global_key_beside_lexical(name.as_str())
            .or_else(|| self.lexical_package_key(name.as_str()));
        let table = self.lexicals.our_table();
        let term = match own {
            Some(own) => table.package_term(own).cloned().map(Value::into_deref),
            None => self.package_term(name),
        };
        if term.is_some() {
            return term;
        }
        // `$E::a = 4` left the enum value `E::a` as it was.
        if table.is_scalar_key(name)
            && let Some((package, key)) = crate::qualified::split_qualified(name)
            && let Some(value) = self
                .types
                .enum_variant_value(package.as_str(), key.as_str())
        {
            return Some(value);
        }
        let key = own?;
        (!table.is_scalar_key(key))
            .then(|| table.get(key.as_str()).cloned())
            .flatten()
            .map(Value::into_deref)
    }

    /// The name that the routine `name` (`X::f`) is registered under when `X`
    /// is a lexical class or package in the running scope, or in the module the
    /// running code was loaded with; `None` when that is `name` itself.
    // Cost: as `lexical_package_key`; when it finds none, plus one type lookup and one probe for
    // each package around the running one.
    pub(crate) fn lexical_routine_key(&self, name: &str) -> Option<Symbol> {
        self.lexical_package_key(name)
            .or_else(|| {
                let (pkg, short) =
                    crate::qualified::split_qualified(crate::qualified::known_symbol(name))?;
                // The code was written where `X` is the global one; the env may
                // show the lexical `X` of the scope that calls it.
                if self.written_package(pkg) == Some(pkg) {
                    return None;
                }
                // A class of a `unit module M` is stored under `M::X`.
                // `M::A::f` does not reach the `my class A` of `M` from outside.
                let storage = (!crate::qualified::is_qualified(pkg))
                    .then(|| self.resolve_lexical_type_key(pkg.as_str()))
                    .flatten()
                    .or_else(|| self.resolve_type_in_current_package(pkg.as_str()))
                    .filter(|storage| storage != pkg.as_str())?;
                if crate::qualified::is_full_name_near(pkg.as_str(), Symbol::intern(&storage)) {
                    return None;
                }
                Some(crate::qualified::qualified_text(&storage, short.as_str()))
            })
            .filter(|key| key.as_str() != name)
    }

    /// The full name of the variable a store to `name` means, when `name`
    /// starts with a lexical package, or with a package nested in the running
    /// one and the store holds the variable: `Foo::In::v` for `In::v` in
    /// `module Foo` (#24694). Stored as
    /// spelled, it would stay behind for another unit's `In`.
    // Cost: O(1) for an unqualified name, in `GLOBAL`, and for a name the store
    // holds as spelled; else as `lexical_package_key`.
    pub(crate) fn nested_package_var_key(&self, name: Symbol) -> Option<Symbol> {
        if !crate::qualified::is_qualified(name) {
            return None;
        }
        if let Some(own) = self.lexical_key_over_global(name.as_str()) {
            return Some(own).filter(|own| *own != name);
        }
        if crate::qualified::is_global_package(self.current_package_sym())
            || self.lexicals.our_table().contains_key(name.as_str())
        {
            return None;
        }
        self.lexical_package_key(name.as_str())
            .filter(|key| *key != name && self.lexicals.our_table().contains_key(key.as_str()))
    }

    /// The storage name (`tmp\0<id>`) of the lexical package `head` is bound
    /// to in the running scope, in the block of the running package or one
    /// around it, or at the top level of the running module, when it is one.
    // Cost: O(1) expected, one env probe; without a binding O(d), d = depth of
    // the running package; with one O(w), w = packages the chunk records.
    pub(crate) fn lexical_package_storage(&self, head: Symbol) -> Option<Symbol> {
        let found = self.visible_lexical_package(head)?;
        // What the env shows may be the package of the scope that calls the
        // running code; the code knows the one it means (#24689).
        match self.written_package(head) {
            Some(full) => (full != head).then_some(full),
            None => Some(found),
        }
    }

    /// The full name of the package the running code means by `head`, when the
    /// compiler recorded it (`CompiledCode::written_packages`).
    // Cost: O(w), w = packages the chunk records.
    pub(crate) fn written_package(&self, head: Symbol) -> Option<Symbol> {
        self.running_code()?
            .written_packages
            .iter()
            .find_map(|&(written, full)| (written == head).then_some(full))
    }

    /// The storage name of the lexical package the env, the running package or
    /// the running module binds `head` to.
    // Cost: as `lexical_package_storage`.
    fn visible_lexical_package(&self, head: Symbol) -> Option<Symbol> {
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
        self.nested_package(head)
    }

    /// The package `head` that the running package, or one around it, declares
    /// inside itself: `Foo::In` for `In` in `module Foo { module In { } }`.
    /// `module Foo::User { }` is not inside `Foo`: `Log` in it is not
    /// `Foo::Log`.
    // Cost: O(d), d = depth of the running package (three probes for each).
    fn nested_package(&self, head: Symbol) -> Option<Symbol> {
        self.enclosing_packages()
            .map(|pkg| crate::qualified::qualified(pkg, head))
            .find(|candidate| {
                candidate.with_str(|text| {
                    self.module.chain_declared_packages.contains(text)
                        || self.types.is_known_package(text)
                })
            })
    }

    /// The current package and its enclosing bodies. A compound name
    /// alone does not put its prefixes in scope (#24689).
    // Cost: O(d) registry probes at depth d, plus an ancestor walk at a gap.
    pub(crate) fn enclosing_packages(&self) -> impl Iterator<Item = Symbol> + '_ {
        // The package that the last one of the walk is declared in, when its
        // name says another.
        let mut declared_in: Option<Symbol> = None;
        crate::qualified::package_ancestors(self.current_package_sym())
            .filter(move |pkg| {
                if declared_in.is_some_and(|outer| {
                    !crate::qualified::package_ancestors(outer).any(|p| p == *pkg)
                }) {
                    return false;
                }
                declared_in = self
                    .types
                    .registry()
                    .class_decl_packages
                    .get(pkg.as_str())
                    .copied()
                    .or(declared_in);
                true
            })
            .filter(|pkg| !crate::qualified::is_global_package(*pkg))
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
        // An import of a type spelled like a core one is the exception: it is
        // what the importing scope reads (#24712).
        let imported_core = self.types.imported_core_type_names.contains(&head)
            || self.types.own_native_type_names.contains(&head);
        if !(imported_core || crate::symbol::may_have_lexical_storage(head))
            || crate::qualified::is_qualified(head)
        {
            return None;
        }
        let name = head.as_str();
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
        (is_own_type_spelled(text, name, imported_core) && self.has_type_direct(text))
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
        if is_own_type_spelled(storage.as_str(), key, true) {
            crate::runtime::cow_table_mut(&mut self.types.imported_core_type_names)
                .insert(Symbol::intern(key));
        }
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether the type text `constraint` is a core type's name that means
    /// another type: one an import bound to a type of its own, or one spelled
    /// `int8:_`, which the compiler writes for the program's own `int8`.
    // Cost: O(1), at most two set probes; two loads when no type took over a
    // core name.
    pub(crate) fn core_type_name_is_imported(&self, constraint: &str) -> bool {
        if self.imported_core_type_names.is_empty() && self.own_native_type_names.is_empty() {
            return false;
        }
        let (name, smiley) = crate::runtime::types::strip_type_smiley(constraint);
        Symbol::lookup(name).is_some_and(|sym| {
            self.imported_core_type_names.contains(&sym)
                || (smiley == Some(":_") && self.own_native_type_names.contains(&sym))
        })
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

impl crate::runtime::type_state::TypeState {
    /// Record the package `declared_in` whose block declares `qualified`, a
    /// class or package stored as `storage`, when its compound name puts it
    /// under another one.
    // Cost: O(|storage|) for such a name; else one map probe.
    pub(crate) fn note_declaring_package(
        &mut self,
        storage: &str,
        qualified: Symbol,
        declared_in: Symbol,
    ) {
        // A `unit module` is entered before it is registered.
        let declared_in = if declared_in == qualified {
            crate::symbol::wk::global_package()
        } else {
            declared_in
        };
        if crate::qualified::package_parent(qualified).is_some_and(|parent| parent != declared_in) {
            self.registry_mut()
                .class_decl_packages
                .insert(storage.to_string(), declared_in);
        } else if self.registry().class_decl_packages.contains_key(storage) {
            self.registry_mut().class_decl_packages.remove(storage);
        }
    }
}

/// Whether the registered type `storage` is a declaration of the short name
/// `name` other than the core type: `int8\0<id>` or, with `packaged`, a
/// module's own (`NW::int8`).
// Cost: O(n), n = length of `storage`.
fn is_own_type_spelled(storage: &str, name: &str, packaged: bool) -> bool {
    let (path, lexical) = match storage.split_once('\u{0}') {
        Some((path, _)) => (path, true),
        None => (storage, false),
    };
    if path == name {
        return lexical;
    }
    packaged && crate::qualified::ends_with_segments(path, name)
}
