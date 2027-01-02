//! `::(...)` indirect name resolution (`resolve_indirect_type_name`).
use super::*;
use crate::value::ValueView;
use crate::value::types::is_stash_class_name;

impl Interpreter {
    /// The symbol `rest` names in the setting, for a `CORE::rest` lookup: a
    /// core type, `Nil`, `IterationEnd`, or a core routine (`&say`). `None`
    /// for a name the setting does not hold, such as a program's own class.
    // Cost: O(1) expected: a few name-table probes and one type resolution.
    pub(crate) fn core_setting_symbol(&self, rest: &str) -> Option<Value> {
        if let Some(bare) = rest.strip_prefix('&') {
            if !crate::builtin_functions::is_builtin_function(bare) {
                return None;
            }
            let routine =
                self.resolve_code_var(crate::qualified::qualified_text("CORE", bare).as_str());
            return (!routine.is_nil()).then_some(routine);
        }
        // The setting's own object, never a program binding that shadows the
        // name (`constant Int = 5` leaves `CORE::Int` the type).
        match rest {
            "Nil" => return Some(Value::NIL),
            "IterationEnd" => return Some(Value::iteration_end()),
            // The setting's alias of `Match`.
            "Cursor" => return Some(Value::package(crate::sym!("Match"))),
            _ => {}
        }
        if let Some(term) = Self::core_numeric_term(rest).or_else(|| Self::builtin_enum_variant_value(rest)) {
            return Some(term);
        }
        (rest == "IO"
            || Self::is_builtin_type(rest)
            || crate::known_types::is_known_type_constraint(rest)
            || crate::rakuast::is_registered_type_object(rest))
        .then(|| Value::package(Symbol::intern(rest)))
    }

    /// The names `CORE::` lists besides its routines: the unqualified core
    /// types, the core enums' variants, the truth values and the constants.
    // Cost: O(n), n = those names (about 500).
    pub(super) fn core_term_and_type_names() -> impl Iterator<Item = &'static str> {
        let variants = crate::builtin_enum_consts::ENUMS
            .iter()
            .flat_map(|e| e.variants.iter().map(|variant| variant.0));
        ["IO", "True", "False", "Inf", "NaN", "e", "pi", "tau", "\u{1D452}", "\u{03C0}", "\u{03C4}"]
            .into_iter()
            .chain(variants)
            .chain(crate::builtin_types::catalog::all_builtin_type_names().filter(|name| !name.contains([':', '['])))
    }

    /// The setting's truth values and numeric constants, by name.
    // Cost: O(1).
    pub(super) fn core_numeric_term(name: &str) -> Option<Value> {
        Some(match name {
            "e" | "\u{1D452}" => Value::num(std::f64::consts::E),
            "pi" | "\u{03C0}" => Value::num(std::f64::consts::PI),
            "tau" | "\u{03C4}" => Value::num(std::f64::consts::TAU),
            "True" => Value::truth(true),
            "False" => Value::truth(false),
            "Inf" => Value::num(f64::INFINITY),
            "NaN" => Value::num(f64::NAN),
            "i" => Value::complex(0.0, 1.0),
            _ => return None,
        })
    }

    /// The symbol `EXPORT::<path>` names in a unit without a package of its
    /// own: a tag's package (`DEFAULT`) or a member of it (`DEFAULT::&f`).
    /// `GLOBAL` does not list `EXPORT`, so the path is walked from here.
    // Cost: O(s), s = symbols of the export package and of the tag.
    fn program_export_symbol(&self, path: &str) -> Option<Value> {
        let (tag, member) = match crate::qualified::split_first(Symbol::intern(path)) {
            Some((tag, member)) => (tag, Some(member)),
            None => (path, None),
        };
        let exports = self.package_stash_value_ref_for_type("GLOBAL::EXPORT");
        let tag_package = Self::stash_lookup_symbol(&exports, tag)?;
        let Some(member) = member else {
            return Some(tag_package);
        };
        let ValueView::Package(tag_name) = tag_package.view() else {
            return None;
        };
        let symbols = self.package_stash_value_ref_for_type(tag_name.as_str());
        Self::stash_lookup_symbol(&symbols, member)
    }

    /// Whether the env entry `value` of the symbolic name `name` is what the
    /// name means. A type is bound under its bare name, but so is a `$x`, which
    /// `::("x")` does not name (#24904): only a type object or an enum key that
    /// is called `name` counts, and the type a `::T` was bound to. A sigiled or
    /// qualified name has an entry of its own.
    // Cost: O(n), n = length of the type's name.
    fn env_entry_is_named_type(&self, name: &str, value: &Value) -> bool {
        if name.starts_with(['$', '@', '%', '&']) || crate::qualified::is_qualified_str(name) {
            return true;
        }
        match value.view() {
            ValueView::Mixin(inner, _) => self.env_entry_is_named_type(name, inner),
            ValueView::Package(_)
            | ValueView::ParametricRole { .. }
            | ValueView::CustomType(_) => {
                let shown = crate::value::what_type_name(value);
                let last = crate::qualified::unqualified_part(Symbol::intern(&shown));
                last.as_str() == name || shown == name || self.has_type_capture_binding(name)
            }
            ValueView::Enum { key, .. } => key.as_str() == name,
            _ => false,
        }
    }

    pub(crate) fn resolve_indirect_type_name(&self, name: &str) -> Value {
        if name.is_empty() {
            return Self::no_such_symbol_failure(name);
        }
        if let Some(own) = self.package_type_behind_lexical(name) {
            return Value::package(own);
        }
        if let Some(term) = self.term_beside_lexical_package(Symbol::intern(name)) {
            return term;
        }
        // `GLOBAL::P::x` is the `P::x` of the file, whatever the running
        // package is.
        if let Some(global) = name.strip_prefix("GLOBAL::")
            && !global.is_empty()
            && !global.starts_with(['$', '@', '%', '&'])
            && self.global_key_beside_lexical(name).is_none()
        {
            // The setting's symbols are no symbols of `GLOBAL`.
            return if self.core_setting_symbol(global).is_some() {
                Self::no_such_symbol_failure(name)
            } else {
                self.resolve_indirect_type_name(global)
            };
        }
        // The first component of an indirect name can be a sigilless
        // lexical bound to a package, just as it can for a bare qualified name.
        let alias = self.resolve_constant_package_alias_prefix(name);
        let name = alias.as_deref().unwrap_or(name);
        // A leading `EXPORT` is the running unit's own export package, a
        // lexical of the unit (rakudo: `MY::<EXPORT>`), which mutsu keeps
        // under the unit's package: `::('EXPORT::DEFAULT::&mine')` in a
        // program is `GLOBAL::EXPORT::DEFAULT::&mine` (#13808).
        if name == "EXPORT" && !self.has_type(name) {
            return Value::package(crate::sym!("EXPORT"));
        }
        if let Some(rest) = name.strip_prefix("EXPORT::") {
            if crate::qualified::is_global_package(self.current_package_sym()) {
                return self
                    .program_export_symbol(rest)
                    .unwrap_or_else(|| Self::no_such_symbol_failure(name));
            }
            let own = format!("{}::EXPORT::{rest}", self.current_package());
            return self.resolve_indirect_type_name(&own);
        }
        if let Some(key) = self.pseudo_package_enum_key(name) {
            return key;
        }
        if let Some(key) = name.strip_prefix("MY::")
            && let Some(key) = self.enum_bare_value(key)
        {
            return key;
        }
        // `M::('x')` is no more the package's `our $x` than `M::x` is.
        if crate::qualified::is_qualified_str(name)
            && self.lexicals.is_our_scalar_key(name)
            && !self.has_type(name)
        {
            return crate::qualified::split_qualified(crate::qualified::known_symbol(name))
                .and_then(|(package, key)| self.package_enum_key(package.as_str(), key.as_str()))
                .unwrap_or_else(|| Self::no_such_symbol_failure(name));
        }
        // `::('@OUR::a')` is `@OUR::a`, a container of the running package.
        if name.starts_with(['@', '%'])
            && let Some(key) = self.our_pseudo_var_key(name)
        {
            return self
                .get_our_var(&key)
                .unwrap_or_else(|| Self::no_such_symbol_failure(name));
        }
        // A leading `OUR` is the running package (`::('OUR')::A` is `A` at file
        // scope, `P::A` inside `package P`), as `$OUR::A::x` already is.
        if let Some(rest) = name.strip_prefix("OUR::")
            && !rest.is_empty()
        {
            if crate::qualified::is_global_package(self.current_package_sym())
                && let Some(term) = self.repeated_file_scope_term(rest)
            {
                return term;
            }
            let own = Self::qualify_stash_name(&self.current_package(), rest);
            return self.resolve_indirect_type_name(&own);
        }
        // A leading `CORE` names the setting: `::('CORE::Int')` is the core
        // `Int`, `::('CORE::&say')` the core routine, as the barewords
        // `CORE::Int` / `&CORE::say` are. A name the setting does not hold
        // is no symbol (#21336).
        if let Some(rest) = name.strip_prefix("CORE::")
            && !rest.is_empty()
        {
            return self
                .core_setting_symbol(rest)
                .unwrap_or_else(|| Self::no_such_symbol_failure(name));
        }
        // The core `IterationEnd` sentinel term (as the bareword resolves it
        // in `vm_var_get_ops`), so `::('IterationEnd') =:= IterationEnd`.
        if name == "IterationEnd" {
            return Value::iteration_end();
        }
        // `Nil` is its own type object, the value the bareword `Nil` is: the
        // `Package("Nil")` a type lookup would give is not `Nil` to an
        // assignment, which resets a scalar for `Nil` (`my $x = ::('Nil')` is
        // `Any`, #21198).
        if name == "Nil" {
            return Value::NIL;
        }
        // A core RakuAST type object or namespace (`::('RakuAST::IntLiteral')`).
        if crate::rakuast::is_registered_type_object(name) {
            return Value::package(Symbol::intern(name));
        }
        // Symbols loaded via `$*REPO.need(...)` stay invisible to `::('Name')`
        // until they are merged into GLOBAL with `merge-symbols`.
        if self.module.world.cur_repo.read().pending_global_symbols.contains(name) {
            return Self::no_such_symbol_failure(name);
        }
        // A module's own bare declaration is visible only where that module
        // is merged (ADR-11136).
        if self.module_name_hidden_here(name) {
            return Self::no_such_symbol_failure(name);
        }
        // A package-qualified name (`::('M::Foo')`, `::('&M::f')`) passes the
        // gate a `M::Foo` bareword does (#7797): it is visible only where a
        // `use` of its package is live, so a block-scoped `use M` grants it in
        // that block alone, not after it or in a callee written outside it
        // (#13801).
        let base = name.trim_start_matches(['&', '$', '@', '%']);
        if !self.types.is_my_scoped_type_name(base) && !self.qualified_name_visible_here(base) {
            return Self::no_such_symbol_failure(name);
        }
        // A `$X` beside the type has taken the plain key over: the type is
        // under its own (`my $X; { my class X { }; ::("X") }`).
        if !matches!(
            self.env().get(name).map(Value::view),
            None | Some(ValueView::Package(_))
        ) && let Some(ty) = self.lexical_type_binding_sym(Symbol::intern(name))
        {
            return ty;
        }
        // A lexical type remains registered for escaped values, but its
        // source-facing qualified name is not a package symbol visible from an
        // unrelated compunit (#8120). Check this before the generic compound
        // type/package fallback below, which otherwise manufactures a Package
        // value for any known-looking qualified name.
        if self.types.is_my_scoped_type_name(name) && !self.my_scoped_type_visible_here(name) {
            return Self::no_such_symbol_failure(name);
        }
        // Pseudo-package names like MY, CORE, OUTER, CALLER, etc. should
        // resolve to Package values so that .WHO can produce the stash.
        if Self::is_pseudo_package_name(name) {
            return Value::package(Symbol::intern(name));
        }
        if let Some(code_name) = name.strip_prefix('&') {
            let val = self.resolve_code_var(code_name);
            // When the code variable is not found via ::('&name'), return a
            // Failure (like Raku's X::NoSuchSymbol) so that attempting to use
            // the result throws an exception.
            if val.is_nil() {
                return Self::no_such_symbol_failure(name);
            }
            return val;
        }
        // Scalars are stored without the `$` sigil in the env; strip it for lookup.
        // Read through the same chokepoint a `$x` read uses, so a routine's
        // captured mainline lexical (ADR-0024's unit bucket) answers ahead of a
        // same-named binding of whatever block called it (#13604).
        if let Some(bare) = name.strip_prefix('$')
            && let Some(value) = self.get_env_with_main_alias(bare)
            && !value.is_nil()
        {
            return value;
        }
        // So is an array or a hash, which the name means itself, not as an item.
        if name.starts_with(['@', '%'])
            && !crate::qualified::is_qualified_str(name)
            && let Some(value) = self.get_env_with_main_alias(name)
            && !value.is_nil()
        {
            return value.into_deref();
        }
        // `::('s')` names the TERM `s`, not the scalar `$s`. An enum key is stored
        // in its own key namespace (#7914), so probe it before the plain `env` key
        // — which, being sigil-less, belongs to `$s`.
        if let Some(value) = self.enum_bare_value(name)
            && !value.is_nil()
        {
            return value.clone();
        }
        // Hook imports live in the importing lexical scope, which may be
        // separate from the current frame's term and scalar env slots.
        if !name.starts_with(['$', '@', '%', '&'])
            && let Some(value) = self.lexical_import_hook_term(
                &self.active_lexical_import_chain(),
                Symbol::intern(name),
            )
            && !value.is_nil()
        {
            return value;
        }
        // Likewise a sigil-less constant, in the term namespace (#9962).
        if let Some(value) = self.term_value(name)
            && !value.is_nil()
        {
            return value.clone();
        }
        if let Some(value) = self.env.get(name)
            && !value.is_nil()
            && self.env_entry_is_named_type(name, value)
            // Skip `my`-scoped package items for indirect type lookup (::())
            // since they should not be visible outside their declaring scope.
            && (!self.types.is_my_scoped_package_item(name)
                && (!self.types.is_my_scoped_type_name(name) || self.my_scoped_type_visible_here(name)))
        {
            // A positional or associative variable a routine's capture shares
            // is held in a cell (`box_static_view_local`); the name means the
            // variable itself, as `@a` read directly does, not an item of it.
            if name.starts_with(['@', '%']) {
                return value.deref_container();
            }
            return value.clone();
        }
        // A module's top-level enum value under a package-qualified name lives
        // off the frame env (ADR-0084 §2 group 2).
        if let Some(value) = self.toplevel_package_symbol(name) {
            return value;
        }
        // Fallback: check persistent `our`-scoped variables (constants, `our` decls)
        // which may have been removed from the lexical env by block-scope restoration.
        if let Some(bare) = name.strip_prefix('$')
            && let Some(value) = self.lexicals.our_table().get(bare).cloned()
            && !value.is_nil()
        {
            return value.clone();
        }
        if !name.starts_with(['$', '@', '%', '&'])
            && let Some(value) = self
                .lexicals.our_table()
                .get(&crate::runtime::term_names::term_key(name))
                .cloned()
            && !value.is_nil()
        {
            return value.clone();
        }
        if !self.lexicals.is_our_scalar_key(name)
            && let Some(value) = self.lexicals.our_table().get(name).cloned()
            && !value.is_nil()
        {
            return value.clone();
        }
        // Core terms that are not constants in the env: `::('True')`.
        if let Some(term) =
            Self::core_numeric_term(name).or_else(|| Self::builtin_enum_variant_value(name))
        {
            return term;
        }
        if !self.types.method_class_stack.is_empty() && self.module.world.loaded_modules.read().contains(name) {
            return Value::package(Symbol::intern(name));
        }

        // Check if the name is already a known registered type before
        // splitting on "::". A registered class/role/enum lives in the
        // REGISTRY for the whole process, regardless of which call frame
        // declared it (#8683): `RegisterClass`/`RegisterRole`/
        // `register_enum_decl` only install a BAREWORD binding into the
        // currently executing lexical env tier, which is exactly what a sub
        // call frame discards on return -- even when the declaration was not
        // `my`-scoped and so should remain a visible package member
        // (`sub make-it { class Foo {...} }; make-it(); ::('Foo')` must find
        // `Foo` after `make-it()` returns). A `my`-scoped declaration is not
        // wrongly picked up here: a namespaced one is excluded by the
        // `is_my_scoped_type_name` guard above, and a bare one registers
        // under a call-frame-mangled storage key, so `has_class`/`is_role`
        // miss it by its unmangled source-facing name. `is_known_compound_type`
        // stays gated on "::" since it only ever recognizes compound names
        // (e.g. "IO::Path"). A type loaded by a nested `require` is excluded
        // too: `require` installs into the CURRENT LEXICAL SCOPE rather than
        // the enclosing package, so it must rely purely on the ordinary
        // frame-scoped `env` check above for its (correctly frame-lifetime-
        // bound) visibility -- see `require_loaded_type_names`'s doc comment
        // and `roast/S11-modules/require.t`'s `GlobalOuter.load` case.
        let name_sym = Symbol::intern(name);
        let name_is_qualified = crate::qualified::is_qualified(name_sym);
        if !self.module.is_require_loaded_type_name(name)
            && ((name_is_qualified
                && (crate::known_compound_types::is_known_compound_type(name)
                    // Every core metamodel class and role is reachable as
                    // `Metamodel::X`, by an indirect name too
                    // (`::("Metamodel::CoercionHOW")`, Getopt::Long), as a
                    // literal `Metamodel::X` already is. rakudo does not
                    // answer the `Metamodel::X` spelling here.
                    || crate::qualified::split_qualified(name_sym).is_some_and(|(head, tail)| {
                        head.as_str() == "Metamodel"
                            && crate::value::is_core_metamodel_name(tail.as_str())
                    })))
                || self.types.has_class(name)
                || self.types.is_role(name)
                || (self.types.registry().enum_types.contains_key(name)
                    && !self.types.is_my_scoped_package_item(name))
                // An `our` subset is a package symbol like a class (ADR-17216:
                // one declared by `EVAL` on another thread, or in a routine
                // that has returned, is still found). A `my subset` also files
                // its bare name, but always next to its declaration-site key
                // (`Name\0<id>`, ADR-0047), which rules it out here.
                || self.types.is_package_scoped_subset(name)
                // A qualified `package`/`module` a module's mainline declared
                // is not bound in the frame env (ADR-0084 §7.6); its kind
                // record is the persistent one.
                || self.types.is_qualified_package_decl(name)
                || self.types.is_bare_package_decl(name))
        {
            return Value::package(Symbol::intern(name));
        }
        // A type the running package (or an enclosing one) declares, by its
        // short name: a module routine's `::('Bar')` for its own `class Bar`
        // (rakudo finds it in the unit's lexpad and in `OUR::`).
        if !name_is_qualified
            && !name.starts_with(['$', '@', '%'])
            && let Some(own) = self.resolve_type_in_current_package(name)
        {
            return Value::package(Symbol::intern(&own));
        }
        // Inside a method, the class body that holds it is the lexical scope
        // a nested type's short name was installed in: `::('P')` in a method
        // of `class G` finds `G::P` wherever the method was called from
        // (Build::Graph's `::(%value<type>.tclc)`, #21865).
        if !name_is_qualified
            && !name.starts_with(['$', '@', '%', '&'])
            && let Some(own) = self.types.type_in_method_class_scope(name_sym)
        {
            return Value::package(own);
        }

        // `M::Nested::In` through a package a stash binding placed under `M`.
        if name_is_qualified && let Some(found) = self.stash_bound_member(name) {
            return found;
        }

        let mut parts = crate::qualified::segments(name_sym)
            .iter()
            .map(|part| part.as_str())
            .filter(|part| !part.is_empty());
        let Some(first) = parts.next() else {
            return Self::no_such_symbol_failure(name);
        };

        let mut current = if let Some(value) = self.env.get(first)
            && !value.is_nil()
            && self.env_entry_is_named_type(first, value)
        {
            value.clone()
        } else if crate::runtime::utils::is_known_type_constraint(first)
            // A package no declaration created but a qualified store
            // autovivified (`$Foo::x = 1`, `$::('OUR')::A::x := 1`) is a
            // package symbol too: `::('Foo')` is that package, as in rakudo.
            || (!name_is_qualified
                && !first.starts_with(['$', '@', '%', '&'])
                && self.has_autovivified_package_vars(first))
            || (name_is_qualified
                && (self.has_package_members(first)
                    || self.types.has_class(first)
                    || self.types.is_role(first)
                    // `E::key` of an enum whose frame binding is gone (declared
                    // in a returned routine, or on another thread): the enum's
                    // stash lists its keys.
                    || (self.types.registry().enum_types.contains_key(first)
                        && !self.types.is_my_scoped_package_item(first))))
        {
            Value::package(Symbol::intern(first))
        } else {
            return Self::no_such_symbol_failure(name);
        };

        for part in parts {
            current = match current.view() {
                ValueView::Package(package) => {
                    // A sigil-less segment names a type or term, never a
                    // deferred `&routine` entry (ADR-21203).
                    let stash = if part.starts_with('&') {
                        self.package_stash_value_ref(package.as_str())
                    } else {
                        self.package_stash_value_ref_for_type(package.as_str())
                    };
                    if let Some(value) = Self::stash_lookup_symbol(&stash, part) {
                        value
                    } else {
                        return Self::no_such_symbol_failure(name);
                    }
                }
                ValueView::Instance { class_name, .. }
                    if is_stash_class_name(class_name.as_str()) =>
                {
                    if let Some(value) = Self::stash_lookup_symbol(&current, part) {
                        value
                    } else {
                        return Self::no_such_symbol_failure(name);
                    }
                }
                _ => return Self::no_such_symbol_failure(name),
            };
        }

        current
    }

    /// [`Self::resolve_indirect_type_name`] for a source `::($name)`: a
    /// `my class` of the running code, looked up before its declaration
    /// statement is reached in this entry, answers the type a shell or an
    /// earlier entry already registered, since a lexical type is bound for its
    /// whole scope at compile time (#22010). Internal type-name resolution
    /// (`resolve_declared_type_name`) keeps the plain lookup.
    // Cost: as `resolve_indirect_type_name`, plus O(c) on a miss, c = the
    // class declarations of the running code.
    pub(crate) fn resolve_source_indirect_type_name(&self, name: &str) -> Value {
        let found = self.resolve_indirect_type_name(name);
        let missed = matches!(
            found.view(),
            ValueView::Instance { class_name, .. }
                if crate::value::failure_class::is_failure_class(class_name)
        );
        if missed
            && !name.starts_with(['$', '@', '%', '&'])
            && !crate::qualified::is_qualified_str(name)
            && let Some(storage) = self.running_code_lexical_type(Symbol::intern(name))
        {
            return Value::package(Symbol::intern(&storage));
        }
        found
    }

    /// The storage name (`Name\0<decl-id>`, ADR-0047) of a lexical class
    /// the running code declares under `name`, when that class is registered.
    // Cost: O(c), c = the class declarations of the running code.
    fn running_code_lexical_type(&self, name: Symbol) -> Option<String> {
        let code = self.running_code()?;
        code.class_decl_plans
            .iter()
            .filter(|plan| {
                plan.is_lexical
                    && !plan.in_nested_scope
                    && !plan.is_stub
                    && plan.decl_id != 0
                    && plan.name == name
            })
            .map(|plan| format!("{}\u{0}{}", plan.name.as_str(), plan.decl_id))
            .find(|storage| self.types.has_class(storage))
    }
}

impl crate::runtime::type_state::TypeState {
    /// The type `<C>::name` (or one enclosing package of the running method's
    /// class `C` qualifies) that is a declared class, role, enum or subset:
    /// the nested type a method's class body names by its short `name`.
    // Cost: O(d), d = package nesting depth of the method's class.
    fn type_in_method_class_scope(&self, name: Symbol) -> Option<Symbol> {
        let class = self.method_class_stack_top_sym()?;
        crate::qualified::package_ancestors(class)
            .map(|pkg| crate::qualified::qualified(pkg, name))
            .find(|candidate| {
                let candidate = candidate.as_str();
                !self.is_my_scoped_type_name(candidate)
                    && (self.has_class(candidate)
                        || self.is_role(candidate)
                        || self.registry().enum_types.contains_key(candidate)
                        || self.is_package_scoped_subset(candidate))
            })
    }
}
