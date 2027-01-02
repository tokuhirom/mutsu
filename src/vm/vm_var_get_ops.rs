use super::*;
use crate::meta_ns::MetaNs;
use crate::runtime::deferred_body_imports::NameOrigin;

/// The `Package(Any)` a declaration seeds into `env` before its binding is
/// made. A package-qualified term key (`\Graph::Indexed`) is only ever declared
/// by a block-scoped `use` whose `sub EXPORT` hook returns that key; the hook
/// value goes to the importing block's lexical set (ADR-8751), so the seed is
/// all `env` holds, and a routine of another compunit that inherits the
/// caller's frame must not read it as the term's value.
// Cost: O(1).
fn is_decl_seed(v: &Value) -> bool {
    matches!(v.view(), ValueView::Package(p) if p == crate::symbol::wk::any())
}

/// The error of a bare word that only spells a `$`-scalar of its scope: `$bar`
/// is not the term `bar` (#11898).
// Cost: O(l), l = length of the name.
fn bare_name_of_a_scalar(name: &str, line: i64) -> RuntimeError {
    crate::runtime::undeclared_routines::undeclared_routine_error(name, line, Vec::new())
}

impl Interpreter {
    /// The name of the type object a bareword that `has_type`/`is_builtin_type`
    /// already accepted must resolve to.
    ///
    /// A short name is only its own type object when something is registered
    /// under exactly that name (or it is a builtin). Otherwise the name is a
    /// REFERENCE that has to be resolved: through the declaring module's import
    /// aliases (`package_type_alias`), and — the case this exists for — through
    /// the running package's chain, because a type declared inside a package
    /// (`module M { class C {…} }`, and anything an `EVAL` compiles while a
    /// module's sub is on the stack) is registered ONLY as `M::C`. `has_type`
    /// accepts the short `C` there, so without this the bareword bound a bare,
    /// never-registered `C` type object with no methods and `C.new` died with
    /// "Unknown method ... new on C".
    pub(super) fn type_object_name_for_bareword(&self, name: &str) -> String {
        self.resolve_bareword_type_name(name)
            .unwrap_or_else(|| self.resolve_core_type_alias(name).to_string())
    }

    /// [`Self::type_object_name_for_bareword`] as a probe: `Some(qualified)`
    /// when the bareword really does name a type, `None` when nothing accounts
    /// for it. Deliberately never consults `env[name]` for the name itself —
    /// that key is shared with a same-named `$`-sigiled lexical, and the whole
    /// point of the callers is to decide whether such a lexical's value is
    /// shadowing a type.
    pub(crate) fn resolve_bareword_type_name(&self, name: &str) -> Option<String> {
        if crate::qualified::is_qualified(Symbol::intern(name))
            && !name.starts_with("GLOBAL::")
            && let Some(relative) = self.resolve_type_in_current_package(name)
        {
            return Some(relative);
        }
        if self.has_type_direct(name) || Self::is_builtin_type(name) {
            return Some(self.resolve_core_type_alias(name).to_string());
        }
        self.package_type_alias(name)
            .or_else(|| self.resolve_type_in_current_package(name))
            .or_else(
                || match self.module.package_symbol_alias(name).map(Value::view) {
                    Some(ValueView::Package(target)) if self.has_type_direct(target.as_str()) => {
                        Some(target.resolve())
                    }
                    _ => None,
                },
            )
    }

    /// Whether `name` is only the last segment of the compound name `package`
    /// was declared by (`localtime` of `class Time::localtime {}`).
    // Cost: O(n), n = length of the names.
    fn is_leaf_of_compound_name(&self, package: Symbol, name: &str) -> bool {
        crate::qualified::unqualified_part(package).as_str() == name
            && self
                .types
                .registry()
                .compound_declared_types
                .contains_key(package.as_str())
    }

    /// The value an `EXPORT` hook installed under the CORE term keyword `name`,
    /// if one did — the run-time half of `OpCode::GetShadowableTerm` (#9047).
    ///
    /// Gated on [`ModuleState::export_term_override_names`](crate::runtime::module_state::ModuleState::export_term_override_names) rather than probing
    /// `env` directly: a sigilless env key is shared with the sigil-stripped
    /// spelling of a same-named `our $True`, and only a key an EXPORT hook
    /// actually installed may shadow the keyword.
    ///
    /// That set is process-wide while the shadowing itself is lexical, so this
    /// is an approximation in the same direction (and for the same reason) as
    /// `export_amp_override_names`: what keeps it honest is the parser, which
    /// emits the opcode only for a compunit that imported through such a hook
    /// itself. A compunit that did not still folds the keyword to a constant
    /// and never reaches here.
    pub(super) fn export_installed_term(&self, name: &str) -> Option<Value> {
        if self.module.export_term_override_names.is_empty() {
            return None;
        }
        if !self
            .module
            .export_term_override_names
            .contains(&Symbol::intern(name))
        {
            return None;
        }
        // The importing scope's env first; a module routine whose own compunit
        // imported the term through a re-run hook finds it in that module's
        // scope once its load's env is gone (`module_export_terms`, #9389).
        // Read the term-namespace copy, never the plain key: that is shared
        // with a same-named `$scalar` of the reading scope or its callers.
        self.env()
            .get_sym(crate::runtime::term_names::term_key_sym(Symbol::intern(
                name,
            )))
            .cloned()
            .or_else(|| self.module_scope_lexical(name))
    }

    /// Resolve a bareword term and push it.
    ///
    /// Split out of the opcode arm so a caller holding the name in something
    /// other than a `CompiledCode` constant pool can use it — TRIR's
    /// `LoadBareWord` (ADR-0110), whose chunk has a pool of its own.
    /// The enclosing package's own enum member `name` (`C::array` for a bare
    /// `array` inside class `C`), from the env or, for a type declared at a
    /// compilation unit's top level, the top-level package-symbol table
    /// `bind_package_symbol` records it in.
    // Cost: O(|name|) for the qualified key plus the two probes.
    pub(crate) fn own_package_enum_member(&self, name: &str) -> Option<Value> {
        // A method runs with the caller's current package; the class it was
        // declared in is the routine's lexical package.
        let package = self.private_calling_package()?;
        let package = Symbol::intern(&package);
        if crate::qualified::is_global_package(package) {
            return None;
        }
        let qualified = crate::qualified::qualified(package, Symbol::intern(name));
        self.env()
            .get(qualified.as_str())
            .cloned()
            .or_else(|| self.toplevel_package_symbol(qualified.as_str()))
            .filter(|value| matches!(value.view(), ValueView::Enum { .. }))
            .filter(|_| {
                !self.regex_code_binds(crate::term_names::term_key_sym(Symbol::intern(name)))
            })
    }

    /// A sigilless binding owned by the active env tier, as opposed to a
    /// same-named value inherited from the code that called this routine.
    // Cost: O(1) expected (one binding lookup, two metadata probes).
    fn active_sigilless_bareword(&self, name: Symbol) -> Option<Value> {
        let value = self.env().overlay_get_sym(name)?;
        let readonly = self
            .env()
            .overlay_get_sym(crate::runtime::runtime_var_meta::sigilless_readonly_key_for_sym(name))
            .is_some();
        let alias = self
            .env()
            .overlay_get_sym(crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(name))
            .is_some();
        (readonly || alias).then(|| value.clone())
    }

    /// Push the value of the bareword `name_sym`, told whether the name also spells a
    /// `$`-scalar of the reading scope (`over_scalar`, from
    /// [`OpCode::GetBareWordOverScalar`]): the `env[name]` entry is then that
    /// scalar and is no term, and a name nothing else claims is undeclared.
    /// `foreign_unit` says the reading code is a loaded module's own
    /// ([`crate::runtime::module_state::ModuleState::code_is_loaded_module_code`]): the program's type-only keys
    /// are no declaration of its frame.
    // Cost: as `push_bare_word_value_in`.
    /// `real`, a qualified name under a lexical package's storage name
    /// (`Pk\0<id>::E`, #17477): the type, package or enum value it names.
    // Cost: O(1) expected, a few registry and env probes; O(v) when the
    // registry builds an enum member, v = the enum's members.
    pub(super) fn lexical_package_member(&self, real: &str) -> Option<Value> {
        let base = crate::runtime::types::strip_type_smiley(real).0;
        if self.has_type(base) || self.types.is_known_package(base) {
            return Some(Value::package(Symbol::intern(real)));
        }
        let (enum_name, variant) = crate::qualified::split_qualified(Symbol::intern(real))?;
        if self
            .types
            .has_enum_variant(enum_name.as_str(), variant.as_str())
        {
            // Once the package's scope is gone neither store holds the
            // member: build it from the registry (#17720).
            return self
                .env()
                .get(real)
                .cloned()
                .or_else(|| self.get_our_var(real))
                .or_else(|| {
                    self.types
                        .enum_variant_value(enum_name.as_str(), variant.as_str())
                });
        }
        // An `our constant` of the package: a package symbol (#17720).
        self.toplevel_package_symbol(real)
            .or_else(|| self.get_our_var(real))
            // A value of an enum the package declares (`my class C { enum K
            // <a b> }; C::a`).
            .or_else(|| {
                self.env()
                    .get(real)
                    .filter(|value| matches!(value.view(), ValueView::Enum { .. }))
                    .cloned()
            })
    }
    /// A bare name whose type is not visible here (a module's not merged here,
    /// ADR-11136; the main program's, from a REPL session unit, #17642). The
    /// type is hidden, not the name: a routine of that spelling in scope here
    /// is what the term means (a REPL session's `sub Out`, run from a module
    /// that declares `class Out`, #17087). So is a lexical type of that
    /// spelling in scope: a session's own `class ReplHost`, declared apart from
    /// the program's (#17652). Otherwise the name is undeclared.
    // Cost: two env probes and a routine resolution, plus the call.
    pub(crate) fn push_hidden_type_name(
        &mut self,
        name: &str,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        if let Some(own) = self.lexical_type_in_scope(name) {
            self.stack.push(own);
            return Ok(());
        }
        let lexical = self
            .env()
            .get(&format!("&{name}"))
            .filter(|callable| {
                matches!(
                    callable.view(),
                    ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
                )
            })
            .cloned();
        let value = if let Some(callable) = lexical {
            self.vm_call_on_value(callable, Vec::new(), Some(compiled_fns))?
        } else if self.has_function(name) || self.has_multi_function(name) {
            self.call_bare_routine_term(name, compiled_fns)?
        } else {
            return Err(RuntimeError::undeclared_symbols(format!(
                "Undeclared routine:\n    {name} used at line 1"
            )));
        };
        self.stack.push(value);
        Ok(())
    }

    /// A bare term naming a routine: the nullary call of it.
    // Cost: one routine resolution and call.
    fn call_bare_routine_term(
        &mut self,
        name: &str,
        compiled_fns: &CompiledFns,
    ) -> Result<Value, RuntimeError> {
        let name_sym = crate::symbol::Symbol::intern(name);
        if let Some(cf) = self.find_compiled_function(compiled_fns, name, name_sym, &[]) {
            let pkg_sym = self.current_package_sym();
            // Slice 6.3 step 2: precise env_dirty from the named-call merge.
            self.call_compiled_function_named(
                cf,
                Vec::new(),
                compiled_fns,
                pkg_sym,
                name_sym,
                &crate::runtime::call_site::CallSite::none(),
            )
        } else if let Some(def) = loan_env!(self, resolve_function_with_types(name, &[]))
            .ok()
            .flatten()
        {
            // A user routine imported under a name that also has a native
            // nullary form must win in term position. This matters for
            // modules such as Time::localtime: `localtime` is a term in
            // the module's public API, while mutsu also provides a
            // compatibility builtin with the same spelling.
            self.call_routine_def(&def, Vec::new())
        } else if let Some(native_result) =
            self.try_native_function(crate::symbol::Symbol::intern(name), &mut Vec::new(), 0)
        {
            native_result
        } else {
            // Route the cold 0-arg term fallback through the Interpreter's unified
            // compiled-first function dispatch (ledger §2): this adds OTF
            // compilation of simple user subs; the interpreter remains only as
            // the terminal fallback inside call_function_compiled_first.
            self.call_function_compiled_first(name, Vec::new(), compiled_fns)
        }
    }

    pub(crate) fn push_bare_word_value_in(
        &mut self,
        name_sym: Symbol,
        compiled_fns: &CompiledFns,
        over_scalar: bool,
        foreign_unit: bool,
    ) -> Result<(), RuntimeError> {
        let mut route = super::vm_bareword_site::BarewordRoute::Resolved;
        self.push_bare_word_value_routed(
            name_sym,
            compiled_fns,
            over_scalar,
            foreign_unit,
            &mut route,
        )
    }

    /// [`Self::push_bare_word_value_in`], also reporting in `route` whether
    /// the name fell through every declaration to the call-chain term arm
    /// (`callsame`, `nextcallee`, ...), which `GetBareWord` remembers per site.
    // Cost: as `push_bare_word_value_in`.
    pub(super) fn push_bare_word_value_routed(
        &mut self,
        name_sym: Symbol,
        compiled_fns: &CompiledFns,
        over_scalar: bool,
        foreign_unit: bool,
        route: &mut super::vm_bareword_site::BarewordRoute,
    ) -> Result<(), RuntimeError> {
        if name_sym == crate::symbol::wk::self_()
            && let Some(invocant) = self.closed_over_invocant()
        {
            self.stack.push(invocant);
            return Ok(());
        }
        // A bareword is a lookup of its name (ADR-21203).
        self.materialize_pending_base(crate::runtime::function_table_pending::pending_base_of(
            name_sym,
        ));
        let name: &'static str = name_sym.as_str();
        if self
            .types
            .registry()
            .compound_identity_bindings
            .contains_key(&name_sym)
            && let Some((package, member)) = crate::qualified::split_qualified(name_sym)
        {
            return Err(self
                .types
                .no_such_qualified_symbol(package.as_str(), member.as_str()));
        }
        // A lexical `my class foo` is bound under its own `env` key space
        // (`lexical_type_key`) as well as the bare name a same-named `$foo`
        // shares (#12109). The bare binding is the ordinary resolution; the
        // type-only key answers where a `$foo` has taken the bare name over
        // (`over_scalar`, or an `env[name]` that is no longer a type, as under
        // `EVAL`, which has no slot map). It is NOT consulted otherwise: it can
        // outlive the scope that made the bare binding invisible (module
        // visibility, suppressed names), which the ordinary path still honours.
        let lexical_type = if let Some(binding) = self.lexical_type_binding_sym(name_sym) {
            // A bare binding this frame hides (a block-scoped `use`'s import
            // of the same name, ADR-8751) is no binding of the frame's: the
            // type-only key is the frame's own declaration. That holds for
            // the program's own top-level routine only; a loaded module's
            // routine (`foreign_unit`) reads the program's key through its
            // caller's env, and a type of the same name the module exports
            // is what it means (its own `Pkg::Name` resolves below).
            let taken_over = over_scalar
                || (!foreign_unit && self.env().frame_hides_unit_name(name_sym))
                || !matches!(
                    self.env().get(name).map(Value::view),
                    None | Some(ValueView::Package(_))
                );
            match binding.view() {
                ValueView::Package(storage) if taken_over => Some(storage),
                _ => None,
            }
        } else {
            None
        };
        if let Some(storage) = lexical_type {
            self.stack.push(Value::package(storage));
            return Ok(());
        }
        // `buf16` and its siblings are constants bound to the parameterized
        // types in Rakudo, so the type object IS `Buf[uint16]` (#13314).
        if matches!(
            name,
            "buf8" | "buf16" | "buf32" | "buf64" | "blob8" | "blob16" | "blob32" | "blob64"
        ) && !over_scalar
            && !self.types.registry().classes.contains_key(name)
        {
            let canonical = crate::runtime::utils::normalize_buf_type_name(name);
            self.stack.push(Value::package(Symbol::intern(&canonical)));
            return Ok(());
        }
        let mut preferred_module_bareword = None;
        // `Pkg::tail` split once per symbol; `None` for an unqualified name.
        let name_split = crate::qualified::split_qualified(name_sym);
        let name_is_qualified = name_split.is_some();
        // `M::x` is no more the package's `our $x` than `x` is a `$x`.
        // A lexical type that is out of scope by now (an `EVAL`'s) does not hide
        // the one registered under the plain name.
        let over_scalar = over_scalar
            && (!self.types.registry().has_lexical_type_key_for(name)
                || self.has_type_direct(name))
            || name_is_qualified && self.lexicals.is_our_scalar_key(name);
        if over_scalar
            && let Some((package, last)) = name_split
            && let Some(key) = self.package_enum_key(package.as_str(), last.as_str())
        {
            self.stack.push(key);
            return Ok(());
        }
        // A no-paren 0-arg `nqp::`-op term (`my $t = nqp::time;`, written that
        // way all over rakudo's own Test.rakumod) dispatches straight to the op
        // table. The `nqp::` namespace is reserved, so none of the bareword
        // resolution below — env probes that format a `&name` key, the type and
        // enum lookups, and an O(registry) `has_multi_function` scan — can ever
        // claim the name; running them anyway was a full registry walk twice per
        // assertion under the vendored `Test`.
        if let Some(op) = name.strip_prefix("nqp::") {
            let result = self.dispatch_nqp_op(op, &[])?;
            self.stack.push(result);
            return Ok(());
        }
        // A sigilless `_` lives under its term key `\_` (ADR-12441); the env
        // entry `_` is the topic `$_`, so `_` without that declaration is
        // still undeclared.
        if name == "_" {
            if let Some(v) = self.term_binding(name) {
                self.stack.push(v);
                return Ok(());
            }
            return Err(RuntimeError::undeclared_symbols(
                "Undeclared routine:\n    _ used at line 1",
            ));
        }
        // A module's own bare declaration (`class OuterCls`, `constant C`)
        // resolves only where that module's GLOBAL is merged: in the scope that
        // ran its `need`/`use`, or in the module itself (ADR-11136).
        if self.module_name_hidden_here(name) {
            // A package the running scope declared under that
            // spelling (`use Mod; my package Configuration { }`, where `Mod`
            // loaded a global `Configuration` of its own) is this scope's own
            // name, not the hidden module's (#18409).
            if let Some(storage) = self.own_package_binding(name_sym) {
                self.stack.push(Value::package(storage));
                return Ok(());
            }
            return self.push_hidden_type_name(name, compiled_fns);
        }
        // Rakudo's core `REPL` and `Raku::Compiler` classes are registered
        // on first use (runtime::repl_compiler), like `nqp::getcomp` does.
        // A program's own `role REPL` (the REPL distribution declares one) is
        // that name already: registering the core class too would redeclare it.
        if matches!(name, "REPL" | "Raku::Compiler")
            && !self.types.has_class(name)
            && !self.types.registry().roles.contains_key(name)
        {
            self.ensure_repl_compiler_prelude()?;
        }
        // #7797: a package-qualified bareword (a constant, enum value/type,
        // class, role, or sub reached as `Pkg::name`) is only in scope for a
        // compunit that `use`/`need`/`require`d `Pkg` itself — reaching it
        // transitively, through a module that DID, must not leak it, exactly
        // as a *bare* name from such a module already doesn't (#7743/#7764/
        // #7791). Checked before every resolution branch below (env probe,
        // `has_type`, `resolve_type_in_current_package`, ...) rather than
        // threading the gate through each of them individually: they all
        // exist to find SOME value for a qualified name, and none of them
        // should get the chance once visibility alone says no. A name whose
        // leading package was never `use`d anywhere (a builtin like
        // `Bool::True`, a pseudo-package like `OUR::foo`, a same-compunit
        // `package Foo { }` block) is unaffected — see
        // `Interpreter::qualified_name_visible_here`.
        // A type smiley (`Pkg::T:D`) names the same type, so the type's own
        // name decides whether it is in scope.
        let visibility_name = crate::runtime::types::strip_type_smiley(name).0;
        if name_is_qualified
            && if self.types.is_my_scoped_type_name(visibility_name) {
                !self.my_scoped_type_visible_here(visibility_name)
            } else {
                !self.qualified_name_visible_here(visibility_name)
            }
        {
            return Err(RuntimeError::new(format!(
                "Could not find symbol '{}'",
                name,
            )));
        }
        // A nested class declared under a name that already denoted a class
        // (`unit class Foo::Bar; class Foo::Bar { }`) took that name over.
        let name_override = name_is_qualified
            .then(|| {
                self.types
                    .registry()
                    .compound_name_overrides
                    .get(name)
                    .cloned()
            })
            .flatten();
        if let Some(target) = name_override {
            self.stack.push(Value::package(Symbol::intern(&target)));
            return Ok(());
        }
        // A leading constant that names a package is a valid qualifier
        // (`constant E = A::B; E::Status::Started`): resolve the rest under
        // the package it stands for, as a qualified call or `&E::f` already do.
        if let Some(real) = self.resolve_constant_package_alias_prefix(name) {
            // A qualified name that is itself a declared class (`class
            // Plugin::Registry is export` in a unit that imported another
            // `Plugin`) is that class when the head's package has no such
            // member: the rewrite would only produce "Could not find symbol".
            if !self.has_type(&real)
                && !self.types.is_known_package(&real)
                && crate::qualified::is_qualified(name_sym)
            {
                let in_current_package =
                    crate::qualified::qualified(Symbol::intern(&self.current_package()), name_sym);
                let declared = if self.types.registry().classes.contains_key(name) {
                    Some(name_sym)
                } else if self
                    .types
                    .registry()
                    .classes
                    .contains_key(in_current_package.as_str())
                {
                    // `class Backend::G does Backend` in `unit module P::G`,
                    // where `Backend` is an imported role: the class is
                    // `P::G::Backend::G`, not a member of the role's package
                    // (Rakuish, #22448).
                    Some(in_current_package)
                } else {
                    // Or the class a `use` bound under that spelling
                    // (`P2::Plugin::Registry` exported as `Plugin::Registry`).
                    self.env().get(name).and_then(|v| match v.view() {
                        ValueView::Package(target)
                            if self.types.registry().classes.contains_key(target.as_str()) =>
                        {
                            Some(target)
                        }
                        _ => None,
                    })
                };
                if let Some(class) = declared {
                    self.stack.push(Value::package(class));
                    return Ok(());
                }
            }
            // The enum of an exited block (`constant T = do { my enum E <a b>; E }`)
            // is no longer bound by its own name, so its member is read here.
            if let Some((enum_type, key)) = crate::qualified::split_qualified(Symbol::intern(&real))
                && !self.env().contains_key(&real)
                && let Some(member) = self
                    .types
                    .enum_variant_value(enum_type.as_str(), key.as_str())
            {
                self.stack.push(member);
                return Ok(());
            }
            return self.push_bare_word_value_in(
                Symbol::intern(&real),
                compiled_fns,
                false,
                foreign_unit,
            );
        }
        // `GLOBAL::NAME` reaches a sigil-less constant of the global scope (also
        // one whose block has exited), which is stored under its term key rather
        // than under the qualified spelling the lookups below ask for (#11518).
        let name_sym = Symbol::intern(name);
        if crate::qualified::package_parent(name_sym) == Some(crate::symbol::wk::global_package())
            && let Some(v) = {
                let bare = crate::qualified::unqualified_part(name_sym).as_str();
                self.repeated_file_scope_term(bare)
                    .or_else(|| self.term_binding(bare))
            }
        {
            self.stack.push(v);
            return Ok(());
        }
        // `OUR::c` at file scope names the `our`-scoped sigil-less constant `c`
        // of the unit, stored under its term key like a `GLOBAL::` one.
        if let Some(bare) = name.strip_prefix("OUR::")
            && !crate::qualified::is_qualified_str(bare)
            && crate::qualified::is_global_package(self.current_package_sym())
            && let Some(v) = self
                .repeated_file_scope_term(bare)
                .or_else(|| self.term_binding(bare))
        {
            self.stack.push(v);
            return Ok(());
        }
        if let Some(v) = self.pseudo_package_enum_key(name) {
            self.stack.push(v);
            return Ok(());
        }
        // Inside `package M`, `OUR::k` is `M::k` when `M` declared an `our` constant `k`.
        if let Some(bare) = name.strip_prefix("OUR::")
            && !crate::qualified::is_qualified_str(bare)
            && !crate::qualified::is_global_package(self.current_package_sym())
        {
            let real =
                crate::qualified::qualified(self.current_package_sym(), Symbol::intern(bare));
            if self.has_our_var(real.as_str()) || self.package_term(real).is_some() {
                return self.push_bare_word_value_in(real, compiled_fns, false, foreign_unit);
            }
        }
        // An imported routine may share its short spelling with a type
        // (`Time::localtime` exports `localtime`). Resolve a callable nullary
        // routine before the type-object paths below, so the bare term is
        // invoked when it is used as an argument (`ok-time localtime`) rather
        // than being replaced by the lower-case class's type object.
        //
        // Both probes are pure, so the cheap one goes first: with no imported
        // routine alias at all (most programs) `has_type` is never asked, and
        // the alias probe uses the memoized `Pkg::name` symbols instead of a
        // `format!` + intern per enclosing package on every bareword read.
        let imported_routine = self.imported_routine_alias_in_scope(name);
        // A package bound under the name for another reason (a role's sigilless
        // type parameter `\dimension` bound to the enum `Lengths`) is a term,
        // not the type this routine shares its spelling with.
        // So is a type declared under the short name and imported next to the
        // routine (`enum Day is export; sub Day is export`): only `&Day` is the
        // routine then. `Time::localtime`, declared by its full name, is not
        // called `localtime`.
        let bound_to_package = imported_routine
            && [self.env().get(name).cloned(), self.term_binding(name)]
                .into_iter()
                .flatten()
                .any(|v| {
                    matches!(v.view(), ValueView::Package(p)
                        if p != crate::sym!("Any") && !self.is_leaf_of_compound_name(p, name))
                });
        if imported_routine
            && !bound_to_package
            && self.has_type(name)
            && (self.has_declared_function(name) || self.has_multi_function(name))
            // A module that exports a type under this name brings the name in
            // as that type, and the routine as `&name`.
            && !self.module_exports_type_named(name)
            && let Some(def) = loan_env!(self, resolve_function_with_types(name, &[]))
                .ok()
                .flatten()
        {
            let result = self.call_routine_def(&def, Vec::new())?;
            self.stack.push(result);
            return Ok(());
        }
        // A bareword with a type smiley whose base is a bound generic type
        // parameter (`T:D` inside a role method where `T` -> `Int`) resolves to
        // the parameterized type with the smiley applied (`Int:D`). The same
        // goes for a constant aliasing a type (`my constant CArray = NativeCall::
        // Types::CArray`), which is stored under its term key rather than its
        // name. Plain built-in types like `Int:D` are neither, so they fall
        // through to the normal resolution below and are unaffected.
        if let (base, Some(smiley)) = crate::runtime::types::strip_type_smiley(name)
            && !base.is_empty()
            && let Some(v) = self
                .package_constant_type(base)
                .or_else(|| self.env().get(base).cloned())
                .or_else(|| self.term_binding(base))
                .or_else(|| self.module.package_symbol_alias(base).cloned())
            && let ValueView::Package(pkg) = v.view()
        {
            let resolved = format!("{}{}", pkg.resolve(), smiley);
            self.stack.push(Value::package(Symbol::intern(&resolved)));
            return Ok(());
        }
        // Or a type the bare name reaches another way -- a module's published
        // compound-name head (`Opt:D` after `use DK::Opt2`, whose
        // `class Opt::Boolean` publishes `Opt`), a package-relative type: the
        // smiley names that type, not the bare spelling (#20544).
        if let (base, Some(smiley)) = crate::runtime::types::strip_type_smiley(name)
            && !base.is_empty()
            && !crate::qualified::is_qualified_str(base)
            && let Some(real) = self.resolve_bareword_type_name(base)
            && real != base
        {
            let resolved = format!("{real}{smiley}");
            self.stack.push(Value::package(Symbol::intern(&resolved)));
            return Ok(());
        }
        // A bareword naming a PARAMETERISED type whose arguments are generic
        // type parameters bound in this scope (`Box[Type]` inside
        // `role Box[::Type]` composed with `Type => Int`) names the concrete
        // `Box[Int]`. The compiler synthesizes exactly this bareword as an
        // uninitialised typed attribute's type-object default, so without the
        // substitution a self-referential parametric-role attribute
        // (`has Box[Type] $.child`) defaulted to the UNBOUND `Box[Type]` type
        // object and then failed the type check against its own concrete
        // `Box[Int]` constraint. Unbound (or non-parametric) names resolve to
        // themselves and fall through untouched.
        // `resolved_type_capture_name` also NORMALIZES the spelling (it re-joins
        // the arguments without spaces), so "the resolution differs from the
        // written name" is NOT the right test: it fires on `Hash[Array,
        // Some::Key]` purely because of the space, retargeting the bareword to a
        // differently-spelled type object that then fails its own attribute type
        // check (Cro::HTTP::Router's `$!flattened-plugin-config`). Compare
        // against the same normalization instead, so only a REAL substitution
        // counts.
        if let Some(open) = name.find('[')
            && name.ends_with(']')
        {
            let normalized = format!(
                "{}[{}]",
                &name[..open],
                name[open + 1..name.len() - 1]
                    .split(',')
                    .map(str::trim)
                    .collect::<Vec<_>>()
                    .join(",")
            );
            let resolved = self.resolved_type_capture_name(name);
            if resolved != name && resolved != normalized {
                self.stack.push(Value::package(Symbol::intern(&resolved)));
                return Ok(());
            }
            // The base of a parameterized USER type imported from a module
            // (`my LA[P] $x .= new` spells its invocant `LA[P]`) names the
            // exporter's qualified type, exactly as the unbracketed bareword
            // does. A role base becomes the parameterization `R[P]` the
            // subscript form builds, so its methods are found.
            let base = &name[..open];
            if !base.is_empty()
                && !crate::qualified::is_qualified_str(base)
                && !self.unshadowed_builtin_type_name(base)
            {
                let qualified = self.resolve_declared_type_name(name);
                let qualified_base = qualified.split('[').next().unwrap_or(&qualified);
                if qualified_base != base && self.types.is_role(qualified_base) {
                    let args = &name[open + 1..name.len() - 1];
                    if !args.is_empty()
                        && !args.contains(['[', ']'])
                        && args.split(',').all(|a| !a.trim().is_empty())
                    {
                        let type_args = args
                            .split(',')
                            .map(|a| {
                                Value::package(Symbol::intern(
                                    &self.resolve_declared_type_name(a.trim()),
                                ))
                            })
                            .collect();
                        self.stack.push(Value::parametric_role(
                            Symbol::intern(qualified_base),
                            type_args,
                        ));
                        return Ok(());
                    }
                }
            }
        }
        let val = if name == "Bool::True" {
            Value::TRUE
        } else if name == "Bool::False" {
            Value::FALSE
        } else if name == "Order::Less" {
            Value::enum_parts(
                crate::sym!("Order"),
                crate::sym!("Less"),
                EnumValue::Int(-1),
                0,
            )
        } else if name == "Order::Same" {
            Value::enum_parts(
                crate::sym!("Order"),
                crate::sym!("Same"),
                EnumValue::Int(0),
                1,
            )
        } else if name == "Order::More" {
            Value::enum_parts(
                crate::sym!("Order"),
                crate::sym!("More"),
                EnumValue::Int(1),
                2,
            )
        } else if (name.starts_with("infix:<")
            || name.starts_with("prefix:<")
            || name.starts_with("postfix:<"))
            && name.ends_with('>')
        {
            Value::routine_parts(crate::sym!("GLOBAL"), Symbol::intern(name), false)
        } else if !matches!(name, "Inf" | "NaN")
            && !crate::vm::vm_value_helpers::is_pseudo_package_bare(name)
            && let Some(value) = self.active_sigilless_bareword(name_sym)
        {
            // EVAL compiles barewords without the caller's local-slot map.
            // Recover a sigilless binding from this frame's own env tier so a
            // caller's term or the module-scope fallback cannot hide it.
            value
        } else if let Some(qualified) = self.resolve_suppressed_type(name) {
            // Inside the parent class of the nested class the short name resolves
            // to the qualified name (e.g. Frog -> Forest::Frog) — and it wins over
            // a same-named entry that another scope leaked into env (`Header.parse`
            // inside Cro::HTTP::Header must be the lexical grammar even when the
            // caller has an enum value `Header` in scope, and even after an
            // unrelated `Cro::HTTP::Router::Header` role registration cleared the
            // suppression).
            Value::package(Symbol::intern(&qualified))
        } else if let Some((pkg, sym)) = name_split
            && let Some(stripped_sym) = sym.as_str().strip_prefix('&')
        {
            let qualified_name = crate::qualified::qualified(pkg, Symbol::intern(stripped_sym));
            if self.has_function(qualified_name.as_str())
                || self.has_multi_function(qualified_name.as_str())
            {
                Value::routine_parts(pkg, qualified_name, false)
            } else {
                Value::str(name.to_string())
            }
        } else if name == "i" && !self.has_sigilless_binding("i") {
            // Raku term constant `i` (imaginary unit) — must be resolved before
            // the env lookup because `$i` is stored under key "i" (no sigil) and
            // would shadow the term.  A sigilless binding (`my \i`, `-> \i { }`)
            // *does* shadow the term, so when one is present we fall through to
            // the general env lookup below (which derefs the sigilless value).
            Value::complex(0.0, 1.0)
        } else if name == "NaN" {
            Value::num(f64::NAN)
        } else if name == "Inf" {
            Value::num(f64::INFINITY)
        } else if name == "Empty" && !self.has_type(name) {
            // A user-declared type named `Empty` shadows the empty-Slip term
            // (it is resolved to a Package by the `has_type` branch below).
            // `Inf`/`NaN` are numeric literals and are not shadowable.
            Value::slip_arc(std::sync::Arc::new(vec![]))
        } else if name == "GLOBALish" {
            // GLOBALish is the per-compunit alias for the GLOBAL package.
            Value::package(crate::sym!("GLOBAL"))
        } else if crate::vm::vm_value_helpers::is_pseudo_package_bare(name) {
            // Pseudo-package names (MY, CORE, OUTER, CALLER, etc.) resolve to
            // Package values so that .WHO/.WHAT etc. work correctly.
            Value::package(Symbol::intern(name))
        } else if let Some(enum_val) = self.own_package_enum_member(name) {
            // A class/package's own enum member is a package symbol.  Consult
            // it before the lexical bare-key namespace: another class can use
            // the same member spelling without changing what this class's
            // methods mean by that bare term.
            enum_val
        } else if let Some(own) = self.own_package_type_over_foreign_enum(name) {
            // A module routine runs in its CALLER's env, so a bare enum
            // member the caller imported (`LogLevel::Error`) is visible here
            // although the routine's own scope never saw it. The routine's
            // package declares a type of that name (`MCP::JSONRPC::Error`),
            // which is what its source means.
            own
        } else if self.core_type_over_foreign_enum(name, name_sym, foreign_unit) {
            // The same for a type of the setting: `Map` in a module is the
            // type, whatever `enum E <Map>` the importing unit sees.
            Value::package(name_sym)
        } else if let Some(term) = self.own_package_term_over_foreign_enum(name, name_sym) {
            // The same for a constant of this frame, or one that the
            // routine's package imported.
            term
        } else if let Some(enum_val) = self.enum_bare_value(name) {
            // An enum key read by its bare spelling. It lives in its own key
            // namespace (`runtime::enum_bare_names`) because `$s` and the enum key
            // `s` are DIFFERENT symbols in Raku but share `env`'s sigil-less key
            // space in mutsu (#7914) — so this probe, and only this probe, can see
            // it. Ordered where the old `env[name]` Enum hit was reached: ahead of
            // the type branch below, which the enum entry used to mask by sitting
            // in the very env slot that branch probes.
            self.types.poisoned_enum_alias_check(name)?;
            enum_val
        } else if let Some(v) = self
            .env()
            .overlay_get_sym(crate::runtime::term_names::term_key_sym(name_sym))
            .filter(|v| !(name_is_qualified && is_decl_seed(v)))
            .cloned()
        {
            // A term declared in this routine's live frame shadows the
            // module's off-frame copy and any term inherited from its caller.
            v
        } else if let Some(own) = self.class_self_reference(name, name_sym) {
            // Inside its own class, a type's name is that type (#20529).
            own
        } else if let Some(v) = self.term_value(name).cloned().filter(|_| {
            // `term_value` walks through the caller's env. If this
            // routine has an off-frame lexical with the same spelling,
            // resolve it from the routine's unit instead. Probe the exact
            // lexical package first; the package-chain fallback handles
            // nested package owners. Cache the result for the module arm
            // below; local terms were handled by the current-tier probe above.
            let term_key = crate::runtime::term_names::term_key_sym(name_sym);
            let frame_package = self
                .routine_stack()
                .last()
                .and_then(|frame| frame.lexical_package);
            // A role body's `my constant` as its composition bound it
            // (`persist_role_body_lexicals`) is the one binding every method of
            // the composed role reads. The module table holds the instance the
            // declaring unit evaluated; preferring it here gave a method with a
            // `use` (which runs in a module frame) another object than its
            // siblings (#16255).
            let composed_role_term = frame_package.and_then(|package| {
                self.lexicals
                    .package_lexicals
                    .read()
                    .get(package.as_str())
                    .and_then(|lexicals| lexicals.get(term_key.as_str()))
                    .cloned()
            });
            let active_package_term = composed_role_term.or_else(|| {
                let module_scope_lexicals_r = self.module.world.module_scope_lexicals.read();
                let own_package = self.routine_stack().last().map(|frame| frame.package);
                [
                    own_package.filter(|_| frame_package.is_some()),
                    frame_package,
                ]
                .into_iter()
                .flatten()
                .filter_map(|package| module_scope_lexicals_r.get(package.as_str()))
                .find_map(|lexicals| {
                    lexicals
                        .get(term_key.as_str())
                        // Under the plain name is the `$`-scalar, where
                        // there is one.
                        .or_else(|| lexicals.get(name).filter(|_| !over_scalar))
                })
                .cloned()
            });
            preferred_module_bareword =
                active_package_term.or_else(|| self.running_module_bareword(name));
            // A term the caller bound is no meaning for a module's own type
            // of the name (`own_package_type_over_foreign_term`, below).
            preferred_module_bareword.is_none()
                && self
                    .own_package_type_over_foreign_term(name, name_sym)
                    .is_none()
        }) {
            // A sigil-less constant live in this scope's `env` — declared here
            // or imported by a block-scoped `use` — shadows a same-named type
            // (#9963): `{ use CG; G }` is CG's `constant G`, not the file's
            // `grammar G`. Only the live binding outranks the type; the
            // module-scope fallbacks of `term_binding` stay below the type
            // branch.
            v
        } else if crate::qualified::is_qualified(Symbol::intern(name))
            && !name.starts_with("GLOBAL::")
            && let Some(relative) = self.resolve_type_in_current_package(name)
        {
            // A compound type name inside a package is relative to that
            // package, even when its spelling also names an outer type.
            Value::package(Symbol::intern(&relative))
        } else if match self.env().get(name).map(Value::view) {
            Some(ValueView::Nil) => self.has_type(name) || Self::is_builtin_type(name),
            // A `my $Buf = Buf.new` declaration pre-seeds env["Buf"] with the
            // placeholder `Package(Any)` before its RHS runs (closure
            // capture-by-reference support in SetVarDynamic); the RHS bareword
            // still names the TYPE — without this it fell into the alias
            // branch below and returned Any. The plain `has_type` must NOT be
            // used here: it treats the very placeholder as an import alias to
            // Any and reports ANY name as a type (`my $x .= new` would resolve
            // `x` to Package("x")). `resolve_bareword_type_name` is the
            // env-blind probe that avoids exactly that while still finding a
            // type declared inside a package (`module M { class C {…} }`,
            // including a lexical `class` in a routine, which is registered
            // only under a qualified — possibly ADR-0047-mangled — key): with
            // the plain `has_type_direct` alone, `my C $C .= new` resolved its
            // own bareword to the placeholder and built an `Any` instance.
            Some(ValueView::Package(p)) if p == crate::sym!("Any") && name != "Any" => {
                self.resolve_bareword_type_name(name).is_some()
            }
            _ => false,
        } {
            // A bareword that names a type resolves to the type object. A same-named
            // `$`-sigiled scalar (`my $foo` where a class `foo` exists) is stored
            // sigil-stripped under the same env key; while it is still unassigned
            // (Nil) it must NOT shadow the type — `$foo` and `foo` are distinct
            // symbols in Raku. This notably affects `my $foo = foo.new`, whose RHS
            // resolves `foo` before the `$foo` slot is assigned.
            Value::package(Symbol::intern(&self.type_object_name_for_bareword(name)))
        } else if let Some(own) = foreign_unit
            .then(|| self.module_own_type_shadowing_global(name))
            .flatten()
        {
            // A loaded module's routine names its own package's type -- its
            // file-scope `my class R`, registered as `M::R` -- before a type of
            // the same short name the importing program bound in the env it
            // runs against: the module's declaration is the lexically
            // visible one (#18677).
            Value::package(own)
        } else if let Some(module_val) = preferred_module_bareword
            .take()
            .or_else(|| self.running_module_bareword(name))
        {
            // A file-scope symbol of the running routine's OWN compunit —
            // an imported enum key or `constant`, or one the module declared
            // itself — beats whatever the scope that loaded the module left
            // under the same `env` key (#7960).
            //
            // A module body executes in the loading frame's env, and that
            // binding is undone when the load ends, so the module's own
            // routines are served from `module_scope_lexicals` instead. That
            // table was consulted only as the LAST resort, below every
            // live-env route, which meant the caller's unrelated same-named
            // lexical — very often just the `Nil`/`Package("Any")` decl-seed
            // placeholder a mainline `my $x` leaves behind — answered the
            // module's own bareword. It is the term-resolution twin of the
            // redirect `get_env_with_main_alias_sym` already performs for a
            // *variable* read, and carries the same frame guard.
            //
            // Placed here, immediately above the generic `env[name]` probe,
            // rather than at the top of the chain: every type route
            // (`resolve_suppressed_type`, the type-object branch just above,
            // `has_type`, `resolve_type_in_current_package`) and the enum-key
            // namespace probe (#7914) keep first refusal, so this reorders
            // exactly one thing — the env-alias fallback that was serving the
            // wrong scope's symbol.
            module_val
        } else if let Some(own) = self.own_package_type_over_foreign_term(name, name_sym) {
            // A module body runs against its importer's env, so a constant
            // the importer declared (`constant SpecRegistry =
            // Reg::SpecRegistry`, still unassigned while `use Reg` loads) is
            // visible to `term_binding` below although the module's scope
            // never saw it (#13628). The module's package declares the type,
            // which is what its source means.
            own
        } else if let Some(v) = self
            .term_binding(name)
            // As for the plain `env` hit below, a type name keeps meaning the
            // type when resolved at run time: a `constant Int = 5` shadows it
            // only lexically, through the compiler's slot read.
            .filter(|_| !(self.has_type_direct(name) || Self::is_builtin_type(name)))
            // Nor does an `our` constant whose block has exited outrank a type
            // declaration that binds the name in this scope (`my class RIS`
            // after a sibling block's `constant RIS`, #11261): the innermost
            // declaration of the name is the type.
            .filter(|_| !self.env_binds_declared_type(name))
        {
            // A sigil-less constant in scope. It lives in the term namespace
            // (`runtime::term_names`, #9962), so the plain `env[name]` probe
            // below — which a same-named `$`-scalar answers — never sees it.
            v
        } else if !over_scalar && let Some(v) = self.env().get(name).cloned() {
            if matches!(v.view(), ValueView::Enum { .. } | ValueView::Nil) {
                // Check for poisoned enum aliases
                if matches!(v.view(), ValueView::Enum { .. }) {
                    self.types.poisoned_enum_alias_check(name)?;
                }
                v
            } else if matches!(v.view(), ValueView::Package(pkg) if pkg.as_str() != name) {
                // Only a package that IS the type of this short name (`class
                // Time::localtime` binds `localtime`) gives way to the imported
                // routine. A package bound under the name for another reason
                // (a role's sigilless type parameter `\dimension` bound to the
                // enum `Lengths`) is a term, and the term wins.
                let named_by_leaf = matches!(v.view(), ValueView::Package(pkg)
                    if self.is_leaf_of_compound_name(pkg, name));
                // A package binding can share a short name with an imported
                // routine (`class Time::localtime` and the exported
                // `localtime` sub). In term position the callable wins; the
                // package remains available through its qualified name. This
                // is especially visible when the routine is passed as a
                // no-paren listop argument (`ok-time localtime`).
                if imported_routine
                    && named_by_leaf
                    // The running package's own type is what its code names.
                    && self.resolve_type_in_current_package(name).is_none()
                    && !self.module_exports_type_named(name)
                    && let Some(def) = loan_env!(self, resolve_function_with_types(name, &[]))
                        .ok()
                        .flatten()
                {
                    self.call_routine_def(&def, Vec::new())?
                } else {
                    v
                }
            } else if matches!(
                v.view(),
                ValueView::ParametricRole { .. } | ValueView::Mixin(..)
            ) && self.has_type_capture_binding(name)
            {
                // A `::T` capture bound to a parameterized type (a role
                // specialization `R[Int]`, or a class parameterized with a role
                // mixin such as `CArray[int32]`) is that type, even when a class
                // named `T` exists: `sub f(Mu ::T) { T.^name }; class T {};
                // f(R[Int])` is `R[Int]`, as for any other captured type
                // (#17076, NativeCall's own `::T` helpers).
                v
            } else if let Some(local) = self.package_local_shadow_of_builtin(name) {
                Value::package(local)
            } else if self.has_type(name) || Self::is_builtin_type(name) {
                Value::package(Symbol::intern(&self.type_object_name_for_bareword(name)))
            } else if let Some(qualified) = self.resolve_type_in_current_package(name) {
                // A local parameter can share a name with a role declared in
                // the current package. In type-parameterization syntax the
                // bareword is the role, not the same-named parameter value.
                Value::package(Symbol::intern(&qualified))
            } else if name_is_qualified
                && !name.starts_with('$')
                && !name.starts_with('@')
                && !name.starts_with('%')
                && matches!(
                    v.view(),
                    ValueView::Routine { .. } | ValueView::Sub(_) | ValueView::WeakSub(_)
                )
            {
                // CARRIER: pseudo-package names (SETTING::, OUTER::, CALLER::) need
                // the interpreter's reflective scope resolution. See ledger §C.
                // For regular qualified names, try compiled dispatch first.
                if self.is_interpreter_handled_function(name) {
                    self.vm_call_function(name, Vec::new())?
                } else {
                    self.call_function_compiled_first(name, Vec::new(), compiled_fns)?
                }
            } else if !name.starts_with('$') && !name.starts_with('@') && !name.starts_with('%') {
                // A sigilless bind (`given ... -> \ex`, `ex := $_`) stores a
                // shared ContainerRef cell in env; the bareword read must
                // deliver the cell's value, not the wrapper — method dispatch
                // on a raw ContainerRef misresolves (e.g. `ex.raku` on a bound
                // instance rendered the type object).
                v.deref_container()
            } else {
                Value::str(name.to_string())
            }
        } else if let Some(v) = self.toplevel_package_symbol(name) {
            // A module's top-level enum value under a package-qualified name
            // (ADR-0084 §2 group 2): kept off the frame env.
            v
        } else if let Some(enum_val) = self.resolve_qualified_enum_alias(name_sym) {
            // A qualified name `Alias::variant` where `Alias` is a constant (or
            // `my`/`our` symbol) bound to an enum type object. Raku resolves the
            // prefix through the alias and then looks up the enum variant, e.g.
            // `my constant G = F::B; G::c === F::B::c`.
            enum_val
        } else if name_is_qualified
            // A type of the same qualified name is what the bare term names:
            // `Result::Ok.new` inside `unit module Result` with an `our sub
            // Ok` beside the loaded class `Result::Ok` (the sub is
            // `&Result::Ok`).
            && !self.has_type(name)
            && let Some(def) = loan_env!(self, resolve_function_with_types(name, &[]))
                .ok()
                .flatten()
        {
            let name_sym = crate::symbol::Symbol::intern(name);
            if let Some(wrapped) = self.wrapped_sub_for_call_mut(name) {
                self.vm_call_on_value(wrapped, Vec::new(), Some(compiled_fns))?
            } else if let Some(cf) = self.find_compiled_function(compiled_fns, name, name_sym, &[])
            {
                // Slice 6.3 step 2: call_compiled_function_named signals env_dirty
                // precisely via its return merge; no blanket mark needed.
                self.call_compiled_function_named(
                    cf,
                    Vec::new(),
                    compiled_fns,
                    def.package,
                    name_sym,
                    &crate::runtime::call_site::CallSite::none(),
                )?
            } else {
                self.compile_and_call_function_def(&def, Vec::new(), compiled_fns)?
            }
        } else if over_scalar && let Some(ty) = self.resolve_bareword_type_name(name) {
            // The env-blind type probe: `has_type` below would take the scalar's
            // own decl-seed placeholder (`Package(Any)` under the shared key) for
            // an import alias to `Any` and call every such name a type.
            Value::package(Symbol::intern(&ty))
        } else if let Some(local) = self.package_local_shadow_of_builtin(name) {
            // A package-local class named like a built-in one that the
            // runtime registers as a class (`class Compiler` inside `unit
            // module Red::Migration::Data`, also `VM`, `Kernel`, `Lock`):
            // `has_type` below would answer the core class first.
            Value::package(local)
        } else if !over_scalar && self.has_type(name) {
            // `has_type` also accepts a short name that only resolves through the
            // declaring module's own import aliases (`package_type_aliases`); such
            // a name must become the QUALIFIED type, since the short name is not
            // registered anywhere.
            Value::package(Symbol::intern(&self.type_object_name_for_bareword(name)))
        } else if let Some(qualified) = self.resolve_type_in_current_package(name) {
            // A short type name declared in the (dynamically) current package.
            // Checked BEFORE the built-in-type fallback so a module-local
            // declaration shadows a built-in of the same name: `grammar Grammar`
            // (or `class Int`) inside `module Foo` resolves to `Foo::Grammar`,
            // matching raku where a package-local type shadows the core name —
            // otherwise `Grammar.parse(...)` mis-dispatched on the core `Grammar`
            // type object (ClassHOW, no `.parse`). Also the original
            // non-collision case: `module Foo { class Params {…};
            // sub mk { Params.new } }` reached from another package's call site,
            // where the bareword `Params` is `Foo::Params`.
            Value::package(Symbol::intern(&qualified))
        } else if crate::qualified::package_ancestors(self.current_package_sym())
            .any(|pkg| pkg == name_sym)
        {
            // The running package itself, or one enclosing it: `Foo` inside
            // `unit module Foo` names the module however it was loaded. Its
            // bare binding is in the loading scope's env, which a loaded
            // module's routine does not see (ADR-12529).
            Value::package(name_sym)
        } else if self.types.is_bare_package_decl(name) {
            // A top-level `package`/`module` declared on another thread: its
            // GLOBAL entry is world state (ADR-17216), but the env binding the
            // declaration made is that thread's own.
            Value::package(name_sym)
        } else if Self::is_builtin_type(name)
            || crate::vm::vm_value_helpers::is_type_with_smiley(name, self)
        {
            Value::package(Symbol::intern(self.resolve_core_type_alias(name)))
        } else if name == "RakuAST" {
            // The RakuAST namespace root (`RakuAST.WHO`, `RakuAST::`).
            Value::package(name_sym)
        } else if let Some(enum_val) =
            self.resolve_enum_member_in_current_package(Symbol::intern(name))
        {
            // A bare enum member read from inside the package that declared the
            // enum (`unit class URI::Query; our enum HashFormat <… Lists>;
            // method new(:$h = Lists)`). The bare env key exists after a
            // top-level `use`, but when the class was loaded inside another
            // module's package block, that block's exit rolls back all new
            // bare env keys (only `::`-qualified keys survive —
            // `exec_package_scope_op`), so the member must resolve through the
            // current package's qualified entry, not fall through to the Str
            // fallback.
            enum_val
        } else if let Some(sub_val) = self.wrapped_sub_for_call(name) {
            // A wrapped sub used as a bareword term must dispatch through its
            // wrap chain. The `&name` env entry is a fresh Sub whose id differs
            // from the wrap-chain key, so it would bypass the wrappers — check
            // the wrap chain BEFORE the plain `&name` callable below.
            self.vm_call_on_value(sub_val, Vec::new(), Some(compiled_fns))?
        } else if name != "self"
            && let Some(callable) = self.env().get(&format!("&{name}")).cloned()
            && matches!(
                callable.view(),
                ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
            )
        {
            self.vm_call_on_value(callable, Vec::new(), Some(compiled_fns))?
        } else if Interpreter::is_test_function_name(name)
            && self.io.test_mode_active()
            // Only try test function dispatch for hyphenated names (e.g.
            // `make-temp-dir`, `done-testing`). Single-word names like
            // `run`, `is`, `ok` are either builtins or need args, so they
            // should go through the normal function resolution path.
            && name.contains('-')
        {
            // CARRIER: Test-framework function dispatch (test-mode state). See ledger §C.
            self.vm_call_function(name, Vec::new())?
        } else if self.has_function(name)
            || Interpreter::is_implicit_zero_arg_builtin(name)
            || self.has_multi_function(name)
        {
            self.call_bare_routine_term(name, compiled_fns)?
        } else if super::vm_bareword_site::is_call_chain_term(name) {
            *route = super::vm_bareword_site::BarewordRoute::CallChain;
            // CARRIER: call-chain introspection (interpreter MOP dispatch stack). See ledger §C.
            //
            // The next candidate's result is handed back as-is, like the
            // parenthesized `callsame()` call form: an `is rw` candidate (a
            // wrapped accessor's terminal asked for its container) returns a
            // container, and the deref below would detach it.
            let result = self.vm_call_function(name, Vec::new())?;
            self.stack.push(result);
            return Ok(());
        } else if name.starts_with("Metamodel::") {
            // Meta-object protocol type objects
            Value::package(Symbol::intern(name))
        } else if let Some((pkg_sym, last_sym)) = name_split {
            let (pkg, sym) = (pkg_sym.as_str(), last_sym.as_str());
            let (pkg_prefix, last_seg) = (pkg, sym);
            // `Color::green` of a `my enum Color` in an `EVAL`: the name carries
            // the enum's own key, and the frame holds no binding of the value.
            if pkg.contains('\u{0}')
                && let Some(value) = self.types.enum_variant_value(pkg, sym)
            {
                self.stack.push(value);
                return Ok(());
            }
            // Check if this is an access to a non-existent enum variant
            // (a lexical class named like an enum is not that enum).
            if self.types.has_enum_type(pkg)
                && !self.types.has_enum_variant(pkg, sym)
                && self.resolve_package_alias_prefix(name).is_none()
            {
                return Err(RuntimeError::new(format!(
                    "Could not find symbol '&{}' in '{}'",
                    sym,
                    crate::runtime::lexical_package_keys::written_package_name(pkg),
                )));
            }
            // A package term stored through its stash from another frame
            // (`Logic::Ternary::{'True'} = …` inside `sub EXPORT`): the env
            // entry went with that frame, the package store keeps it.
            if !over_scalar
                && !self.has_type(name)
                && let Some(our_val) = self.get_our_var(name)
            {
                our_val
            // `Foo::Bar::zape` naming a package's `our &zape` code variable: the
            // bare qualified name is a call of the stored Callable, as it is
            // for an `our sub` (#16482). The stash keys it `&Foo::Bar::zape`.
            } else if !self.has_type(name)
                && let Some(code) = self.get_our_var(&format!("&{name}"))
                && matches!(code.deref_container().view(), ValueView::Sub(..))
            {
                self.vm_call_on_value(code.deref_container(), Vec::new(), Some(compiled_fns))?
            // `Fac::make` where `Fac` is the short name a `use` of
            // `unit module A::B::Fac is export` installed: the sub lives under
            // the full package name.
            } else if let Some(real) = self.resolve_package_alias_prefix(name)
                && self.has_function(&real)
            {
                self.call_function_compiled_first(&real, Vec::new(), compiled_fns)?
            // An `our sub` that an `EVAL` unit declared in a package: the
            // routine table went with the unit, the package's stash stays, as
            // for the call form `N::f()`.
            } else if !self.has_type(name)
                && !self.is_declared_package(name)
                && let Some(def) = self.our_scoped_routine(Symbol::intern(name))
            {
                let routine = self.sub_value_from_function_def((*def).clone());
                self.vm_call_on_value(routine, Vec::new(), Some(compiled_fns))?
            // Try resolving as a package-qualified function call (e.g.
            // `Module::func` used as a term without parens).
            } else if self.has_function(
                crate::qualified::qualified(crate::symbol::wk::global_package(), last_sym).as_str(),
            ) {
                // Route the package-qualified term fork through the Interpreter's unified
                // compiled-first function dispatch (ledger §2): interpreter remains
                // only as the terminal fallback.
                self.call_function_compiled_first(name, Vec::new(), compiled_fns)?
            } else if !last_seg.is_empty()
                && last_seg.starts_with(|c: char| c.is_ascii_lowercase())
                && !self.has_type(name)
                && !Self::is_builtin_type(name)
                && !self.has_function(name)
                && !self.has_multi_function(name)
                && !self.has_function(last_seg)
                && !self.has_multi_function(last_seg)
                // A lowercase last segment usually means a qualified sub call,
                // but it can equally name a lowercase *package*: `my $foo::bar
                // = 1` creates the package `foo`, and `OUR::foo` must resolve
                // to it rather than report a missing `&foo`.
                && !self.package_namespace_exists(Interpreter::strip_pseudo_packages(name))
                && !self.export_namespace_exists(name)
                // A `package`/`module` the name itself declares (`module A::b`
                // in a module file, read from a sub of that file, whose frame
                // carries none of the package's `our` members).
                && !self.is_declared_package(name)
                // A member of a lexical package, under its storage name (#17477).
                && self
                    .resolve_package_alias_prefix(name)
                    .is_none_or(|real| self.lexical_package_member(&real).is_none())
                // `UNIT::errno` / `MY::errno` naming a lexical class of that
                // compunit: the pseudo-package selects the scope, the bare
                // name is the type.
                && !(Interpreter::strip_pseudo_packages(name) != name
                    && (self.has_type(Interpreter::strip_pseudo_packages(name))
                        || self.pseudo_scoped_type(name).is_some()))
            {
                // `OUR::x` reads the running package's stash, where a name it
                // does not hold is an undefined element.
                if pkg_prefix == "OUR" {
                    self.stack.push(Value::package(crate::symbol::wk::any()));
                    return Ok(());
                }
                // The last segment starts with lowercase, indicating a qualified
                // function/sub call (e.g. `Our::Package::pkg`). If the prefix
                // package and function are not known, throw an error like raku does.
                return Err(RuntimeError::new(format!(
                    "Could not find symbol '&{}' in '{}'",
                    last_seg,
                    crate::runtime::lexical_package_keys::written_package_name(pkg_prefix),
                )));
            } else {
                // Strip pseudo-package prefixes (OUR::, GLOBAL::, MY::, etc.)
                // and resolve to the bare type name if it exists.
                let bare = Interpreter::strip_pseudo_packages(name);
                // A lexical class of the compunit is bound under its bare name
                // to its (mangled) storage name: that is the type `UNIT::name`
                // / `MY::name` denotes.
                if let Some(lexical_type) = self.pseudo_scoped_type(name) {
                    lexical_type
                } else if bare != name
                    && (self.has_type(bare)
                        || Self::is_builtin_type(bare)
                        || crate::vm::vm_value_helpers::is_type_with_smiley(bare, self)
                        || self.package_namespace_exists(bare))
                {
                    Value::package(Symbol::intern(self.resolve_core_type_alias(bare)))
                } else if self.types.is_known_package(name)
                    || self.has_type(name)
                    || self.export_namespace_exists(name)
                    || Self::is_builtin_type(name)
                    || crate::core_type_names::contains(name)
                    // `Proc::Async::Pipe:D`: a core type with a definedness smiley.
                    || crate::core_type_names::contains(
                        crate::runtime::types::strip_type_smiley(name).0,
                    )
                    || crate::rakuast::is_registered_type_object(
                        crate::runtime::types::strip_type_smiley(name).0,
                    )
                {
                    Value::package(Symbol::intern(name))
                // `Pk::E` where `Pk` is a lexical package or class bound to its
                // declaration's storage name (`Pk\0<id>`, #17477): the nested
                // type lives under that name.
                } else if let Some(real) = self.resolve_package_alias_prefix(name)
                    && let Some(found) = self.lexical_package_member(&real)
                {
                    found
                // `Packet::Sub::Inner` where `Packet::Sub` is the short name a
                // `use` of a module's `our class Packet::Sub` installed: the
                // class's stash carries its nested type under the real name
                // (`M::Packet::Sub::Inner`), as it does in rakudo, whose
                // GLOBAL merge exposes the whole `Packet::` stash.
                } else if let Some(nested) = self.nested_type_via_package_binding(pkg, sym) {
                    nested
                // `Debug::WARN` read in a routine of `unit module M` whose
                // `class Debug` declares the enum: `Debug` is the short name
                // of `M::Debug`, which a caller in another unit does not bind,
                // so the member is read under the real name (#20504).
                } else if let Some(real) = self
                    .resolve_package_alias_prefix(name)
                    .or_else(|| self.qualified_via_current_package(name))
                    && real != name
                    && let Some(found) = self.bare_word_value_under(&real, compiled_fns, route)
                {
                    found
                // `MY::ENOENT`: the pseudo-package selects the scope, the bare
                // name is a term the scope holds (an enum value or constant a
                // `use` imported), read as the bare word is (#16562).
                } else if bare != name
                    && let Some(term) = self.imported_term(bare)
                {
                    term
                // `M::Nested::In` through a package a stash binding placed.
                } else if let Some(found) = self.stash_bound_member(bare) {
                    found
                // `Foo::Mine` after `class Foo::Mine::Boom`: an intermediate
                // package of a declared name is a namespace with members,
                // as rakudo's stub for it is (#21572).
                } else if self.package_namespace_exists(bare) {
                    Value::package(Symbol::intern(bare))
                } else {
                    return Err(self.types.no_such_qualified_symbol(pkg, sym));
                }
            }
        } else if name.chars().count() == 1 && !self.types.is_name_suppressed(name) {
            // A suppressed name is excluded so a one-letter out-of-scope lexical
            // class (`{ my class B { } }; B.new`) reaches the undeclared-name
            // error below instead of degrading to the bareword string "B".
            // Its `our`-variable case is covered by the shared branch further on.
            if self.has_our_term(name)
                && let Some(our_val) = self.get_our_var(name)
            {
                // Single-character `our`-scoped constant declared in an inner
                // block (see the multi-char case below for rationale).
                our_val
            } else if let Some(pkg_val) = self.package_chain_var_fallback(Symbol::intern(name)) {
                // Same package-qualified fallback as the multi-char case below
                // (see its comment) — a single-character sigilless `constant`
                // inside a non-unit `module`/`package` hits this branch first
                // and has its own complete else-chain, so it needs the same
                // fallback repeated here.
                pkg_val
            } else if let Some(global) = self.bare_global_symbol(name) {
                // `B` of `class B::C {}`: the package rakudo vivifies, which
                // the GLOBAL stash (or a loaded module's merge) holds, as the
                // longer names below find it (#21601).
                global
            } else if over_scalar {
                // As for a longer name below: `$c` is not the term `c` (#24732).
                return Err(bare_name_of_a_scalar(name, self.cur_source_line));
            } else {
                Value::str(name.to_string())
            }
        } else if name == "self" {
            // `self` used outside of a method context
            let mut err = RuntimeError::new("'self' used where no object is available".to_string());
            let mut attrs = std::collections::HashMap::new();
            attrs.insert(
                "message".to_string(),
                Value::str("'self' used where no object is available".to_string()),
            );
            err.exception = Some(Box::new(Value::make_instance(
                crate::sym!("X::Syntax::Self::WithoutObject"),
                attrs,
            )));
            return Err(err);
        } else if self.has_our_term(name)
            && let Some(our_val) = self.get_our_var(name)
        {
            // `our`-scoped constants (and `our` variables) declared in an inner
            // block survive block-scope restoration in the package store
            // (`our_vars`) even though the lexical env entry was discarded.
            // Resolve the bare word to that persisted package value rather than
            // treating it as an undeclared bareword string.
            our_val
        } else if let Some(pkg_val) = self.package_chain_var_fallback(Symbol::intern(name)) {
            // A sigilless `constant \NAME` (or other `our`-scoped bareword)
            // declared directly inside a non-unit `module`/`package` block: its
            // value is stored under the package-qualified key (e.g. `RSV::EOR`),
            // but a nested `sub`'s body never learns that qualification at
            // compile time — `Expr::BareWord`'s resolution only sees bare/
            // enclosing-scope sigilless bindings (`compiler/expr.rs`), not
            // `constant_vars_in_scope`, which isn't propagated across the fresh
            // `Compiler` a named sub's body compiles under. This is the same
            // package-chain walk `GetGlobal` already applies for a qualified
            // *sigiled* variable read (`package_chain_var_fallback`); reusing
            // it for a bareword closes that gap without any compiler change,
            // and without shadowing anything — every more specific resolution
            // above (types, enums, functions, an unqualified `our`-var) already
            // had first refusal.
            pkg_val
        } else if name != "IterationEnd"
            // The core sentinel is found in CORE before GLOBAL is consulted, so
            // it never asks GLOBAL: that probe assembles the whole GLOBAL stash
            // (every env key, routine and class), ~1 ms with Red loaded, and
            // `IterationEnd` is read on every `pull-one`.
            && let Some(global_val) =
                Self::stash_lookup_term(&self.package_stash_value("GLOBAL"), name)
        {
            // `GLOBAL::<Name> := Name` published the symbol to every scope,
            // including code that never imported the module declaring it.
            global_val
        } else if let Some(head) = self.module.module_vivified_head_package(name) {
            // `Aa` after `use Aa::V`: the head package of a compound name a
            // loaded module declared (#21601).
            head
        } else if let Some(module_val) = self.module_scope_lexical(name) {
            // A `constant` (or sigilless declaration) the running routine's own
            // module made in its file scope. A module body executes in the env of
            // whatever frame loaded it, so that binding is gone once the frame is
            // (a `require` inside a method); `module_scope_lexicals` keeps it attached
            // to the module instead. Last resort, after every live-env route.
            module_val
        } else if let code = loan_env!(self, resolve_code_var(name))
            && matches!(
                code.view(),
                ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
            )
        {
            // A sub of the running routine's module, called as a bare term
            // before its declaration (`END { done-testing }` above `sub
            // done-testing`, Testo): the module's file-scope frame is gone
            // when its `END` runs, so the term is its `&name`, resolved as a
            // `&name` read there is.
            self.vm_call_on_value(code, Vec::new(), Some(compiled_fns))?
        } else if self.types.is_name_suppressed(name)
            && let Some(target) = self.package_type_alias(name)
        {
            // The suppressed name is another class's nested type; the running
            // code's own file imported a type of that name (#23078).
            Value::package(Symbol::intern(&target))
        } else if self.types.is_name_suppressed(name) {
            // Nothing in scope resolved the name and it is the short name of a
            // type private to some class body — raku reports that as undeclared
            // rather than degrading it to a bareword string.
            //
            // This check is deliberately LAST. Suppression means "this short name
            // is not visible as a *type* out here", not "poison the name for every
            // kind of symbol": a later declaration in an inner scope — an enum
            // member, a sub, a constant — must still win. Checking it early made
            // `my enum Expecting <StatusLine Header Body>` unusable in any program
            // that had loaded `Cro::HTTP::Header` (whose body declares
            // `my grammar Header`).
            return Err(RuntimeError::new(format!(
                "X::Undeclared::Symbols: Undeclared routine:\n    {} used at line 1",
                name,
            )));
        } else if self.types.class_body_enum_keys.contains(name) {
            // The key of an enum a class body declared, read outside that body
            // with nothing else in scope by its name (#11719). Checked after
            // every live route, like the suppression above, so any later
            // declaration of the name still wins.
            return Err(RuntimeError::new(format!(
                "X::Undeclared::Symbols: Undeclared routine:\n    {} used at line 1",
                name,
            )));
        } else if name == "IterationEnd" {
            // The singleton sentinel, so `nqp::eqaddr($it.pull-one,
            // IterationEnd)` sees the same object `pull-one` returned (#9333).
            Value::iteration_end()
        } else if let Some(value) = Self::builtin_enum_variant_value(name) {
            // A variant of a core enum (`Same`, `Kept`, `SIGINT`), when the
            // frame's env does not carry it (a module routine's `EVAL`).
            value
        } else if over_scalar {
            // The bare word only spells a `$`-scalar of this scope, and `$bar`
            // is not the term `bar` (#11898): rakudo's "Undeclared routine".
            return Err(bare_name_of_a_scalar(name, self.cur_source_line));
        } else {
            Value::str(name.to_string())
        };
        // Auto-deref ContainerRef for stack use (mirrors GetGlobal/GetOurVar):
        // several branches above resolve to an `our`-scoped value via
        // `get_our_var`, which can now return a shared cell for a plain
        // scalar `our` (`OpCode::DeclareOurScalar`).
        let val = val.into_deref();
        self.stack.push(val);
        Ok(())
    }

    /// The value a bareword takes from the running routine's OWN compunit
    /// scope, or `None` when the name is not one of that module's file-scope
    /// symbols (#7960).
    ///
    /// Three sources, with deliberately different strengths — see the inline
    /// comments for which is which and why. The split is the whole point of the
    /// fix: two of them live in namespaces a lexical cannot occupy and so may
    /// answer unconditionally, while the third is keyed by bare name and may
    /// answer only when `env` holds no real binding.
    ///
    /// All are gated on the running routine belonging to a unit compunit, the
    /// same `lexical_package` guard `get_env_with_main_alias_sym` uses for the
    /// variable-read twin of this redirect. Outside such a routine the env key
    /// IS the right scope and nothing here applies — in particular this leaves
    /// the MAINLINE collision (`my $c` beside an imported `constant c`, both in
    /// `env` under the one key) exactly as it was: that one needs a storage
    /// namespace of the kind #7914 gave enum keys, not a precedence change.
    /// The type the running package (or an enclosing one) declares under
    /// `name`, when `name` would otherwise read a bare enum member whose enum
    /// lives outside that package chain -- see the caller in
    /// [`Self::push_bare_word_value_in`]. `None` in GLOBAL and whenever no such
    /// enum member is in scope, so an ordinary bareword pays one probe.
    // Cost: O(p), p = enclosing packages of the running one.
    fn own_package_type_over_foreign_enum(&self, name: &str) -> Option<Value> {
        if self.current_package_is_global() {
            return None;
        }
        let enum_val = self.enum_bare_value(name)?;
        let ValueView::Enum { enum_type, .. } = enum_val.view() else {
            return None;
        };
        let own = self.resolve_type_in_current_package(name)?;
        let own_sym = Symbol::intern(&own);
        let own_pkg = crate::qualified::package_parent(own_sym)?;
        // An enum declared in the same package chain is the module's own
        // member: leave it to the enum branch.
        let enum_pkg = crate::qualified::package_parent(enum_type);
        if enum_pkg.is_some_and(|p| {
            crate::qualified::package_ancestors(own_pkg).any(|a| a == p) || p == own_pkg
        }) {
            return None;
        }
        Some(Value::package(own_sym))
    }

    /// Whether `name` is a type of the setting in the running code, although the
    /// env binds an enum key of that name: one that the code that loads or
    /// calls the running module imported or declared. A key of an enum of the
    /// module's own file is answered before this (`enum_key_of_written_word`),
    /// and one the module imported is recorded with the file's imports.
    /// `foreign_unit` as for [`Self::push_bare_word_value_in`].
    // Cost: O(1) where no enum was declared or `name` is no such type; else
    // O(|name| + p + d + i), p = packages the running code could belong to,
    // d = the units around it, i = the imports of the module that loads.
    fn core_type_over_foreign_enum(
        &self,
        name: &str,
        name_sym: Symbol,
        foreign_unit: bool,
    ) -> bool {
        let loading = !self.module.module_load_stack.is_empty();
        if !(foreign_unit || loading)
            || !crate::runtime::enum_bare_names::enum_bare_keys_in_use()
            || !Self::is_builtin_type(name)
        {
            return false;
        }
        let key = Symbol::intern(&crate::runtime::enum_bare_names::enum_bare_key(name));
        if self.enum_bare_value(name).is_some() {
            return self.env_key_is_importers(key, loading);
        }
        // An import can bind the key as a term.
        let term = crate::runtime::term_names::term_key_sym(name_sym);
        self.term_value(name)
            .is_some_and(|bound| matches!(bound.view(), ValueView::Enum { .. }))
            && (loading || self.env().overlay_get_sym(term).is_none())
            && self.env_key_is_importers(term, loading)
    }

    /// Whether the env's binding under `key` is not one that the running
    /// module imported. `loading`: a module loads.
    // Cost: O(p + d + i), as `core_type_over_foreign_enum`.
    fn env_key_is_importers(&self, key: Symbol, loading: bool) -> bool {
        let module = &self.module;
        if !loading {
            return !self.env_key_imported_here(key)
                && key
                    .with_str(|key| self.module_imported_lexical(key))
                    .is_none();
        }
        if module.unit_env_imports.contains_key(&key) {
            return !self.env_key_imported_by_running_file(key);
        }
        // An import that the record does not list is in the logs of the load.
        let logged = key.with_str(|key| {
            module
                .module_imported_names
                .iter()
                .any(|(name, ..)| name == key)
                || self.module_imported_lexical(key).is_some()
        });
        !logged
            && !module
                .parse_time_import_overlay
                .iter()
                .any(|(name, _)| *name == key)
    }

    /// The constant that the running package, or one around it, imported as
    /// `name`, when `name` would otherwise read a key of an enum that the
    /// package does not declare: the program's, seen through the caller's env.
    /// So is a term of the running frame, where the key is of no such frame.
    /// The twin of [`Self::own_package_type_over_foreign_enum`].
    // Cost: O(1) where no package imported a term of the name; else O(p), p =
    // packages the running routine could belong to.
    fn own_package_term_over_foreign_enum(&self, name: &str, name_sym: Symbol) -> Option<Value> {
        let key = crate::runtime::term_names::term_key_sym(name_sym);
        if let Some(own) = self.env().overlay_get_sym(key)
            && crate::runtime::enum_bare_names::enum_bare_keys_in_use()
            && !is_decl_seed(own)
            && !crate::qualified::is_qualified(name_sym)
        {
            let enum_key = Symbol::intern(&crate::runtime::enum_bare_names::enum_bare_key(name));
            if self.regex_code_binds(key)
                || self.env().overlay_get_sym(enum_key).is_none()
                    && !self.is_term_around_own_enum(key, own)
            {
                return Some(own.clone());
            }
        }
        if self.module.module_imported_lexical_names.is_empty()
            || crate::qualified::is_qualified(name_sym)
        {
            return None;
        }
        let term = key.with_str(|key| {
            let names = &self.module.module_imported_lexical_names;
            let origin = self.lookup_in_running_package(names, key)?;
            (*origin == NameOrigin::Import)
                .then(|| self.module_scope_lexical(key))
                .flatten()
        })?;
        let enum_val = self.enum_bare_value(name)?;
        let ValueView::Enum { enum_type, .. } = enum_val.view() else {
            return None;
        };
        // An enum of a package is that package's, which the branch of its
        // members answers; one in a routine or block is nearer than the import.
        crate::qualified::package_parent(enum_type)
            .is_none()
            .then_some(term)
    }

    /// The list of the variables of routines and blocks around the literal of a
    /// regex, where the running code is that of the regex or a block in it. Not
    /// for an `EVAL` in it, which sees the variables of the code itself.
    // Cost: O(d), d = env tiers, in the code of a regex; else O(1).
    fn regex_own_names(&self) -> Option<&str> {
        if !self.regex_state.in_regex_code_block {
            return None;
        }
        let in_block = self.running_code().is_some_and(|code| !code.is_routine)
            && !self.at_eval_unit_top_level();
        let held = |key| match self.env().overlay_get_sym(key) {
            Some(value) => Some(value),
            None if in_block => self.env().get_sym(key),
            None => None,
        };
        match held(Self::regex_own_names_key()) {
            Some(names) => names.as_str(),
            // The code of a rule around which there is no routine.
            None => held(Self::regex_package_key()).map(|_| ""),
        }
    }

    /// Whether the running code is that of a regex whose literal is in the scope
    /// of a routine's or block's own variable `key`.
    // Cost: O(1) outside the code of a regex; else O(n), n = the length of the
    // list of such variables.
    fn regex_code_binds(&self, key: Symbol) -> bool {
        self.regex_own_names().is_some_and(|names| {
            let mut names = names.split(' ');
            names.any(|name| name.trim_start_matches('=') == key.as_str())
        })
    }

    /// Whether `term`, a term of the running frame which no routine or block of
    /// the running code declares, comes from farther out than an enum with that
    /// key: a package around the code declares the enum, and none inside that
    /// package has a term of the name. The code of a regex sees such terms, the
    /// file's or those of the frame that matches.
    // Cost: O(1) where no module declares the term; else O(p), p = packages
    // the running routine could belong to.
    fn is_term_around_own_enum(&self, key: Symbol, term: &Value) -> bool {
        // In other code, only the file's own container is known as a copy. What
        // the frame bound itself (a parameter, a `my \KV`) is not, also when it
        // holds the same value.
        let copied = || {
            let file = key.with_str(|key| self.module_scope_lexical(key));
            term.is_container_ref() && file.is_some_and(|file| file.same_binding(term))
        };
        (self.regex_own_names().is_some() || copied()) && self.enum_key_around_code(key).is_some()
    }

    /// The enum key that the bare word of the term `key` names in the running
    /// code, where a package around it declares the enum and neither that package
    /// nor one inside it has a term of the name.
    // Cost: O(1) where no enum is declared or `key` is no term; else O(p), p =
    // packages the running routine could belong to.
    pub(crate) fn enum_key_around_code(&self, key: Symbol) -> Option<Value> {
        if !crate::runtime::enum_bare_names::enum_bare_keys_in_use() {
            return None;
        }
        let enum_val = key.with_str(|key| {
            self.enum_bare_value(key.strip_prefix(crate::term_names::TERM_PREFIX)?)
        })?;
        let ValueView::Enum { enum_type, .. } = enum_val.view() else {
            return None;
        };
        let home = crate::qualified::package_parent(enum_type)?;
        // An enum of a block counts as its package's. Beside a term of the
        // package, it is such a block's, which has ended.
        let mut around = false;
        let hidden = self
            .running_package_candidates()
            .into_iter()
            .flatten()
            .any(|own| {
                let own: Vec<Symbol> =
                    crate::qualified::package_ancestors(Symbol::intern(own)).collect();
                let Some(home_at) = own.iter().position(|package| *package == home) else {
                    return false;
                };
                around = true;
                own[..=home_at]
                    .iter()
                    .any(|package| self.package_has_term(*package, key))
            });
        if !around {
            return None;
        }
        (!hidden).then_some(enum_val)
    }

    /// Whether the body of `package` itself declares or imports the term `key`.
    // Cost: O(1) expected, three probes.
    fn package_has_term(&self, package: Symbol, key: Symbol) -> bool {
        key.with_str(|name| {
            let imported = self
                .module
                .module_imported_lexical_names
                .get(package.as_str());
            let imported = imported.and_then(|names| names.get(name));
            imported == Some(&NameOrigin::Import)
        }) || {
            let held = self.lexicals.package_lexicals.read();
            key.with_str(|name| {
                held.get(package.as_str())
                    .is_some_and(|names| names.get(name).is_some())
            })
        } || self
            .get_our_var_sym(crate::qualified::qualified_var(package, key))
            .is_some()
    }

    /// The type the running package (or an enclosing one) declares under
    /// `name`, when `name` would otherwise read a sigil-less term the running
    /// code did not bind -- one inherited from the scope that loaded or called
    /// the module (#13628). The twin of
    /// [`Self::own_package_type_over_foreign_enum`]. Its caller sits below
    /// the live-frame term and the running module's own file-scope symbols,
    /// so those keep outranking the type. `None` in GLOBAL.
    // Cost: O(p), p = enclosing packages of the running one.
    fn own_package_type_over_foreign_term(&self, name: &str, name_sym: Symbol) -> Option<Value> {
        if self.current_package_is_global() || crate::qualified::is_qualified(name_sym) {
            return None;
        }
        // A term the running code imported is its own binding.
        let term_key = crate::runtime::term_names::term_key_sym(name_sym);
        if self.env_key_imported_here(term_key) || self.env_key_imported_here(name_sym) {
            return None;
        }
        let own = self.resolve_type_in_current_package(name)?;
        Some(Value::package(Symbol::intern(&own)))
    }

    fn running_module_bareword(&self, name: &str) -> Option<Value> {
        // A count kept by `RoutineStack`, not a walk of it: this gate opens
        // every bareword read, and the walk grew with nesting depth on a path
        // that runs per name (#8918).
        if !self.any_lexical_package_frame() {
            return None;
        }
        // Two namespaces a lexical of the loading scope can never occupy, so
        // nothing is displaced by letting them answer first:
        //
        // - `module_imported_lexical`, whose contract already is "an imported
        //   alias must beat the caller's same-named env entry";
        // - the package-qualified `our` store, where a module's own file-scope
        //   `constant` lives (`ModuleScopeSymbolUser::mss-own`). Its key
        //   carries a `::`, which no lexical name can.
        //
        // Both must be unconditional rather than gated on the env entry being
        // a placeholder: the caller's REAL value does reach the module's env —
        // on the second call of the same routine, and on the first as soon as
        // an unrelated `use` has run in between — so a placeholder-only rule
        // fixes one call and leaves the next one wrong.
        // An enum key the module imported lives in the enum-key namespace of
        // the module tables (#7914), where a same-named `$`-scalar read cannot
        // reach it (#14255).
        if crate::runtime::enum_bare_names::enum_bare_keys_in_use()
            && !name.starts_with(['$', '@', '%', '&'])
            && let Some(v) =
                self.module_imported_lexical(&crate::runtime::enum_bare_names::enum_bare_key(name))
        {
            return Some(v);
        }
        if let Some(v) = self.module_imported_lexical(name) {
            return Some(v);
        }
        if let Some(v) = self.running_package_our_var(name) {
            return Some(v);
        }
        // The module's own (or imported) sigil-less constant, keyed in the
        // module tables by its term key (#9962). Like the two probes above it
        // cannot be a lexical of the loading scope's routine: a routine's own
        // constant is read from its local slot and never reaches here.
        if !name.starts_with(['$', '@', '%', '&'])
            && !crate::qualified::is_qualified(crate::symbol::Symbol::intern(name))
        {
            let key = crate::runtime::term_names::term_key(name);
            if let Some(v) = self
                .module_imported_lexical(&key)
                .or_else(|| self.module_scope_lexical(&key))
            {
                return Some(v);
            }
        }
        // `module_scope_lexicals` is keyed by BARE name, so it CAN collide with
        // a captured local of the module's own routine — and such a local must
        // win ("a captured local in an anonymous block must beat the module's
        // own `our $name`", `module_imported_lexical`'s doc). Let it answer
        // only when `env` holds nothing for the name, or holds nothing but the
        // decl-seed placeholder a `my $x` leaves behind; a real value means a
        // real binding, and that binding keeps the name.
        let env_entry_is_placeholder = match self.env().get(name).map(Value::view) {
            None => true,
            Some(ValueView::Nil) => true,
            Some(ValueView::Package(pkg)) => pkg.as_str() == "Any" && name != "Any",
            Some(_) => false,
        };
        if !env_entry_is_placeholder {
            return None;
        }
        if crate::runtime::enum_bare_names::enum_bare_keys_in_use()
            && !name.starts_with(['$', '@', '%', '&'])
            && let Some(v) =
                self.module_scope_lexical(&crate::runtime::enum_bare_names::enum_bare_key(name))
        {
            return Some(v.clone());
        }
        self.module_scope_lexical(name)
    }

    /// The package-qualified `our`-store entry for a bare `name`, looked up
    /// from every package the running routine could belong to
    /// ([`Interpreter::running_package_candidates`]), each walked up its `::`
    /// chain.
    ///
    /// This is the `our`-store half of what `package_chain_var_fallback`
    /// already does further down the bareword chain, minus its
    /// `package_lexicals` probe (bare-keyed, so subject to the same
    /// captured-local collision as `module_scope_lexicals`) and minus its
    /// anchor on `current_package` — which is GLOBAL while a method body runs,
    /// so the plain entry point declines for exactly the methods that need it.
    fn running_package_our_var(&self, name: &str) -> Option<Value> {
        if name.is_empty() {
            return None;
        }
        // Every question below is decided by TEXT the source fixed once: is
        // the name qualified, is a package the no-package case, is it a
        // routine-scope mangled name, and what is `<pkg>::<name>` spelled as.
        // Building the candidate with `format!` per level made this function's
        // caller 1.54% of a `JSON::Fast` decode with another 0.77% of the
        // program in `format!` (#8899).
        let name_sym = crate::symbol::Symbol::intern(name);
        if crate::qualified::is_qualified(name_sym) {
            return None;
        }
        for candidate in self.running_package_candidates().into_iter().flatten() {
            let candidate_sym = crate::symbol::Symbol::intern(candidate);
            // The scopes the package was really declared in: a compound-named
            // `class N::DateTime` at file scope does not see `module N`'s
            // `our constant DateTime` (NepaliDateTime, #22966).
            for pkg in self.types.package_lookup_scopes(candidate_sym) {
                if crate::qualified::is_global_package(pkg)
                    || crate::qualified::is_routine_scoped_package(pkg)
                {
                    continue;
                }
                let key = crate::qualified::qualified(pkg, name_sym);
                // The bare word is not the package's `our $x`.
                let table = self.lexicals.our_table();
                if let Some(term) = table.package_term(key)
                    && !table
                        .package_term_key(key)
                        .is_some_and(|key| table.is_repeated_term(key))
                {
                    return Some(term.clone());
                }
                if table.is_scalar_key(key) {
                    continue;
                }
                if let Some(v) = self.get_our_var(key.as_str()) {
                    return Some(v.clone());
                }
            }
        }
        None
    }

    /// Whether `name` currently has a sigilless binding in scope (`my \x`,
    /// `-> \x { }`, `x := $y`). Such a binding shadows a same-named term
    /// constant (e.g. the imaginary unit `i`), unlike a same-named `$`-scalar.
    /// Detected via the `__mutsu_sigilless_readonly::`/`__mutsu_sigilless_alias::`
    /// markers the binding emits.
    fn has_sigilless_binding(&self, name: &str) -> bool {
        self.env()
            .contains_key_sym(crate::runtime::utils::sigilless_readonly_key(name))
            || self
                .env()
                .contains_key_sym(crate::runtime::utils::sigilless_alias_key(name))
    }

    /// Resolve a qualified name `Prefix::variant` where `Prefix` is a symbol
    /// (typically a `constant`/`my`/`our` declaration) bound to an enum type
    /// object, returning the corresponding enum variant value.
    ///
    /// For example, after `enum F::B <c d e>; my constant G = F::B;`, the name
    /// `G::c` resolves by mapping the prefix `G` to its package `F::B` and then
    /// looking up the already-registered variant under `F::B::c`.
    pub(super) fn resolve_qualified_enum_alias(&self, name: Symbol) -> Option<Value> {
        if name.as_str().starts_with(['$', '@', '%', '&']) {
            return None;
        }
        let (prefix, variant_sym) = crate::qualified::split_qualified(name)?;
        let (prefix, variant) = (prefix.as_str(), variant_sym.as_str());
        // The prefix must resolve through the lexical env to an enum type object.
        // The prefix is most often a `constant`, a term (#9962).
        // A module's `our constant Alias = Enum` lives in the module's package
        // symbols, not in the importer's env (#14174).
        let binding = self.type_name_binding(prefix).or_else(|| {
            self.toplevel_package_symbol(prefix)
                .or_else(|| self.get_our_var(prefix))
        });
        let Some(ValueView::Package(pkg)) = binding.as_ref().map(Value::view) else {
            return None;
        };
        let pkg_sym = pkg;
        let pkg = pkg_sym.as_str();
        // Avoid infinite identity: the prefix must alias a *different* package
        // (otherwise `F::B::c` would already have been found by direct lookup).
        if pkg == prefix {
            return None;
        }
        if !self.types.has_enum_variant(pkg, variant) {
            return None;
        }
        // The enum registration stores variants under `{enum_type}::{variant}`.
        let key = crate::qualified::qualified(pkg_sym, variant_sym).as_str();
        self.env()
            .get(key)
            .cloned()
            .or_else(|| self.toplevel_package_symbol(key))
    }

    /// Get a variable from an outer lexical scope.
    /// `depth` is the number of OUTER:: prefixes (1 = immediate outer, 2 = two levels up).
    /// Uses the `outer_scope_locals` stack which is populated by BlockScope operations.
    // Cost: O(1) amortized: a baked shadow slot, the chunk's name index, or the
    // captured env.
    pub(super) fn get_outer_var(
        &self,
        code: &CompiledCode,
        name: &str,
        depth: usize,
        slot: Option<u32>,
    ) -> Value {
        if depth == 0 {
            // Depth 0 names the CURRENT scope itself. `OUTER::` never emits this
            // (it steps at least one scope out), but `UNIT::` does when the unit
            // mainline has no enclosing block of its own — e.g. an `EVAL`'d unit
            // whose `$UNIT::x` sits in the same scope as its `my $x`. Read the
            // live current binding rather than yielding Nil.
            return self
                .get_env_with_main_alias(name)
                .unwrap_or(Value::NIL)
                .into_deref();
        }
        // §1.3 S14 (shadow slots only): the compiler baked the emit-point slot
        // of the binding visible `depth` scopes out (resolve_outer_var_slot).
        // With shadow slots each binding owns its slot, so the LIVE local value
        // IS the outer binding — no snapshot indexing, and no position search
        // (which picks the outermost same-named slot, wrong for depth < max).
        // Gated: the default build never bakes a meaningful slot for shadows
        // (declaration records are all `None`), and stays on the paths below.
        if crate::compiler::shadow_slots_active()
            && let Some(b) = slot
            && let Some(val) = self.locals.get(b as usize)
        {
            return val.clone();
        }
        let stack_len = self.outer_scope_locals.len();
        // Inline nested-block path: `outer_scope_locals` (runtime-saved slots)
        // reflects the lexical structure of nested bare blocks executed in place,
        // so it distinguishes multiple same-named `my $a` bindings by depth.
        //
        // Whether the target scope actually DECLARES `name` is not decided here:
        // `OUTER::` names exactly one scope (packages.rakudoc), and that is a
        // lexical, compile-time question, so `Compiler::emit_outer_var_access`
        // settles it and emits a Nil constant instead of this opcode when the
        // target scope does not declare the name. Re-deciding it here is not
        // possible anyway: this stack is only reset by `run()`, not by the fast
        // call paths, so inside a stored closure it still holds the CALLER's
        // blocks -- dynamic, not lexical. By the time a `GetOuterVar` executes,
        // the name is either declared in the target scope or the target lies
        // outside this frame (a separate compilation), which is what the captured
        // env below resolves.
        if stack_len > 0 && depth <= stack_len {
            let idx = stack_len - depth;
            let saved = &self.outer_scope_locals[idx];
            // The first slot named `name` that the saved scope covers, through
            // the chunk's name index (slots come back in slot order).
            if let Some(&slot) = code
                .local_slots_named(name)
                .iter()
                .find(|&&slot| (slot as usize) < saved.len())
            {
                return saved[slot as usize].clone();
            }
        }
        // Stored-closure path: when a closure is invoked later (after its defining
        // block has exited), `outer_scope_locals` no longer holds that block's
        // scope — the closure's *lexical* outer scope was captured into its `env`
        // at creation time (the flattened enclosing scope). OUTER:: is a lexical
        // construct, so resolve the name against the captured env rather than the
        // dynamic runtime stack. The flat capture holds every enclosing lexical,
        // so a depth>1 access reaches transitive outers too.
        //
        // Prefer the reserved `__mutsu_outer::<name>` snapshot: the running frame
        // may have overwritten the plain name (e.g. a bare `sub {...}` establishes
        // a fresh topic `$_ = Any`), but the snapshot preserves the captured
        // enclosing value that `$OUTER::` must see.
        if let Some(val) = self.env().get_sym(MetaNs::Outer.key_for_str(name)) {
            return val.clone();
        }
        if let Some(val) = self.env().get(name) {
            return val.clone();
        }
        Value::NIL
    }
}
