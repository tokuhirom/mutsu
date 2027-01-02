//! Compilation-unit scoping for routines whose registration is process-global.
//!
//! mutsu's routine registry is flat and keyed by `PACKAGE::name`, which models
//! Raku's lexical scoping well enough for ordinary declarations and imports: a
//! module's own routines register under its package, and an import alias is
//! installed for — and removed with — the scope that asked for it.
//!
//! A *prelude splice* fits neither shape. mutsu has no `NativeCall.rakumod`, so
//! its five helpers (`nativecast`, `nativesizeof`, `cglobal`,
//! `explicitly-manage`, `refresh`) are injected as an `our sub` prelude into
//! every compunit whose source mentions the module, and each registers under
//! `GLOBAL::` rather than under the host compunit's package — because a method
//! body running under *any* package has to reach it by bare name (see
//! `NATIVECALL_SUB_PRELUDES`). That makes the registration process-global, and
//! until GH #7612 it made the *visibility* process-global too: once any compunit anywhere had pulled the prelude in, `&nativecast`
//! resolved from every scope in the process, including a script that merely
//! `use`d such a module two levels up. Rakudo leaves the name undeclared there.
//!
//! This module keeps the registration global and makes the visibility lexical:
//! the splice records which compunits it went into, and routine resolution asks
//! which compunit is executing.

use super::*;
use crate::symbol::Symbol;

impl Interpreter {
    /// `Symbol` form of [`Self::executing_source_file`], normalized so that
    /// "the main script" is always [`crate::runtime::main_unit`] rather than
    /// `None` or the program path.
    ///
    /// Allocation-free (the `String` variant resolves the interned path), which
    /// matters because the prelude-visibility gate that reads it sits on the
    /// routine-resolution path.
    pub(crate) fn executing_unit_sym(&self) -> Symbol {
        // Regex code runs as the compunit its literal was written in.
        if let Some(unit) = crate::runtime::regex::regex_helpers::defining_unit() {
            return unit;
        }
        // A lazy `.map`/`.grep` callback that another unit's routine pulls runs
        // with no frame of its own: its declaring unit is the one executing.
        if let Some((unit, depth)) = self.lexicals.candidate_scope_unit
            && depth == self.routine_stack.len()
        {
            return unit;
        }
        for frame in self.routine_stack.iter().rev() {
            match frame.def_file {
                Some(file) => return self.io.unit_of_source_sym(Some(file)),
                None if frame.is_block => continue,
                None => break,
            }
        }
        self.io.unit_of_source_sym(self.current_source_file_sym())
    }

    /// The unit a routine *declared* in `file` belongs to. Mirrors
    /// [`Self::executing_unit_sym`]'s normalization so the two agree on the
    /// main script.
    pub(crate) fn declaring_unit_sym(&self) -> Symbol {
        self.io.unit_of_source_sym(self.current_source_file_sym())
    }



    /// Install `file` as the ambient `?FILE`, and its compunit as
    /// `current_unit`, handing back what to restore.
    ///
    /// `?FILE` is the dynamically-scoped "unit being compiled/loaded" marker
    /// that [`Self::current_source_file`] reads, and every declaration
    /// registered under it records it as its own `source_file`. A role's
    /// deferred body is re-run at each composition, from the composing scope,
    /// so it has to be re-established there (see [`crate::runtime::RoleDef`]'s
    /// `decl_file`). `current_unit` moves with it: a `use` in the body imports
    /// into the role's compunit, not the composer's (#9944). Returns `None` --
    /// meaning "nothing to restore" -- when `file` is `None`, so a caller with
    /// no recorded file is a no-op.
    ///
    /// The body also counts as running in that compunit's mainline
    /// (`module_loading_unit_stack`): it runs under whatever routine frames
    /// the composer has on the stack, and a `sub` it declares must record the
    /// role's file, not the innermost frame's (#12895: a role composed from an
    /// `EVAL` inside a sub registered its `sub det` as declared in the
    /// caller's file, so `det` could not see the role module's imports).
    // Cost: O(|file|) (one intern), plus [`Self::enter_source_file_sym`].
    pub(crate) fn enter_source_file(
        &mut self,
        file: Option<&str>,
    ) -> Option<(Option<Value>, Symbol)> {
        Some(self.enter_source_file_sym(Symbol::intern(file?)))
    }

    /// [`Self::enter_source_file`] for a caller that holds the path as a
    /// `Symbol` (a `gather`'s defining unit, pulled once per element).
    /// `?FILE` is left alone when it already names that compunit: the file
    /// itself (a nested `gather` pulled under its module's outer pull), or,
    /// for the main script's unit, the program path. The env write is the
    /// costly part of a pull. (`current_unit` alone does not say so: a
    /// routine call moves it without touching `?FILE`.)
    // Cost: O(|file|) to compare, plus O(|file|) for a new `Str` value when
    // `?FILE` names another compunit.
    pub(crate) fn enter_source_file_sym(&mut self, file: Symbol) -> (Option<Value>, Symbol) {
        let key = crate::symbol::wk::file();
        let saved = self.env.get_sym(key).cloned();
        let unit = self.io.unit_of_source_sym(Some(file));
        let program = (unit == crate::runtime::main_unit())
            .then_some(self.io.program_path_sym)
            .flatten();
        let in_place = saved.as_ref().and_then(Value::as_str).is_some_and(|cur| {
            file.with_str(|f| f == cur) || program.is_some_and(|p| p.with_str(|p| p == cur))
        });
        if !in_place {
            self.env
                .insert_sym(key, Value::str(file.with_str(str::to_string)));
        }
        let saved_unit = std::mem::replace(&mut self.current_unit, unit);
        let depth = self.routine_stack.len();
        self.module.module_loading_unit_stack.push((unit, depth));
        (saved, saved_unit)
    }

    /// Undo an [`Self::enter_source_file`].
    // Cost: O(1).
    pub(crate) fn leave_source_file(&mut self, saved: Option<(Option<Value>, Symbol)>) {
        let Some((saved, saved_unit)) = saved else {
            return;
        };
        self.module.module_loading_unit_stack.pop();
        self.current_unit = saved_unit;
        let key = crate::symbol::wk::file();
        match saved {
            // Still in place unless the body moved it (an `enter` from the
            // same file left it alone).
            Some(prev) => {
                if self.env.get_sym(key) != Some(&prev) {
                    self.env.insert_sym(key, prev);
                }
            }
            None => {
                self.env.remove_sym(key);
            }
        }
    }


    /// Whether a routine registered under `key` is visible to the code that is
    /// running right now.
    ///
    /// Only prelude splices (`prelude_registered_functions`) are ever hidden:
    /// they register process-globally under `GLOBAL::` so that a method body
    /// under any package can call them, but rakudo exports them from
    /// `NativeCall.rakumod`, so a compunit that never mentioned NativeCall must
    /// not see them. `use`ing a module that itself uses NativeCall therefore
    /// must not make `&nativecast` resolvable in the using scope (GH #7612).
    ///
    /// Every other key answers `true` without touching the map, and the whole
    /// check short-circuits on the (overwhelmingly common) empty prelude set.
    pub(crate) fn prelude_visible_here(&self, key: Symbol) -> bool {
        if self.module.world.prelude_registered_functions.read().is_empty()
            || !self.module.world.prelude_registered_functions.read().contains(&key)
        {
            return true;
        }
        match self.module.world.prelude_declaring_units.read().get(&key) {
            // No provenance recorded (a thread clone that predates the splice,
            // a synthetic registration): stay permissive rather than hide a
            // helper the running code legitimately declared.
            None => true,
            // Two anchors, because neither covers the other. `?FILE` (via
            // `executing_unit_sym`) is the only one that is right while a
            // module's MAINLINE runs -- `current_unit` is not switched around
            // `load_module`'s `run_block`, so it still names whoever triggered
            // the load. `current_unit` is the only one that names an EVAL unit
            // whose `?FILE` a nested frame has since moved on from. Both walk
            // the EVAL parent chain, since `EVAL` compiles in its caller's
            // lexical scope.
            Some(units) => {
                self.unit_chain_contains(self.executing_unit_sym(), units)
                    || self.unit_chain_contains(self.current_unit, units)
            }
        }
    }

    /// [`Self::executing_unit_sym`], corrected for code running directly in a
    /// module's own top-level mainline (`load_module_inner`'s `run_block`)
    /// while an unrelated routine call is still on `routine_stack` — see
    /// `module_loading_unit_stack`'s doc comment for why that accessor alone
    /// gets this wrong. `routine_stack.len()` unchanged since the innermost
    /// still-loading module's mainline started means nothing has been
    /// CALLED since, so that module IS what's running; a change means a
    /// routine call happened, and `executing_unit_sym`'s normal
    /// frame-based answer (now reflecting that call) is correct instead.
    pub(crate) fn executing_unit_sym_for_module_load(&self) -> Symbol {
        if let Some(&(unit, depth_at_push)) = self.module.module_loading_unit_stack.last()
            && self.routine_stack.len() == depth_at_push
        {
            return unit;
        }
        self.executing_unit_sym()
    }

    /// Whether a package-qualified name (`Pkg::name`) written in source is
    /// visible from the code that is running right now (#7797).
    ///
    /// mutsu's package symbols (`our`-scoped constants/vars, classes, roles,
    /// enums) live in process-global stores keyed by their qualified name,
    /// with no notion of who may see an entry. Rakudo instead installs a
    /// `use`d package into the importing compunit's `MY::`, so a compunit
    /// that never `use`d `Pkg` — even one that reaches it transitively,
    /// through a module it DID `use` — has no path to `Pkg::anything` at
    /// all. This reconstructs that rule on top of the flat stores:
    /// `package_declaring_units` says which compunit a top-level package
    /// belongs to, and `compunit_visible_packages` says which packages a
    /// given compunit earned visibility to by `use`/`need`/`require`ing
    /// them directly (see `Interpreter::load_module_inner`).
    ///
    /// A name with no `::` is not this gate's concern (the three earlier
    /// visibility slices — #7743, #7764, #7791 — already handle a *bare*
    /// name). A `::`-name with no registered ancestor prefix at all (nothing
    /// ever `use`d it into `package_declaring_units`) is left permissive:
    /// that covers a same-compunit `package Foo { }` block and a script's
    /// own top-level `unit module Foo`, neither of which goes through
    /// `load_module_inner` and so never earns an entry there —
    /// deliberately, since both are visible to their own compunit
    /// unconditionally and this gate only ever RESTRICTS cross-compunit
    /// reach, never a compunit's view of its own declarations.
    ///
    /// Matches on the LONGEST registered ancestor prefix of `name`, not just
    /// its first `::`-segment: `package_declaring_units` is keyed by full
    /// package names (`"XML::Entity"`, not `"XML"`), because a first-segment
    /// key is too coarse for a real multi-file distribution where several
    /// UNRELATED compunits share a namespace prefix (`XML::Entity` and
    /// `XML::Element` are separate files, each `unit class`-scoped to its
    /// own name) — keying by `"XML"` alone let whichever of them loaded
    /// first claim the whole prefix and made every sibling's OWN qualified
    /// self-reference to its OWN name look foreign (`XML::Entity.rakumod`
    /// referencing `XML::Entity.new` inside its own body, in the bundled
    /// XML battery — caught by the `battery-testsuite.sh` gate, not by
    /// `make test`/`make roast`). Mirrors the ancestor-walk style
    /// `Interpreter::resolve_type_in_current_package` already uses for the
    /// analogous "prepend each enclosing package in turn" problem.
    pub(crate) fn qualified_name_visible_here(&self, name: &str) -> bool {
        if self.module.world.package_declaring_units.read().is_empty() {
            return true;
        }
        let name_sym = crate::qualified::known_symbol(name);
        if !crate::qualified::is_qualified(name_sym) {
            return true;
        }
        // A qualified name is ALSO visible when the running code's own
        // current package is an ancestor of (or equal to) it, independent of
        // any `use` grant — verified empirically against real rakudo (not
        // documented in the issue, whose own repro never exercises this
        // shape): `unit class OpenSSL;`'s `method new` calls
        // `OpenSSL::Ctx::SSL_CTX_new(...)` and never itself `use`s
        // `OpenSSL::Ctx` (only transitively, via its own `use OpenSSL::SSL;`,
        // whose body `use`s `OpenSSL::Ctx`) — yet real `raku`, run directly
        // against the vendored module, resolves it fine, while the
        // structurally-identical case with an UNRELATED current package
        // (confirmed with a minimal repro: `unit class Outer; use Bar;
        // method probe { Baz::greet() }`, `Bar.rakumod` doing `use Baz;`)
        // correctly reports "Could not find symbol". The difference is
        // `OpenSSL::Ctx` nesting under the current package's own name
        // (`OpenSSL`), not the `use` chain. This is the qualified-name
        // counterpart of `resolve_type_in_current_package`'s bare-name
        // ancestor walk, and exists for the same reason: a package's own
        // sibling/descendant files can reference each other by nesting
        // alone, the same way nested nested `package`/`class` blocks in ONE
        // file always could.
        if self.current_package_is_ancestor_of(name_sym) {
            return true;
        }
        let executing = self.executing_unit_sym_for_module_load();
        // A compunit always sees a class it declares itself, whatever package
        // prefix of the name another module registered first: `Md::Dsr::WXF`'s
        // own `our constant S = Md::Dsr::WXF::Symbol` runs before its user's
        // `unit module Md::Dsr` is registered, and a sibling `Md::Ser` already
        // owns the prefix `Md`.
        if let Some(&declaring) = self.module.world.class_declaring_units.read().get(name)
            && (declaring == executing || declaring == self.current_unit)
        {
            return true;
        }
        // A qualified name is ALSO visible when the running compunit `use`d
        // ANY package under the same top-level `::`-segment as `name` —
        // coarser than a `use` of `name`'s own exact ancestor, but verified
        // against real rakudo for exactly this shape: `IO::Socket::Async::
        // SSL.rakumod` (no `unit` declarator, so `current_package` is
        // `GLOBAL` here — the ancestor check above cannot fire) has a
        // top-level `my constant ... = OpenSSL::Version::version_num() ...;`
        // yet its own `use` list never mentions `OpenSSL::Version` — only
        // `OpenSSL`, `OpenSSL::Bio`, `OpenSSL::Ctx`, and others, all sharing
        // the `OpenSSL` prefix `OpenSSL::Version` does too. Real `raku`
        // resolves it fine; a from-scratch top-level script that never
        // `use`s anything under `OpenSSL::` at all does not (confirmed with
        // a minimal repro). A distribution's own files, in other words, get
        // to reference each other by shared top-level namespace, not only by
        // the exact package each individual `use` names — this is coarser
        // than `Self::longest_declared_package_prefix`'s exact-prefix match
        // on purpose, and is why THAT match alone (checked below) is not
        // enough here.
        let top = crate::qualified::segments(name_sym)[0].as_str();
        // A package nested under a name the SETTING already provides is
        // visible from everywhere, however it was reached. Rakudo merges a
        // `use`d compunit's declarations stash-by-stash, so a
        // `class X::Crane::GetRootContainerKey` lands in the setting's own
        // `X` stash — one process-global object every compunit shares —
        // rather than in the declaring compunit's `GLOBALish`, which is the
        // only thing the importing compunit merges. Verified against real
        // rakudo, which draws exactly this line:
        //
        // | declared in a transitively-`use`d module | rakudo |
        // | --- | --- |
        // | `class Zzz::Foo::Alpha` | "Could not find symbol" |
        // | `unit module Baz; our sub greet` | "Could not find symbol" |
        // | `class X::Zork::Alpha` | resolves |
        // | `class IO::Zork` / `class Pod::Zork` | resolves |
        //
        // This is what `use Crane;` relies on to make `X::Crane::*`
        // resolvable from a script that only ever `use`d `Crane` (Crane's
        // own `t/*.rakutest` name those exception types directly, #7539).
        if top_segment_is_setting_package(top) {
            return true;
        }
        // A top segment bound lexically to that very package is how rakudo
        // resolves the rest of the name: through the binding. A `sub EXPORT`
        // hook's `'NativeCall' => NativeCall` binds it without the importer
        // ever `use`ing the package itself. A module's own bare package name
        // is in the env wherever the module loaded; it counts only where the
        // bare name itself is visible (ADR-11136).
        // The binding is a term when the `use` declared it (ADR-8751).
        if self
            .env
            .get(top)
            .cloned()
            .or_else(|| self.term_binding(top))
            .is_some_and(|value| {
                matches!(value.deref_container().view(),
                    crate::value::ValueView::Package(pkg) if pkg.as_str() == top)
            })
            && !self.module_name_hidden_here(top)
        {
            return true;
        }
        // A top segment bound to a package the running scope declared itself
        // (`my package Configuration { }; class Configuration::C { }`) is
        // this compunit's own package, however many other compunits `use` a
        // global package of the same spelling (#18409).
        if self.own_package_binding(Symbol::intern(top)).is_some() {
            return true;
        }
        let granted = self.package_granted_from(executing, top);
        // A package a module published bare (`package OuterPkg { }` in a
        // package-less module) is the module's own declaration: visible where
        // the module is merged, or where another merged module granted the
        // same namespace (`class RT123276::B::C1` nests under the class
        // module `RT123276` publishes) -- never by the permissive fallback
        // below (ADR-11136).
        if let Some(sym) = Symbol::lookup(top)
            && let Some(&module) = self
                .module
                .world.module_visibility.read()
                .module_name_providers
                .get(&sym)
            && !self
                .module
                .world.module_visibility.read()
                .unit_package_names
                .contains(&sym)
        {
            // A sibling compunit can declare a package beneath this module's
            // name without importing the root module itself. Its own routines
            // must still see that package. Otherwise `use Zef` makes
            // `Zef::Identity.new` fail inside Zef::Identity's str2identity.
            let declared_here =
                self.module.longest_declared_package_prefix(name)
                    .is_some_and(|(_, declaring_unit)| {
                        self.unit_chain_contains_unit(executing, declaring_unit)
                            || self.unit_chain_contains_unit(self.current_unit, declaring_unit)
                    });
            return granted || self.module_merged_here(module) || declared_here;
        }
        if granted {
            return true;
        }
        // Exact-prefix fallback: a compunit always sees a package it
        // declares ITSELF, even one sharing no top-level segment with
        // anything it `use`d (a file with no `use` statements of its own
        // at all still needs to reference its own `unit class Foo::Bar;`
        // qualified) — the top-level-segment grant above requires having
        // `use`d SOMETHING under that segment, which a self-reference does
        // not, so this exact-prefix self-check is not redundant with it.
        let Some((prefix, declaring_unit)) = self.module.longest_declared_package_prefix(name) else {
            return true;
        };
        self.module.package_visible_in_unit_chain(executing, prefix, declaring_unit)
            || self.module.package_visible_in_unit_chain(self.current_unit, prefix, declaring_unit)
    }


    /// Whether the top-level `::`-segment `top` is among the packages
    /// `start`, or any unit it was `EVAL`ed inside of, earned visibility to
    /// by `use`ing something under it directly (see
    /// `Interpreter::load_module_inner`'s registration). Same EVAL-parent
    /// walk as [`crate::runtime::module_state::ModuleState::package_visible_in_unit_chain`], without that
    /// function's declaring-unit self-check — this is purely a grant lookup.
    /// Whether a `use` live here granted the top-level package `top`, from
    /// the executing unit's chain, the current unit's, or a block-level merge.
    // Cost: O(d + m), d = EVAL-parent depth, m = modules that granted `top`.
    fn package_granted_from(&self, executing: Symbol, top: &str) -> bool {
        self.module.package_granted_in_unit_chain(executing, top)
            || self.module.package_granted_in_unit_chain(self.current_unit, top)
            || self.package_merged_here(top)
    }

    /// [`Self::package_granted_from`] for the running code.
    // Cost: as `package_granted_from`.
    pub(crate) fn package_granted_here(&self, top: &str) -> bool {
        self.package_granted_from(self.executing_unit_sym_for_module_load(), top)
    }


    /// Whether `self.current_package()`, or one of ITS ancestor packages, is
    /// a prefix of (or equal to) `name` — the same ancestor-walk shape
    /// `resolve_type_in_current_package` uses, but testing containment the
    /// other way around (is the current package an ancestor of `name`,
    /// rather than "prepend the current package to `name` and look that
    /// up"). `"GLOBAL"` is excluded: it is the default/top-level package
    /// name, not a real declared package, and treating it as an ancestor of
    /// everything would defeat this gate for any code running outside a
    /// declared package.
    pub(super) fn current_package_is_ancestor_of(&self, name: Symbol) -> bool {
        crate::qualified::package_ancestors(self.current_package_sym()).any(|pkg| {
            pkg != crate::symbol::wk::global_package()
                && (name == pkg || crate::qualified::is_inside_package(name, pkg))
        })
    }



    /// Whether `start`, or any unit it was `EVAL`ed inside of, is in `units`.
    ///
    /// `EVAL` compiles in its caller's lexical scope, so a declaration made by
    /// the enclosing unit is in scope for the `EVAL`ed code, while one made BY
    /// that code is scoped to the `EVAL` unit alone. Shared with operator
    /// scoping (`Interpreter::user_infix_override`), which asks the same
    /// question of `user_declared_infix_ops`.
    pub(crate) fn unit_chain_contains(&self, start: Symbol, units: &HashSet<Symbol>) -> bool {
        let mut unit = Some(start);
        // An EVAL nested in an EVAL nested in ... is bounded in practice; the
        // cap only stops a cycle from hanging the VM.
        for _ in 0..64 {
            let Some(sym) = unit else { return false };
            if units.contains(&sym) {
                return true;
            }
            unit = crate::runtime::eval_unit_parent(sym);
        }
        false
    }

    /// Whether `start`, or an EVAL parent of it, is `target`.
    pub(crate) fn unit_chain_contains_unit(&self, start: Symbol, target: Symbol) -> bool {
        let mut unit = Some(start);
        for _ in 0..64 {
            let Some(sym) = unit else { return false };
            if sym == target {
                return true;
            }
            unit = crate::runtime::eval_unit_parent(sym);
        }
        false
    }

    /// Grant the executing compunit the package visibility a module's first
    /// load granted its importer (#7797).
    ///
    /// A `use`/`need` of an already-loaded module skips `load_module_inner`
    /// entirely, so the importer-scoped grant that runs there on first load
    /// (`compunit_visible_packages`) never fires for a second importer — e.g.
    /// `Issue7733::User.rakumod`'s own `use Issue7733::Conf;` is a no-op once
    /// the top-level script already loaded `Conf` first, yet
    /// `Issue7733::Conf.new` inside a `User`-declared method must still
    /// resolve; likewise a module's `need Mod;` after the script loaded `Mod`
    /// must still reach `Mod::EXPORT::DEFAULT` (#10683).
    // Cost: O(g), g = packages the module's first load granted.
    pub(crate) fn replay_module_visibility_grant(&mut self, module: &str) {
        let importer_unit = self.executing_unit_sym_for_module_load();
        let top = crate::qualified::segments(Symbol::intern(module))[0].as_str();
        // Replay the FULL set the first load granted, not just the module's
        // own name: the packages a module declares are not derivable from the
        // name it is `use`d by. `Acme/Cow.rakumod` says `unit module Cow;`, so
        // granting only `Acme::Cow`/`Acme` here left `Cow::cow` unreachable
        // for every importer after the first -- and `Test`'s `use-ok` makes
        // the first importer an `EVAL` unit routinely, so the script's own
        // `use` was the one that lost.
        let mut grant: HashSet<String> = self
            .module
            .world.module_visibility.read()
            .module_granted_packages
            .get(module)
            .cloned()
            .unwrap_or_default();
        grant.insert(module.to_string());
        grant.insert(top.to_string());
        self.merge_module_into_importer(importer_unit, module, &grant);
    }
}

/// Whether `top` is a top-level name the setting itself provides, so that
/// a package declared under it is installed into a stash every compunit
/// shares (see the call site in
/// [`crate::runtime::Interpreter::qualified_name_visible_here`] for the rakudo behaviour this
/// models).
///
/// Two disjoint groups. The pure *namespace* packages, which hold no type
/// of their own, are enumerated here because nothing else in the
/// interpreter knows them — they are exactly rakudo's `CORE::` entries
/// whose HOW is a Package/Module. Everything else is a setting *type*
/// that also acts as a namespace (`IO::Path`, `Proc::Async`,
/// `Lock::Async`, `Distribution::Hash`, ...), so it is answered by the
/// existing builtin-type list rather than duplicated.
pub(super) fn top_segment_is_setting_package(top: &str) -> bool {
    matches!(
        top,
        "CX" | "EXPORTHOW"
            | "Exceptions"
            | "Metamodel"
            | "PROCESS"
            | "Pod"
            | "RakuAST"
            | "Rakudo"
            | "X"
            // Setting types whose bare name the builtin-type list below
            // does not carry (it holds `CompUnit::Repository` and friends
            // but not the namespace root, and `Encoding`/`Systemic` are
            // roles rather than instantiable types).
            | "CompUnit"
            | "Encoding"
            | "Systemic"
    ) || crate::runtime::Interpreter::is_builtin_type(top)
}

impl crate::runtime::module_state::ModuleState {
    /// Whether any prelude routine is registered, i.e. whether
    /// [`Interpreter::prelude_visible_here`] can ever answer `false` — and so whether
    /// a routine's visibility depends on the executing compunit.
    // Cost: O(1).
    #[inline]
    pub(crate) fn has_prelude_functions(&self) -> bool {
        !self.world.prelude_registered_functions.read().is_empty()
    }

    pub(super) fn package_granted_in_unit_chain(&self, start: Symbol, top: &str) -> bool {
        let mut unit = Some(start);
        for _ in 0..64 {
            let Some(sym) = unit else { return false };
            if self.world.module_visibility.read()
                .compunit_visible_packages
                .get(&sym)
                .is_some_and(|granted| granted.contains(top))
            {
                return true;
            }
            unit = crate::runtime::eval_unit_parent(sym);
        }
        false
    }

    /// The longest prefix of `name` (stopping at a `::` boundary each step)
    /// that `package_declaring_units` has an entry for, plus that entry's
    /// declaring unit. `None` when no ancestor of `name` was ever registered
    /// by a module load.
    pub(super) fn longest_declared_package_prefix(&self, name: &str) -> Option<(&'static str, Symbol)> {
        // `name` itself, then each enclosing package outwards.
        crate::qualified::package_ancestors(Symbol::intern(name)).find_map(|candidate| {
            let candidate = candidate.as_str();
            self.world.package_declaring_units.read()
                .get(candidate)
                .map(|&unit| (candidate, unit))
        })
    }

    /// Whether `prefix` (a full package name `declaring_unit` owns) is
    /// visible from `start`, or any unit `start` was `EVAL`ed inside of —
    /// the same EVAL-parent walk as [`Interpreter::unit_chain_contains`], but
    /// consulting `compunit_visible_packages` (keyed by unit, holding a
    /// *set of package names*) instead of a flat `HashSet<Symbol>`, plus the
    /// unconditional self-visibility check `unit_chain_contains` has no
    /// equivalent for: a compunit always sees a package it declares itself.
    pub(super) fn package_visible_in_unit_chain(
        &self,
        start: Symbol,
        prefix: &str,
        declaring_unit: Symbol,
    ) -> bool {
        let mut unit = Some(start);
        for _ in 0..64 {
            let Some(sym) = unit else { return false };
            if sym == declaring_unit {
                return true;
            }
            if self.world.module_visibility.read()
                .compunit_visible_packages
                .get(&sym)
                .is_some_and(|granted| granted.contains(prefix))
            {
                return true;
            }
            unit = crate::runtime::eval_unit_parent(sym);
        }
        false
    }
}

impl crate::runtime::io_state::IoState {
    /// The compunit a routine declared in `file` belongs to, for a path held
    /// as a `String` (`FunctionDef::source_file`). Used to run a module's
    /// `sub EXPORT` anchored to the module's own unit rather than to whoever
    /// happens to be importing it.
    pub(crate) fn unit_of_declaring_file(&self, file: Option<&str>) -> Symbol {
        self.unit_of_source_sym(file.map(Symbol::intern))
    }

    /// The compunit a routine declared in `file` belongs to, for a caller that
    /// already holds the path as a `Symbol` (a `CompiledFunction`'s cached
    /// `source_file_sym`, a routine frame's `def_file`).
    pub(crate) fn unit_of_source_sym(&self, file: Option<Symbol>) -> Symbol {
        match file {
            None => crate::runtime::main_unit(),
            Some(f) if Some(f) == self.program_path_sym => crate::runtime::main_unit(),
            Some(f) => f,
        }
    }
}
