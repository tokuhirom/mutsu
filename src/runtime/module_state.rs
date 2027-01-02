//! The `module` subsystem of ADR-10779: module search paths and the loaded
//! module table, the compilation-unit and package bookkeeping of a load,
//! export and import tables, operator imports, distributions and the
//! lexical pragmas (`use strict`, `use fatal`, `use MONKEY-TYPING`,
//! `use attributes`, precompilation).

use super::*;
use rustc_hash::{FxHashMap, FxHashSet};

/// Export tags per routine per package (or module): `table[package][name]` is
/// the set of tags `name` is exported under. Fx-hashed: every `is export`
/// probes these by short keys several times (#11761).
pub(crate) type ExportTagTable =
    rustc_hash::FxHashMap<String, rustc_hash::FxHashMap<String, rustc_hash::FxHashSet<String>>>;

/// A declaration a `sub EXPORT` merged into its importer while it ran: whether
/// it targets the block holding the `use` (`set-lexpad`) rather than the unit
/// (`set-unit`), its name, and its value.
pub(crate) type GeneratedLexical = (bool, String, Value);

/// One `ModuleWorld` table: a process-wide world cell holding the table's
/// current version (ADR-17216).
pub(crate) type WorldTable<T> = crate::runtime::world_cell::WorldCell<std::sync::Arc<T>>;

/// What the program knows about the compunits it has loaded: which modules
/// are loaded, what each one registered, exports and declared, and the
/// per-unit visibility tables an import consults. A compunit loads once per
/// process in rakudo, so this is program-world state (ADR-17216 slice 3);
/// it is gathered here, apart from the per-load stacks and the lexical
/// import state of [`ModuleState`], so it can be shared by every thread.
#[derive(Default)]
pub(crate) struct ModuleWorld {
    /// A package's Stash has one identity across materializations and
    /// worker threads. Only ids are retained, never snapshots of symbols.
    pub(crate) stash_ids: Arc<std::sync::Mutex<FxHashMap<Symbol, u64>>>,
    /// Which thread is loading which module right now, so two threads asking
    /// for one module at once load it once (`module_load_claims`).
    pub(crate) load_claims: Arc<super::module_load_claims::ModuleLoadClaims>,
    /// Per loaded module, the nested packages it publishes under their short
    /// name, `(short, package)` (`package Gender { enum Gender ... }` in
    /// `unit module Enums` publishes `Gender` = `Enums::Gender`, #13940).
    /// Copied into every importer's `package_type_aliases`.
    pub(crate) published_outer_packages: WorldTable<HashMap<String, Vec<(String, String)>>>,
    /// Per loaded module, the `EXPORTHOW` entries its source declares as
    /// `(directive, declarator)` (`DECLARE`, `pokemon`), which
    /// `CompUnit::Handle.export-how-package` publishes (#14173).
    pub(crate) exporthow_declares: WorldTable<HashMap<String, Vec<(String, String)>>>,
    /// Package-less top-level routines a loaded compunit declared but did NOT
    /// export, keyed by that compunit's unit symbol and then by routine name.
    ///
    /// Raku scopes `sub name {...}` at a compunit's top level lexically to that
    /// compunit; mutsu registers it as a shared `GLOBAL::name` stash entry, so
    /// it used to stay callable, bare, from whatever scope `use`d/`require`d
    /// the module. `seclude_private_toplevel_routines` moves such a routine out
    /// of the shared registry and in here once the load finishes, and
    /// `Interpreter::unit_private_routine` hands it back only to code compiled
    /// in the same unit (or in an `EVAL` nested inside it). See
    /// `runtime/unit_private_routines.rs`.
    pub(crate) unit_private_routines:
        WorldTable<HashMap<Symbol, HashMap<Symbol, Arc<FunctionDef>>>>,
    /// Every name that appears in any `unit_private_routines` table. A cheap
    /// negative test on the resolution hot path, and the signal that a name's
    /// resolution is unit-dependent and therefore must bypass the name-keyed
    /// resolution caches (which are not keyed by unit).
    pub(crate) unit_private_names: WorldTable<HashSet<Symbol>>,
    /// The compilation unit that declared each user class. Attribute defaults
    /// run later, while constructing an instance from an arbitrary caller, so
    /// they need the same unit anchor as the class body to resolve compunit-
    /// private routines. Method parameter defaults use this metadata before the
    /// method's routine frame exists as well.
    pub(crate) class_declaring_units: WorldTable<HashMap<String, Symbol>>,
    /// #7797: the compunit that declared each `use`/`need`/`require`d
    /// top-level package, keyed by the first `::`-segment of the `use`
    /// argument (or the module's own `unit module` name — the two normally
    /// agree). A package NOT in this map has no known foreign declaring
    /// compunit, so `Interpreter::qualified_name_visible_here` treats a
    /// reference to it as permissive (same-compunit `package Foo { }`
    /// blocks, and a script's own top-level `unit module`, never populate
    /// this table, so they are never mistakenly gated).
    pub(crate) package_declaring_units: WorldTable<HashMap<String, Symbol>>,
    /// Generated EXPORT stashes belong to their declaring compilation unit.
    pub(crate) unit_export_namespaces: WorldTable<HashSet<(Symbol, Symbol)>>,
    /// Qualified export stashes of named packages, gated by module visibility.
    pub(crate) package_export_namespaces: WorldTable<HashSet<Symbol>>,
    /// Which module declarations resolve where: the #7797 package grants and
    /// ADR-11136's GLOBAL-merge provenance and merges
    /// (`runtime::module_merge::ModuleVisibility`).
    pub(crate) module_visibility:
        crate::runtime::world_cell::WorldCell<module_merge::ModuleVisibility>,
    /// Routines installed by a prelude spliced into a host compunit
    /// (`PRELUDE_SUB_TRAIT`, e.g. NativeCall's `nativecast`/`nativesizeof`).
    /// They deliberately live under `GLOBAL` for every compunit that uses them
    /// and belong to no module's export map, so they are ambient rather than
    /// compunit-private and are never secluded.
    pub(crate) prelude_sub_names: WorldTable<HashSet<Symbol>>,
    pub(crate) loaded_modules: WorldTable<HashSet<String>>,
    /// The modules loaded from a second file of one name
    /// (`runtime::second_unit`).
    pub(crate) second_units: crate::runtime::world_cell::WorldCell<super::second_unit::SecondUnits>,
    /// The lexical pad `CompUnit::Handle.unit` answers for each loaded unit,
    /// built on the first ask so every later ask returns the same `Hash` and
    /// the same Pod objects (`at-unit($cu, '$=pod')[0] === $pod`).
    pub(crate) loaded_unit_pads: crate::runtime::world_cell::WorldCell<HashMap<String, Value>>,
    /// Package-qualified routine keys a module load introduced (`M::helper`,
    /// `M::EXPORT::ALL::foo`) — never the bare `GLOBAL::` import aliases, which
    /// stay lexical to the importing scope.
    ///
    /// `loaded_modules` is never rolled back, so these must not be either: a
    /// scope that restores the routine registry wholesale (a bare block, an
    /// `EVAL`) would otherwise leave the module marked as loaded while its own
    /// routines are gone, and a re-`use` — being a no-op — could not bring them
    /// back. See `reinstate_module_functions`.
    pub(crate) module_registered_functions: WorldTable<HashSet<Symbol>>,
    /// The package-qualified `proto sub` keys a module load introduced
    /// (`M::it`): the proto twin of `module_registered_functions`, put back
    /// by a scope restore that resets the proto tables wholesale (#13877).
    pub(crate) module_registered_protos: WorldTable<HashSet<Symbol>>,
    /// Packages that received a routine import from a role's own deferred
    /// `use`/`need` body statement (`run_role_deferred_use_stmt`). Consulted
    /// by method dispatch (`vm_method_dispatch.rs`) as an extra reason to set
    /// `current_package` to the receiver's class even when none of the
    /// existing fast-path conditions (class-scoped subs, package lexicals, a
    /// `::`-qualified owner name) apply — a FLAT (non-namespaced) role/class
    /// name can still own package-qualified imported routines that
    /// `bare_name_packages()` can only find by walking outward from itself
    /// (#8646 shape 1).
    pub(crate) packages_with_deferred_use_imports: WorldTable<HashSet<Symbol>>,
    /// The `GLOBAL::`-qualified keys of routines spliced in as a PRELUDE
    /// (`PRELUDE_SUB_TRAIT` — mutsu's NativeCall helpers).
    ///
    /// `module_registered_functions` deliberately does not let its `GLOBAL::`
    /// members be reinstated after an ordinary scope rollback, because a file
    /// with no `unit module` runs its body at `current_package() == GLOBAL` and
    /// its `sub foo is export` is then indistinguishable from an alias
    /// installed *for the importing scope* (`{ require NoModule <&bar>; }` must
    /// not leak `&bar`). A prelude routine carries no such ambiguity: it is
    /// ambient compunit machinery, never an import alias, and every compunit
    /// that needs one carries an identical copy of which only the first
    /// registration wins. Dropping it on a rollback therefore left a module
    /// loaded inside a routine call — `lives-ok { EVAL 'use M' }` — permanently
    /// unable to resolve the helper its own body calls, since `loaded_modules`
    /// still claimed it was loaded and the later real `use` short-circuited.
    pub(crate) prelude_registered_functions: WorldTable<HashSet<Symbol>>,
    /// For each prelude key in `prelude_registered_functions`, the compilation
    /// units the declaration was actually spliced into (`?FILE` at registration
    /// time; `main_unit()` for the main script).
    ///
    /// The registration is process-global by design — a prelude routine has to
    /// be callable by bare name from a method body running under any package
    /// (see `NATIVECALL_SUB_PRELUDES`) — but its *visibility* is not: rakudo
    /// exports these from `NativeCall.rakumod`, so a compunit that never
    /// mentioned NativeCall must not see them. Without this, one module's
    /// `use NativeCall` made `&nativecast` resolvable from every scope in the
    /// process, including the script that merely `use`d that module two levels
    /// up (GH #7612).
    ///
    /// A splice happens per compunit and is idempotent (the first registration
    /// wins, later ones return `Unchanged`), so this set is what records the
    /// later ones. `prelude_visible_here` reads it.
    pub(crate) prelude_declaring_units: WorldTable<HashMap<Symbol, HashSet<Symbol>>>,
    /// The package-qualified globals (`Base::flag`, `$NativeLibs::config`) each
    /// loaded module declared with `our`, keyed by module name.
    ///
    /// The routine-registry counterpart above cannot cover these: `our`
    /// variables live in `env`, and every scope that restores `env` wholesale —
    /// a sub call, a block, an `EVAL` — drops the ones a module load nested
    /// inside it created. `loaded_modules` is never rolled back, so a later
    /// `use` of that module is a no-op and could not bring them back. The
    /// already-loaded path of `use_module_with_tags_inner` reinstates whatever
    /// is missing from here instead.
    pub(crate) module_package_globals: WorldTable<HashMap<String, Vec<(Symbol, Value)>>>,
    /// Repositories registered by name (`CompUnit::RepositoryRegistry.register-name`),
    /// answered by `repository-for-name` ahead of the built-in names.
    pub(crate) named_repositories: WorldTable<HashMap<String, Value>>,
    /// The one `CompUnit::Repository::FileSystem` per class and canonical
    /// prefix, which every `.new` for that directory answers.
    pub(crate) file_system_repositories: WorldTable<HashMap<(Symbol, String), Value>>,
    pub(crate) need_hidden_classes: WorldTable<HashSet<String>>,
    /// Per loaded module, the classes, roles, enums and subsets registered
    /// while it loaded (its own declarations plus those of the modules it
    /// pulled in). The stash-hiding pass subtracts these, for every *other*
    /// module, to tell a module's own classes and roles from its transitive
    /// dependencies'; the importer's parse reads them as the global types the
    /// load made visible (ADR-17558 §2.2).
    pub(crate) module_registered_types: WorldTable<HashMap<String, HashSet<String>>>,
    /// CompUnit::Repository::Installation state (`.loaded` units and the symbols
    /// pulled in by `.need` but not yet merged into GLOBAL).
    ///
    /// Boxed: the whole `Interpreter` is moved by value into a `VM` that lives on
    /// the stack (see `run_block_raw`), and nested module loads stack full copies,
    /// so keeping rarely-used state off the inline struct preserves stack budget.
    pub(crate) cur_repo: crate::runtime::world_cell::WorldCell<Box<CurRepoState>>,
    /// Maps module names to the set of packages declared during their loading.
    /// Used to propagate package declarations when a module is re-used.
    pub(crate) module_packages: WorldTable<HashMap<String, HashSet<String>>>,
    /// Maps package names to their distribution context.
    /// Populated during module loading so OTF compilation can resolve $?DISTRIBUTION.
    pub(crate) package_distributions: WorldTable<ValueMap>,
    /// Each loaded module source file's distribution, keyed by the file's
    /// path: the one the repository that loaded it describes (#20658).
    /// `%?RESOURCES` in a routine reads it by the routine's own file; a file
    /// no repository loaded (the program, `-e`, an `EVAL`) has none.
    pub(crate) source_distributions: WorldTable<ValueMap>,
    /// The module's other file-scope bare names — `constant`s and sigilless
    /// declarations its own routines close over — keyed the same way as
    /// `package_type_aliases`, and lost for the same reason. Consulted by
    /// `module_scope_lexical` as the LAST resort in bareword resolution, just
    /// before the undeclared-bareword-as-`Str` fallback, so a live `env` binding
    /// always wins. Distinct from `package_lexicals`, which is the *mutable*
    /// package-block `my` store with its own writeback path; these are a module's
    /// immutable file-scope terms. `NativeHelpers::Blob`'s `MoarVM::Guts::REPRs`
    /// is the motivating case: `constant Offset` is read by the exported
    /// `OBJECT_BODY` sub of the same module, and resolved to the string
    /// `"Offset"` once the frame that loaded the module was gone.
    ///
    /// For a `unit` compunit's own `constant`s and enum values this is no longer
    /// a fallback but the ONLY store: `load_module_inner` drops their `env`
    /// binding at the end of the load, because the module body ran in the
    /// caller's env and rakudo makes those names package symbols of the
    /// compunit rather than names the importer sees bare (#7787). The value
    /// stays here so the declaring module's own routines and methods still read
    /// it; see `collect_unit_package_scope_names`.
    pub(crate) module_scope_lexicals: WorldTable<PackageLexicals>,
    /// The module name owning each loaded source file. Ordinary (non-`unit`)
    /// module files register top-level routines under `GLOBAL`, but their
    /// private file-scope names remain lexical to the module.
    pub(crate) module_source_packages: WorldTable<rustc_hash::FxHashMap<Symbol, Symbol>>,
    /// Compilation units declared by `unit module`/`unit class` files, keyed by
    /// their compilation-unit symbol. A unit module body runs under GLOBAL, so
    /// its routines need this metadata after the load has finished in order to
    /// resolve the module's own imported aliases lexically.
    pub(crate) unit_module_packages: WorldTable<rustc_hash::FxHashMap<Symbol, Symbol>>,
    /// Declared unit package by requested module path. A module file may be
    /// loaded as `A::B` while declaring `unit module A::C`.
    pub(crate) module_declared_unit_packages: WorldTable<rustc_hash::FxHashMap<Symbol, Symbol>>,
    /// The one top-level `package`/`module` block a module file declares under
    /// a name other than the one it was loaded as (`package Cro::WebSocket::Message
    /// { enum Opcode is export (...) }` in `Cro/WebSocket/Message/Opcode.rakumod`),
    /// by requested module path. What the file exports lives under that package.
    pub(crate) module_block_packages: WorldTable<rustc_hash::FxHashMap<Symbol, Symbol>>,
    /// Exported subroutine symbols by package and export tag.
    pub(crate) exported_subs: WorldTable<ExportTagTable>,
    /// Exported variable/constant symbols by package and export tag.
    pub(crate) exported_vars: WorldTable<HashMap<String, HashMap<String, HashSet<String>>>>,
    /// The `$`-scalars among [`Self::exported_vars`] (recorded without their
    /// sigil), by package: an `EXPORT::` stash publishes them as `$name`.
    pub(crate) exported_scalar_vars: WorldTable<HashMap<String, HashSet<String>>>,
    /// An exported variable/constant a module re-exports from another module
    /// (`UNIT::EXPORT::{$tag} := Other::EXPORT::{$tag}`): `(module, name)` ->
    /// the module that owns the value.
    pub(crate) reexported_var_owners: WorldTable<HashMap<(String, String), String>>,
    /// Trait-modified routine values (e.g. a sub with a custom `is` trait that
    /// mixed a role into it) keyed by package and routine name. Captured at
    /// `is export` registration time so `import` can restore the `&name` env
    /// binding with the role mixed in, rather than just the plain FunctionDef.
    pub(crate) exported_sub_values: WorldTable<HashMap<String, ValueMap>>,
    /// What each `EXPORT::<tag>` stash holds: module -> name -> `(tag, value)`
    /// (`runtime/export_tag_values.rs`).
    pub(crate) export_tag_values:
        WorldTable<HashMap<String, HashMap<String, super::export_tag_values::TagValues>>>,
    /// Regex bodies of `token`/`rule`/`regex` declarations marked `is export`,
    /// keyed by the module being loaded and the declarator's name.
    ///
    /// A regex declarator does not live in `Registry::functions` like a sub —
    /// it lives in `Registry::token_defs` (ADR-0009: no compiled body), and a
    /// *lexical* one (`my token foo`) is dropped by the block-scope restore
    /// when the module's own scope exits. So the defs are captured here at
    /// registration time and re-installed under the importing package by
    /// `import_module`, which is what makes both `&foo` and `<foo>` resolve in
    /// the importer.
    pub(crate) exported_token_defs: WorldTable<ExportedTokenDefs>,
    /// Mirrored export tables for modules declared with `unit module X`
    /// when the actual runtime package registration used "GLOBAL".
    /// Populated during `load_module` so that `import_module` can perform
    /// tag validation and raise `X::Import::NoSuchTag` for bad tags.
    pub(crate) unit_module_exported_subs: WorldTable<ExportTagTable>,
    /// The `EXPORT` hook routine(s) each loaded compunit declared, by module
    /// name: what `CompUnit::Handle.export-sub` answers once the load is over
    /// and the registry's `GLOBAL::EXPORT` has been handed back to the
    /// enclosing compunit (#15371).
    pub(crate) module_export_hooks: WorldTable<HashMap<String, Vec<std::sync::Arc<FunctionDef>>>>,
    /// Exports each module registered while it was the module currently being
    /// loaded (attributed via `module_load_stack`), mapping module -> name ->
    /// tags. Unlike `exported_subs["GLOBAL"]`, which pools every unit-module
    /// export ever hoisted, this correctly attributes an export to the module
    /// that declared it. The `use MOD` tag-filter consults this so it only
    /// hides MOD's *own* exports and never a symbol MOD imported from a
    /// transitively-`use`d module (which MOD's methods must still resolve).
    pub(crate) module_owned_exports: WorldTable<ExportTagTable>,
    /// Qualified classes and roles declared by each module's own body. A
    /// module without a `unit` declarator may still declare a type in an
    /// unrelated package (for example `class Test::Handle`); that package is
    /// visible to a direct importer, but declarations from the module's
    /// dependencies are not. The load stack lets registration attribute the
    /// type to the correct compunit while nested modules are loading.
    pub(crate) module_owned_types: WorldTable<HashMap<String, runtime_module::ModuleOwnedTypes>>,
    /// The imported families each module added a `multi` to, by module
    /// (`runtime::joined_families`).
    pub(crate) joined_families:
        WorldTable<HashMap<String, Vec<crate::runtime::joined_families::JoinedFamily>>>,
}

impl ModuleWorld {
    /// The same tables for a spawned thread: every slot is shared, never
    /// copied (ADR-17216).
    // Cost: O(f), f = tables (two reference-count increments each).
    pub(crate) fn share(&self) -> Self {
        Self {
            load_claims: Arc::clone(&self.load_claims),
            stash_ids: Arc::clone(&self.stash_ids),
            loaded_modules: self.loaded_modules.share(),
            second_units: self.second_units.share(),
            loaded_unit_pads: self.loaded_unit_pads.share(),
            module_registered_functions: self.module_registered_functions.share(),
            module_registered_protos: self.module_registered_protos.share(),
            packages_with_deferred_use_imports: self.packages_with_deferred_use_imports.share(),
            prelude_registered_functions: self.prelude_registered_functions.share(),
            prelude_declaring_units: self.prelude_declaring_units.share(),
            module_package_globals: self.module_package_globals.share(),
            named_repositories: self.named_repositories.share(),
            file_system_repositories: self.file_system_repositories.share(),
            need_hidden_classes: self.need_hidden_classes.share(),
            module_registered_types: self.module_registered_types.share(),
            cur_repo: self.cur_repo.share(),
            module_packages: self.module_packages.share(),
            package_distributions: self.package_distributions.share(),
            source_distributions: self.source_distributions.share(),
            module_scope_lexicals: self.module_scope_lexicals.share(),
            module_source_packages: self.module_source_packages.share(),
            unit_module_packages: self.unit_module_packages.share(),
            module_declared_unit_packages: self.module_declared_unit_packages.share(),
            module_block_packages: self.module_block_packages.share(),
            exported_subs: self.exported_subs.share(),
            exported_vars: self.exported_vars.share(),
            exported_scalar_vars: self.exported_scalar_vars.share(),
            reexported_var_owners: self.reexported_var_owners.share(),
            exported_sub_values: self.exported_sub_values.share(),
            export_tag_values: self.export_tag_values.share(),
            exported_token_defs: self.exported_token_defs.share(),
            unit_module_exported_subs: self.unit_module_exported_subs.share(),
            module_export_hooks: self.module_export_hooks.share(),
            module_owned_exports: self.module_owned_exports.share(),
            module_owned_types: self.module_owned_types.share(),
            joined_families: self.joined_families.share(),
            unit_private_routines: self.unit_private_routines.share(),
            unit_private_names: self.unit_private_names.share(),
            class_declaring_units: self.class_declaring_units.share(),
            package_declaring_units: self.package_declaring_units.share(),
            unit_export_namespaces: self.unit_export_namespaces.share(),
            package_export_namespaces: self.package_export_namespaces.share(),
            module_visibility: self.module_visibility.share(),
            prelude_sub_names: self.prelude_sub_names.share(),
            exporthow_declares: self.exporthow_declares.share(),
            published_outer_packages: self.published_outer_packages.share(),
        }
    }
}

pub(crate) struct ModuleState {
    /// Operator sub names (infix:<..>, prefix:<..>, etc.) that have been
    /// imported into the current lexical scope via `use Module`. Used to
    /// preseed the parser when EVAL is called so that imported operators
    /// remain visible, but non-exported operators from loaded modules do not.
    pub(crate) imported_operator_names: std::sync::Arc<HashSet<String>>,
    /// ADR-21203 prototype: the cache-served unit mainline whose plain
    /// routine registrations are being deferred, while it runs.
    pub(crate) registration_deferral:
        Option<crate::runtime::function_table_pending::RegistrationDeferral>,
    /// Nesting depth of deferred-registration materializations in progress;
    /// nothing defers while it is non-zero.
    pub(crate) registration_materializing: u32,
    /// The routine names (`&name`) the module about to run its mainline
    /// documents with declarator docs; consumed by that mainline's
    /// registration deferral (ADR-21203).
    pub(crate) next_mainline_doc_names: rustc_hash::FxHashSet<String>,
    /// The importer keys each materialized pending import alias installed,
    /// by base name: a scope restore keeps them (ADR-21203 §2.4).
    pub(crate) materialized_alias_keys:
        rustc_hash::FxHashMap<crate::symbol::Symbol, Vec<crate::symbol::Symbol>>,
    /// The compilation units that imported an operator candidate family,
    /// keyed by operator name and then by the candidates' declaring unit. An
    /// operator candidate that a `use` imported is visible only to its
    /// declaring unit and to these importers (#9944); see
    /// `runtime/operator_scope.rs`.
    ///
    /// An `rustc_hash` map: [`crate::runtime::module_state::ModuleState::operator_has_import_scope_sym`]
    /// probes it on every function call once any unit imported an operator
    /// (`use Test` does), and std's SipHash made that probe ~65 instructions
    /// for a `Symbol` that is already a small integer (#7565).
    pub(crate) operator_import_units:
        std::sync::Arc<rustc_hash::FxHashMap<Symbol, HashMap<Symbol, HashSet<Symbol>>>>,
    /// The `multi` names loaded modules declare in a package of their own
    /// (`unit module M; multi sub f`), with the units declaring them. The main
    /// script's `multi`s of one of these names are scoped to the script, as a
    /// call in the package would rank them with its own
    /// (`runtime/unit_multi_scope.rs`, #23058), and so are the families of
    /// two modules that share a name (#23082).
    pub(crate) package_multi_names: std::sync::Arc<rustc_hash::FxHashMap<Symbol, HashSet<Symbol>>>,
    /// Bumped whenever `operator_import_units` gains an entry, so a memo of an
    /// operator-visibility answer (`bare_multi_plan_cache`) can key on it.
    pub(crate) operator_import_gen: u64,
    /// The first two parameter types of each `multi infix:<op>` counted as one
    /// plain values might reach because its class was not registered yet: a
    /// unit's routines register before its classes. Settled when the unit has
    /// loaded (`Interpreter::settle_infix_decls`).
    pub(crate) undecided_infix_decls: Vec<Vec<Symbol>>,
    /// Imports of a candidate family that carried no `operator_import_units`
    /// record yet (same shape). A family is scoped lazily -- when a module it
    /// declared is first used as the importer of a nested load -- and the
    /// record must then start with the units that already imported it, or
    /// they would lose a family they had a perfectly good import of.
    pub(crate) unscoped_import_units:
        std::sync::Arc<HashMap<Symbol, HashMap<Symbol, HashSet<Symbol>>>>,
    /// The links `CompUnit::RepositoryRegistry.use-repository` put at the
    /// head of `$*REPO`'s chain, in order. Unlike a `use lib`, which is lexical to the unit that
    /// says it, the registry changes `$*REPO` for good: a parse-time load
    /// that restores `$*REPO` afterwards re-applies the ones its load added.
    pub(crate) used_repositories: Vec<Value>,
    /// The module `$*REPO`'s chain is being consulted for (ADR-20604): a
    /// built-in link's `need` reached meanwhile only continues the walk
    /// (`Interpreter::consulting_repo_need`). `None` outside a consultation.
    pub(crate) repo_consultation: Option<String>,
    /// Set by `CompUnit::Loader.load-source` for the `EVAL` unit it runs: a
    /// compunit of its own, not lexically inside the routine that called the
    /// loader, so it compiles in GLOBAL (`carrier_package_context`).
    pub(crate) standalone_eval_unit: bool,
    /// Set while a `.EVAL` method call or an `EVALFILE` starts its unit: they
    /// call the `EVAL` routine, so the unit has one more frame between it and
    /// the calling scope. Taken as the unit starts (`push_eval_caller_frames`).
    pub(crate) eval_through_caller: bool,
    /// For each `EVAL` unit that runs, whether it was started so
    /// (`eval_through_caller`): the routine between answers the unit's value,
    /// not the container its last statement names.
    pub(crate) evals_through_caller: Vec<bool>,
    /// The routine depth of the `load-source` unit being run, taken from
    /// `standalone_eval_unit` as the unit starts: only a compile at that
    /// depth (the unit's own) is the standalone one.
    pub(crate) standalone_eval_unit_depth: Option<usize>,
    /// For a module a user repository answered with a unit built over a
    /// stash (`CompUnit::Handle.from-unit`), the package its
    /// `export-package` is (the unit's `EXPORT`): a `use` imports the tags it
    /// names from it, and a `require` with an import list reads the listed
    /// symbols from its `DEFAULT` (#21291).
    pub(crate) stash_unit_exports: HashMap<String, crate::symbol::Symbol>,
    /// Modules the compile-time loader consulted the chain for, each once:
    /// the `use`'s own run in position takes its token instead of asking the
    /// chain a second time for the same statement.
    pub(crate) parse_time_repo_consulted: Vec<String>,
    /// Bundled-battery module search paths (`modules/<Dist>/lib` shipped
    /// alongside the binary). Searched *after* every link of `$*REPO`'s chain so the
    /// bundle is the lowest-priority source — an explicit `-I`/`MUTSULIB` path,
    /// a project-local module, or an `mzef`-installed (site-repo) version all
    /// shadow it. This is the batteries "floor + independent-update" mechanism
    /// (BATTERIES.md §3/§6). Resolved on first use (exe-relative, or via
    /// `MUTSU_BUNDLE_DIR`), through [`crate::runtime::module_state::ModuleState::bundled_lib_paths`]: the
    /// directory scan was ~5% of a `say "hello"`'s instructions, for a list
    /// only module loading reads (#19197).
    pub(crate) bundled_lib_paths: std::sync::OnceLock<std::sync::Arc<Vec<String>>>,
    /// Whether [`Self::bundled_lib_paths`] was named by whoever built this
    /// interpreter (an embedder's `bundle_dir`, or the built-in core library)
    /// rather than discovered from `MUTSU_BUNDLE_DIR` or the executable's
    /// location; the parser then searches exactly these paths too.
    pub(crate) bundle_pinned: bool,
    /// Set while `require` resolves a module: a missing `Test::`-namespace
    /// module must surface as a catchable X::CompUnit::UnsatisfiedDependency
    /// instead of the silent no-op `use Test::Util` relies on.
    pub(crate) require_propagates_missing_module: bool,
    /// Distribution selectors (`:ver`/`:auth`/`:api`) of the `use` currently
    /// being resolved, split off the module name by `use_module_with_tags` and
    /// consulted by `resolve_module_path` to pick among installed dists that
    /// provide the same short name. Saved/restored around each load so a
    /// transitive `use` resolves with its own (usually absent) selectors.
    /// The `-M` modules of the command line, re-announced to the parser
    /// before the mainline parse so their exports are lexically in scope
    /// (`set_compiling_options`, `run`).
    pub(crate) preload_modules: Vec<String>,
    /// How many `use` statements the command line wrote at the front of the
    /// program for `-M` (`set_cli_use_count`): the program's `$*CU` leaves
    /// them out, as rakudo's does (#21119). Taken by the program's `run`.
    pub(crate) cli_use_count: usize,
    pub(crate) pending_dist_selectors: Vec<(String, String)>,
    /// The last installed dist JSON a load parsed, with its metadata
    /// (`Interpreter::installed_dist_meta`).
    pub(crate) last_dist_meta: Option<(String, Value)>,
    /// Arguments passed to the `use` currently being loaded (`use Foo "a", "b"`
    /// / `use Foo <a b c>`), evaluated by the caller and pushed for the
    /// `UseModule` op. Consumed once by `load_module`, which snapshots them into
    /// a local before running the module body (so a transitive `use` inside the
    /// body cannot see them) and hands them to the module's `sub EXPORT`.
    pub(crate) pending_use_export_args: Option<Vec<Value>>,
    /// An `&EXPORT` sub a module *imported* from another module's EXPORT map
    /// (the Slangify pattern: `sub EXPORT($grammar, ...) { ...; Map.new:
    /// '&EXPORT' => &inner-EXPORT }`), keyed by the name of the module that was
    /// loading when the import happened. `apply_module_export` consumes the
    /// entry: the imported sub becomes that module's own EXPORT for *its*
    /// importers, called with their `use` arguments.
    pub(crate) pending_inner_export_subs: ValueMap,
    /// Declarations a running `sub EXPORT` asked to merge into its importer's
    /// scope (`$*CU.merge-generated-lexical-declaration`, CompUnit::Util's
    /// `set-unit` / `set-lexpad`, #15371): installed with the hook's returned
    /// map once the hook is done and the importer's env is back. The flag is
    /// whether the declaration targets the block the `use` is in (`set-lexpad`)
    /// rather than the importing unit (`set-unit`).
    pub(crate) pending_generated_lexicals: Vec<GeneratedLexical>,
    /// The env entries the program's parse-time imports added (ADR-17558
    /// §7.19), by key: the imports are the importing unit's own, so they are
    /// hidden while a module loads during the parse and dropped when the
    /// parse ends, before the unit's run imports into its mainline scope.
    pub(crate) parse_time_import_overlay: Vec<(crate::symbol::Symbol, Value)>,
    /// The `use lib` specs the program's parse registered in `$*REPO` ahead
    /// of its run (ADR-20414 A2), in order: the unit's own `use lib` of the
    /// same spec finds it done and adds no second copy.
    pub(crate) parse_time_lib_specs: std::collections::VecDeque<String>,
    /// The `$*R.current-scope` a BEGIN phaser of a nested block answers, one
    /// per block id (`CheckPhaserStart::scope`), so every BEGIN of the block
    /// sees the same scope object (#17515).
    pub(crate) begin_block_scopes: HashMap<u32, Value>,
    /// Each loaded module's EXPORT (own `sub EXPORT` or a Slangify-style
    /// imported one), remembered so a re-`use` of the already-loaded module
    /// can run it again with the new import's arguments.
    pub(crate) module_export_defs:
        HashMap<String, crate::runtime::runtime_module_export_sub::ModuleExportDef>,
    /// Each loaded package-less module's own `multi`/`proto` candidates, kept
    /// so a re-`use` can put them back for the module's `sub EXPORT` after an
    /// import-scope pop dropped them (#11246).
    pub(crate) module_own_families: HashMap<String, crate::runtime::unit_multi_scope::OwnFamilies>,
    /// Package names declared via `package X {}` during the current module
    /// loading chain. Saved/restored around each top-level `use_module_with_tags`
    /// call so it only contains packages from the current loading chain.
    pub(crate) chain_declared_packages: std::sync::Arc<HashSet<String>>,
    /// The types (`module_registered_types`) of the already-loaded modules
    /// the module loading now re-`use`d, transitively: they are part of what
    /// its load makes visible, as a fresh load of them would have been
    /// (#22498). Taken at the start of each load and merged back into the
    /// loader's after it.
    pub(crate) chain_reused_types: std::sync::Arc<HashSet<String>>,
    /// What a loaded module's mainline declares directly at its top level,
    /// kept off the env the module body ran in (ADR-0084 §2 groups 1 and 2),
    /// and the depths the executing mainline started at. See
    /// `runtime::toplevel_callable_ids` and `runtime::toplevel_package_symbols`.
    pub(crate) module_toplevel: toplevel_callable_ids::ModuleToplevel,
    pub(crate) module_load_stack: Vec<String>,
    /// The bare type names each running module load's own file-level `use`s
    /// imported (module -> bare name -> qualified name): the load's end hands
    /// them to the types the file declares, whose code sees them lexically
    /// (`file_imported_type_aliases`, #23078).
    pub(crate) load_imported_type_aliases: HashMap<String, HashMap<String, String>>,
    /// The current distribution context ($?DISTRIBUTION).
    pub(crate) current_distribution: Option<Value>,
    /// `routine_stack` height when the in-progress module load established
    /// `current_distribution`. Frames at or above it were pushed by code the
    /// loading module called, so they are the ones whose own distribution owns a
    /// `%?RESOURCES` they read; frames below belong to whoever triggered the
    /// load and must not shadow the module being loaded. See
    /// `build_resources_for_package`.
    pub(crate) current_distribution_frame_floor: usize,
    /// Names the module currently being loaded imported from another module,
    /// accumulated by `import_module` and folded into `module_scope_lexicals`
    /// when the load finishes. The env diff `load_module` takes cannot see these:
    /// re-importing a name a *previously* loaded module already installed adds
    /// nothing to `env`, so `DBDish::mysql::StatementHandle`'s `use
    /// DBDish::mysql::Native` looked like a no-op even though `intptr` is part of
    /// its lexical scope. Saved/restored around each nested load.
    pub(crate) module_imported_names: Vec<(String, Value, Option<Value>)>,
    /// Those of them that a `use` in the body of a package imported, with that
    /// package. Saved/restored with them.
    pub(crate) body_imports: Vec<crate::runtime::deferred_body_imports::BodyImport>,
    /// Sigilless terms a `sub EXPORT` hook installed while the module being
    /// loaded imported it (see `install_export_symbol`). Folded into that
    /// module's `module_scope_lexicals` when its load finishes, but never into
    /// `module_imported_lexical_names`, whose entries beat a same-keyed
    /// `$scalar`. Saved/restored around each nested load (#9389).
    pub(crate) module_export_terms: Vec<(String, Value)>,
    /// Package-qualified terms a loaded module's `sub EXPORT` hook handed to
    /// the module that `use`d it, as `(importer, key, value)`. The hook runs
    /// inside the hook module's own load, so `module_export_terms` (the
    /// innermost load's list) would file them under the wrong module; the
    /// importer drains its own rows when its load finishes.
    pub(crate) importer_export_terms: Vec<(String, String, Value)>,
    /// The env keys of the variables, constants and types the module being
    /// loaded binds in its mainline's pad for its own top-level `use`s
    /// (`lexical_imports::MODULE_UNIT_MARK`). When the load finishes they
    /// move into the module's compunit lexicals, as its own file-scope `my`s
    /// do. Saved/restored around each nested load.
    pub(crate) module_unit_bound_imports: Vec<crate::symbol::Symbol>,
    /// While a role body's `use` runs for a composition: the compunit doing
    /// the importing and the variables that the body declares for the import
    /// (`VarMarks::imported_from`), which get no env alias.
    pub(crate) role_body_bound_imports: Option<(crate::symbol::Symbol, Vec<crate::symbol::Symbol>)>,
    /// What the `sub EXPORT` hook of the last `use` outside every lexical
    /// import set returned, by declaration key, until the type body's
    /// declaration takes it (`OpCode::GetImportedVar`).
    pub(crate) body_hook_values: rustc_hash::FxHashMap<crate::symbol::Symbol, crate::value::Value>,
    /// Imported bare names recorded for each module owner. This is narrower
    /// than `module_scope_lexicals`: the latter also contains a module's own
    /// `our`/class-body names, while the VM's env fallback must only redirect
    /// aliases imported from a nested module.
    pub(crate) module_imported_lexical_names:
        std::sync::Arc<PackageKeyed<super::deferred_body_imports::NameOrigin>>,
    /// The last two answers of `Interpreter::lexical_package_for_frame`, newest
    /// first, valid while the unit-scope epoch is unchanged (#15048). Two,
    /// because a loop that calls a named routine and a closure alternates a
    /// frame with a file and one without, which thrashed a single entry into
    /// the lock-reading walk on every call once a module is loaded (#7565).
    pub(crate) lexical_package_memo: std::cell::Cell<[Option<LexicalPackageMemo>; 2]>,
    /// The unit-scope epoch under which both module package tables were seen
    /// empty (`u64::MAX` = never): while the epoch is unchanged no frame has a
    /// lexical package, whatever its file. The tables only grow, and every
    /// insert bumps the epoch, so the answer cannot go stale. Checking one
    /// `Cell` replaces two `RwLock` read/unlock pairs on every routine call.
    pub(crate) no_module_packages_epoch: std::cell::Cell<u64>,
    /// Stack of unit-module names currently being loaded; used by
    /// `register_exported_sub` to mirror GLOBAL registrations into
    /// `unit_module_exported_subs`.
    pub(crate) unit_module_loading_stack: Vec<String>,
    /// The package a `use`/`need` must import INTO, when the statement is run
    /// by a body that is not a compunit mainline: a role's deferred body, or an
    /// `augment` body. Both re-point `current_package` at the declaring package
    /// around such a statement, but module loading derives the importer package
    /// from `unit_module_loading_stack`, which still names the compunit being
    /// loaded -- so the import landed under the COMPOSING class instead of the
    /// role, and nothing the role imported was reachable from the role's own
    /// package afterwards. That is the half of #8842 that survives anchoring an
    /// attribute default on its declaring package: the anchor was right and the
    /// package's alias table was empty.
    ///
    /// `None` outside such a body, which is every ordinary `use`.
    pub(crate) import_target_package: Option<String>,
    /// #7797: stack of compunits whose OWN mainline is currently executing
    /// via `load_module_inner`'s `run_block`, pushed/popped around exactly
    /// the same window as `unit_module_loading_stack` (but keyed by every
    /// load, not only ones with a `unit module`/`unit class` name). Each
    /// entry also carries `routine_stack.len()` at the moment it was pushed,
    /// so `Interpreter::executing_unit_sym_for_module_load` can tell "still
    /// directly in this module's mainline" (the length hasn't grown, so
    /// nothing has been CALLED since) from "a routine call happened since"
    /// (the length grew, so a fresh frame -- possibly from yet another
    /// compunit -- is what's actually running now).
    ///
    /// `Interpreter::executing_unit_sym` cannot serve this purpose on its
    /// own: it prioritizes `routine_stack`'s topmost frame, which is correct
    /// for an ordinary call but wrong here — a module body runs via
    /// `run_block`, which pushes no routine frame, so a `use` (or any other
    /// qualified-name resolution) reached from a module's mainline while
    /// some UNRELATED routine call is still on the stack (`DBIish
    /// .install-driver` doing `require ::($module)`, whose loaded module in
    /// turn does its own top-level `use NativeLibs;`, or even just reads
    /// `NativeLibs::is-win` in a top-level `constant` initializer) would
    /// otherwise misattribute to that routine's own compunit instead of to
    /// the module whose mainline is actually running. `?FILE` alone has the
    /// opposite problem: an ordinary (non-loading) routine call never
    /// updates it, so consulting it OUTSIDE a load would misattribute to
    /// whichever compunit happened to load last. This stack is unambiguous
    /// exactly because its only writers are `load_module_inner` and a role's
    /// deferred body run (`enter_source_file`), which is that role's
    /// compunit's mainline code re-run from the composing scope.
    pub(crate) module_loading_unit_stack: Vec<(Symbol, usize)>,
    /// How many runs of a loaded module's code in the module's own scope
    /// are open: a re-`use` re-running the module's `sub EXPORT` over the
    /// env its body left (`rerun_module_export`). That env is the code's
    /// lexical outer, so its frames link to it as a module body's do
    /// (`Interpreter::code_is_foreign_unit`).
    pub(crate) module_scope_runs: u32,
    /// The importer's env while a `sub EXPORT` hook runs in the module's own
    /// env, keyed by the call-frame depth the hook's frame occupies. An inline
    /// `CATCH` installed by the importer and reached through a dying hook
    /// finds the hook's frame (`handler_frame`), whose saved env is the
    /// module's, so it runs against this env instead and its writes land here
    /// (#16968).
    pub(crate) export_hook_importer_envs: Vec<(usize, crate::env::Env)>,
    /// When true, `is export` trait is ignored (used by `CompUnit::Repository.need`
    /// to load without importing; the `need` statement itself registers exports).
    pub(crate) suppress_exports: bool,
    /// True while a `need` (or an empty-import `use Mod ()`) loads a module:
    /// its exports are registered but imported nowhere, so an exported
    /// `MAIN` must not become the program's MAIN.
    pub(crate) loading_without_import: bool,
    /// True from a repository's `need`/`load` until the load it asked for
    /// starts: that load merges its GLOBAL into nobody
    /// (`Interpreter::merge_needed_module`). The load takes the flag, so the
    /// modules the unit itself uses are merged into it as usual.
    pub(crate) repository_need: bool,
    /// Stack of snapshots for lexical import scoping.
    /// Each entry saves (function_keys, class_names, newline_mode, strict_mode, fatal_mode)
    /// before a block with `use`.
    pub(crate) import_scope_stack: Vec<ImportScopeSnapshot>,
    /// `import_scope_stack.len()` at the in-position `use` whose module load is
    /// running, or `None` outside one (the BEGIN-time preload, a `require`).
    /// It is what `$*R.find-attach-target` resolves a module's EXPORT-time
    /// request against (`runtime::attach_target`).
    pub(crate) use_attach_depth: Option<usize>,
    /// Routine aliases installed by an import, keyed by their target package
    /// and name. A local `sub` may shadow such an alias, but two declarations
    /// in the same scope must still be rejected. The set is restored together
    /// with routine-registry snapshots so a nested lexical declaration cannot
    /// consume an import belonging to its caller.
    pub(crate) imported_routine_aliases: std::sync::Arc<HashSet<Symbol>>,
    /// The `Pkg::name` aliases the bodies of loaded modules imported into their
    /// own package via a nested `use`. An import is lexical to the importing
    /// compunit, so it is never a member of that package's stash: Rakudo's
    /// `Foo::.keys` lists only what `Foo` declares.
    pub(crate) module_body_import_aliases: std::sync::Arc<HashSet<Symbol>>,
    /// The exported `proto`s the running unit imported, by the key it calls
    /// them under (`runtime::joined_families`).
    pub(crate) imported_protos: crate::runtime::joined_families::ImportedProtos,
    /// Environment keys installed by imports, with the units that imported
    /// each and its pseudo-stash spelling (`runtime::unit_env_imports`).
    pub(crate) unit_env_imports: crate::runtime::unit_env_imports::UnitEnvImports,
    /// The lexical import tables of ADR-8751 (the sets each `use` fills, their
    /// multi families, hook values and operator sets, and each unit's
    /// top-level sets): world state shared by every thread (ADR-17216,
    /// #18137), so a closure run on a worker that started before a `use`
    /// still reaches what that `use` imported. Its world generation names one
    /// content of the sets: the `LexImportCall` site memos are keyed by it.
    pub(crate) lexical_imports: crate::runtime::world_cell::WorldCell<LexicalImportTables>,
    /// The plain routines a `sub EXPORT` hook handed each unit's top-level
    /// `use` (`name` -> routine), kept past the env alias the import writes:
    /// a closure of that unit that runs later, in another frame's env (a
    /// lazy `map` callback a routine returned), still reaches them
    /// (`Interpreter::unit_hook_routine`, #14385).
    pub(crate) unit_hook_routines: HashMap<Symbol, HashMap<Symbol, Value>>,
    /// Set while the `&name` read of code compiled before its unit's `use`
    /// resolves: the unit's sets are not in scope there, so the by-name
    /// reader skips them.
    pub(crate) unit_sets_hidden: bool,
    /// Depth of built-in operator fallbacks running (`call_builtin_operator`):
    /// while non-zero, an import set binds no operator, so the fallback's own
    /// evaluation reaches the built-in.
    pub(crate) builtin_op_fallback_depth: u32,
    /// While an EVAL'd unit runs: the import sets lexically around the `EVAL`
    /// call (`Interpreter::eval_lexical_import_chain`), innermost first. A
    /// by-name lookup in the unit reads them instead of the sets of the
    /// `use`-blocks open around the call, which the EVAL cannot see.
    pub(crate) eval_import_chain: Option<Vec<Symbol>>,
    /// The compunit that called the running `EVAL` (`eval_import_chain`'s
    /// owner): code of any other compunit it calls reads its own top-level
    /// `use`s, not the chain (#14481).
    pub(crate) eval_import_unit: Option<Symbol>,
    /// Names bound by the frame selected for an explicit EVAL context. The
    /// EVAL helper's own compiled scope must not contribute to strict checks.
    pub(crate) eval_context_lexicals: Option<HashSet<Symbol>>,
    /// The routine table as the running `EVAL` unit found it: an `END` the unit
    /// installs carries the routines the unit declared on top of it (see
    /// `EndPhaser::unit_routines`).
    pub(crate) eval_unit_functions_base:
        Option<std::sync::Arc<crate::runtime::function_table::FunctionTable>>,
    /// The import-region key of the running `EVAL` unit's own scope: the
    /// routines the unit declares are compiled inside it (their
    /// `enclosing_import_regions` hold it), so what the unit's `use` imported
    /// is in their lexical outer.
    pub(crate) eval_unit_region: Option<Symbol>,
    /// The `block_scope_depth` at which the running `EVAL` unit's own top-level
    /// statements run (the unit's run opens one block scope). A block nested in
    /// the unit is deeper, and declares routines under the ordinary lexical
    /// shadowing rules; the unit's top level still sees the caller's names as
    /// ones it may not redeclare.
    pub(crate) eval_unit_block_depth: usize,
    /// `routine_stack` depth when the innermost `EVAL` unit started: a routine
    /// entered since then declares its own lexical subs (#15869).
    pub(crate) eval_unit_routine_depth: usize,
    /// The variables that the role body being run for a composition declares
    /// ([`super::role_body_names::RoleBodyNames`]).
    pub(crate) role_body_names: Option<super::role_body_names::RoleBodyNames>,
    /// The capture bucket key of the innermost running `EVAL` unit (`None`
    /// outside one): the named subs declared at the unit's top level capture
    /// the unit's variables in `unit_lexicals[key]`, as a program's own
    /// mainline subs do in `MAINLINE_UNIT_KEY`'s bucket (ADR-0024). A fresh
    /// key per `EVAL` run, so two units never share cells.
    pub(crate) eval_unit_capture_key: Option<std::sync::Arc<str>>,
    /// The key of the `EVAL` unit around the running package body, whose own
    /// [`Self::eval_unit_capture_key`] is `None`: a sub of the package takes
    /// the variables of the code that called the `EVAL` into that bucket, and
    /// nothing else.
    pub(crate) eval_package_capture_key: Option<std::sync::Arc<str>>,
    /// Source of [`Self::eval_unit_capture_key`].
    pub(crate) eval_unit_counter: u64,
    /// Classes whose declaration died while an `EVAL` unit was compiling it
    /// (a trait or `BEGIN` that throws). Rakudo discards a unit that fails to
    /// compile, so `isolated_eval_unit` does not merge these into the
    /// registry the caller sees.
    pub(crate) eval_failed_classes: HashSet<String>,
    /// The modules an `EVAL` unit's pre-run already `use`d while its CHECK-time
    /// validation runs, whose names the checks read from the interpreter, not
    /// from the module's source (`run_eval_hook_uses`, #13441).
    pub(crate) eval_prerun_modules: HashSet<String>,
    /// The import sets the pre-run of the `use`s nested in the `EVAL`'d unit's
    /// blocks filled, for the unit's CHECK-time name checks.
    pub(crate) eval_prerun_sets: Vec<Symbol>,
    /// What each `sub EXPORT` hook returned while an `EVAL` unit's pre-run
    /// ran it, by module and `use` arguments (`hook_replay_key`). The same
    /// `use` left in its block replays the map instead of running the hook a
    /// second time (`run_eval_hook_uses`), with the declarations the hook
    /// merged into its importer (`pending_generated_lexicals`).
    pub(crate) eval_hook_results: HashMap<String, (Value, Vec<GeneratedLexical>)>,
    /// Whether a hook run now records its map in `eval_hook_results`.
    pub(crate) eval_hook_recording: bool,
    /// What each `sub EXPORT` hook returned when its `use` loaded the module
    /// at parse time (ADR-17558 slice 2b), by parse site when one exists,
    /// otherwise by module and `use` arguments. The
    /// `use`'s import in position installs the oldest entry instead of
    /// running the hook a second time (`rerun_module_export`).
    pub(crate) parse_time_hook_results:
        HashMap<String, std::collections::VecDeque<(u32, Value, Vec<GeneratedLexical>)>>,
    /// Every map a `sub EXPORT` hook returned for a parse-time load, keyed as
    /// `parse_time_hook_results`, for the loaded facts the parse reads
    /// (`loaded_facts`) only: kept also when the import in position runs the
    /// hook again and `parse_time_hook_results` keeps nothing (a `Str.AST`
    /// parse, a hook that reached its importer). Cleared for a key when its
    /// load starts.
    pub(crate) parse_time_hook_fact_maps: HashMap<String, Vec<Value>>,
    /// While a parse-time load runs for a `use`: that statement's parse site
    /// (`Stmt::Use::site`), recorded with the hook's map so every run of the
    /// statement installs it (`0`: none).
    pub(crate) parse_time_hook_site: u32,
    /// The parse site of the `use` statement whose import is running
    /// (`OpCode::UseModule`), for `rerun_module_export` (`0`: none).
    pub(crate) pending_use_site: u32,
    /// Set by `run_export_hook_for_parse` for the `rerun_module_export` it
    /// makes: that run records the hook's map for the parse instead of
    /// installing one.
    pub(crate) export_hook_run_for_parse: bool,
    /// While a parse-time load runs: the `module_load_stack` depth at which
    /// a hook's importer is the unit being parsed, so only that hook's map
    /// is recorded in `parse_time_hook_results` (a dependency's hook imports
    /// into the module, not into the unit).
    pub(crate) parse_time_hook_depth: Option<usize>,
    /// The routine-table version an import scope's exit last found free of
    /// a module-declared `GLOBAL::MAIN` candidate
    /// (`drop_foreign_global_main_candidates`), so a later exit over the same
    /// table skips the family scan.
    pub(crate) foreign_main_clean_version: Option<u64>,
    /// The replayable effects of the `use` that filled each lexical import
    /// set, for a later run of it (`lexical_import_replay`, #13906).
    pub(crate) lexical_import_replays: std::sync::Arc<
        HashMap<Symbol, std::sync::Arc<super::lexical_import_replay::LexicalImportReplay>>,
    >,
    /// The definition of each captured candidate (by its code object's `id`)
    /// of a dispatcher over a built-in operator's imported user candidates
    /// (ADR-8751 stage 2): the winner is ranked against the operator's core
    /// candidates by its definition, as a registry candidate is (ADR-0071).
    pub(crate) lexical_operator_candidate_defs:
        std::sync::Arc<HashMap<u64, std::sync::Arc<crate::ast::FunctionDef>>>,
    /// What the `use` filling a lexical import set is importing, while it runs.
    pub(crate) lexical_import_capture: Option<super::lexical_imports::LexicalImportCapture>,
    /// The tag whose stash a block's import of `(module, name)` reads
    /// (`runtime/export_tag_values.rs`).
    pub(crate) block_import_tags: HashMap<(String, String), String>,
    pub(crate) strict_mode: bool,
    pub(crate) fatal_mode: bool,
    /// Whether `use fatal` — explicit, or implied by an enclosing `try` body —
    /// is lexically active for the code currently executing (#9521, #11391).
    /// Every Failure explosion check reads this channel: the store-time
    /// checks (`SetLocal`/`SetGlobal`/`AssignExpr`/`SinkPopAssign`), the
    /// sunk-list check, and the `explode_if_fatal_failure_in_*` composite/
    /// call-argument checks. It is separate from `fatal_mode`, which also
    /// carries `try`'s marking but with genuinely DYNAMIC scope: a deferred
    /// `.map`/`.grep` `Seq`'s `SeqSource::MapGrep::fatal` capture
    /// (`resolution_map_grep.rs`) reads `fatal_mode`, because `try`'s marking
    /// legitimately reaches into a called routine's own deferred-Seq
    /// construction (`t/collections/transform/map-callback-runs-at-consumption.t`,
    /// verified against `raku`). An explosion, by contrast, is lexical: a
    /// routine declared outside a `use fatal` block and called from inside
    /// one — or from inside a `try` — keeps a Failure it stores or sinks soft
    /// (`t/exceptions/try-fatal-is-lexical.t`). Driven by the same statements
    /// that set `fatal_mode` for `use fatal`/`no fatal`, by import-scope
    /// save/restore (`save_pragma_state`/`restore_pragma_state`,
    /// `push_import_scope`/`pop_import_scope`) and by a genuine `try`
    /// (`vm_try_catch_ops.rs`), and ALSO reset at every routine-call entry to
    /// the callee's own `CompiledFunction::captured_fatal_mode` (baked at
    /// compile time from `Compiler::fatal_pragma_active`) or, for a closure,
    /// to the value captured from this field when the closure was built
    /// (`vm_closure_build.rs`). The deferred-`Seq`-consumption pull never
    /// touches it.
    pub(crate) lexical_fatal_mode: bool,
    /// True only on the throwaway nested `Interpreter` `eval-lives-ok`/
    /// `eval-dies-ok` construct to run their code string.
    /// Real raku's own `Test.rakumod` implements both via a helper (`sub
    /// eval_exception($code) { try { EVAL($code) }; $! }`) that calls `EVAL`
    /// with NO explicit `context =>` argument -- unlike `throws-like`, which
    /// explicitly passes `context => $caller-context` (the actual calling
    /// program's lexical scope). An `EVAL` with no context defaults to the
    /// lexical scope where the `EVAL` keyword is textually written, which for
    /// `eval_exception` is Test.rakumod's own module scope, not the calling
    /// program's -- so a `class Foo {}` inside `eval-lives-ok`'s string
    /// installs under a package distinct from the caller's, and does NOT
    /// conflict with a same-named class the calling program already declared
    /// (verified against real raku: `class A {}; eval-lives-ok 'class A {}'`
    /// lives). `throws-like`'s explicit caller context is why its EVAL'd
    /// string DOES conflict with an outer same-named class (also verified).
    /// mutsu provides `Test` natively (no real Test.rakumod compunit to
    /// inherit a distinct package from), so this flag stands in for that:
    /// it gates OFF `check_eval_class_redeclarations`'s cross-boundary
    /// `has_class` check (the same-EVAL-string duplicate-declaration check
    /// is unaffected) for the nested interpreter these two functions create.
    pub(crate) suppress_cross_eval_class_redeclaration_check: bool,
    /// `use attributes :D/:U/:_` pragma — applies default smiley to unsmiley'd attribute type constraints.
    /// Empty string means no pragma active.
    pub(crate) attributes_pragma: String,
    /// Names of classes/roles/enums registered while loading a foreign
    /// compunit via runtime `require` (`require_load_from_file`). Unlike a
    /// plain `class`/`role`/`enum` declaration -- which always installs into
    /// the enclosing PACKAGE no matter how deeply it is nested inside call
    /// frames (#8683) -- `require` installs its symbols into the CURRENT
    /// LEXICAL SCOPE of the `require` statement itself, so a type it loads
    /// while a call frame is live must keep the ordinary frame-scoped `env`
    /// entry as its ONLY route to indirect (`::()`) lookup, and correctly
    /// stop resolving once that frame returns
    /// (`roast/S11-modules/require.t`'s `GlobalOuter.load` requiring
    /// `GlobalInner`: `::('GlobalInner')` succeeds while `.load` is still
    /// running, and fails again once it returns). This set marks such a name
    /// so `resolve_indirect_type_name`'s registry-backed fallback (which
    /// exists precisely to survive a returned frame for the #8683 case) never
    /// trusts it -- the frame-scoped `env` check earlier in that function is
    /// untouched by this set and keeps giving a require-loaded type its
    /// correct, frame-lifetime-bound visibility.
    pub(crate) require_loaded_type_names: std::sync::Arc<HashSet<String>>,
    /// When true, module precompilation cache is enabled.
    pub(crate) precomp_enabled: bool,
    /// When true, `augment class` is allowed (set by `use MONKEY-TYPING` or `use MONKEY`).
    pub(crate) monkey_typing: bool,
    /// Compiled bodies of subs defined in `use`d modules, captured at module-load
    /// time and keyed by the sub's body/signature fingerprint. Unlike the per-call
    /// `otf_compile_cache` (which a worker thread starts *empty* — every thread
    /// re-OTF-compiles a module sub into a *distinct* body, giving distinct `state`
    /// cells), this map is a snapshot shared by value into every spawned thread's
    /// clone. A module sub routed through the same captured body across threads
    /// reaches its `state` variable under a stable cross-thread key, so
    /// `await (^N).map: { start f() }` accumulates into one shared cell — the piece
    /// the per-thread OTF path could not provide. Populated by `load_module`; read
    /// via `imported_state_body_for_def`. Empty for programs that `use` nothing.
    pub(crate) imported_compiled_fns: HashMap<u64, std::sync::Arc<CompiledFunction>>,
    /// Bare names for which a `sub EXPORT`'s returned map installed an
    /// `&name` value into `env` (`install_export_symbol`). A custom EXPORT
    /// hook can re-export a routine wrapped in a closure under the same bare
    /// name it wraps (`'&greet' => -> |c { greet |c, :extra } }`), so a
    /// bareword call of that name must keep re-checking `env` for the
    /// installed override instead of caching straight through to the
    /// registered package sub of the same name (#8746). Unlike
    /// `amp_param_shadowed_names`, the env value here is not gated by
    /// `free_var_syms`: an `EXPORT`-installed override is a lexical import of
    /// the whole importing compunit, not a value inherited from an unrelated
    /// caller frame, so every bareword call to the name within that unit's
    /// reach must see it. Populated at export-symbol installation; checked
    /// cheaply (guarded by `is_empty()`) on each call. Never removed, mirroring
    /// `amp_param_shadowed_names`.
    pub(crate) export_amp_override_names: rustc_hash::FxHashSet<Symbol>,
    /// Whether one of `export_amp_override_names` is a `postcircumfix`
    /// operator (`&postcircumfix:<[ ]>`, `&postcircumfix:<{ }>`), the one
    /// family that can answer an ordinary element read. The element-read
    /// fast path asks this instead of whether ANY name was exported, so a
    /// module whose `sub EXPORT` hands out an ordinary `&name` (Cro's
    /// `&encode-percents`) leaves every subscript in the program on it.
    /// Set with the name; never cleared, like the set.
    pub(crate) export_amp_overrides_subscript: bool,
    /// The `&name` callables a `sub EXPORT` map handed to each compunit, keyed
    /// by the (importing file, bare name). `env` holds one `&name` slot for
    /// the whole program, so a second import of the same name (the script
    /// importing a module that re-exports `&to-json` over the `&to-json` it
    /// itself imported) overwrites the first; a bareword call from the first
    /// importer's own unit must still reach what THAT unit imported. Consulted
    /// only when an installed override is rejected as declared in the calling
    /// unit (`callable_declared_in_unit_of`), so it costs nothing on any other
    /// call. Populated at export-symbol installation; never removed.
    pub(crate) unit_imported_callables: std::collections::HashMap<(Symbol, Symbol), Value>,
    /// Sigilless bare names a `sub EXPORT`'s returned map installed into `env`
    /// (`install_export_symbol`). The CORE term keywords `True`/`False`/`Nil`/
    /// `Empty`/`Any` are ordinary lexical bindings in Raku, so such an import
    /// legitimately shadows them for the importing compunit — which mutsu's
    /// parse-time folding of those keywords to literals otherwise made
    /// impossible (#9047, `Logic::Ternary`). `OpCode::GetShadowableTerm`
    /// consults this set before reading `env`, so a same-named key that got
    /// there some OTHER way (an `our $True`, whose scalar read is env-keyed
    /// without its sigil) can never be mistaken for a shadowing import.
    /// Populated at export-symbol installation and never removed, mirroring
    /// `export_amp_override_names`.
    pub(crate) export_term_override_names: std::collections::HashSet<Symbol>,
    /// Load-time knowledge about the loaded compunits: which modules are
    /// loaded, what each one exports and registered, and the per-unit
    /// visibility tables (ADR-17216 slice 3; see [`ModuleWorld`]).
    pub(crate) world: ModuleWorld,
}

/// One memoised `lexical_package_for_frame` answer: the question
/// (`def_file`, the ambient unit) and the unit-scope epoch it was computed under.
#[derive(Clone, Copy, Debug)]
pub(crate) struct LexicalPackageMemo {
    pub(crate) epoch: u64,
    pub(crate) def_file: Option<Symbol>,
    /// The running unit, recorded only when `def_file` is `None` (a frame with
    /// no file starts its walk there).
    pub(crate) ambient_unit: Option<Symbol>,
    pub(crate) package: Option<Symbol>,
}

/// The two capture keys that a package body of an `EVAL` unit replaces.
pub(crate) struct UnitCaptureKeys {
    unit: Option<std::sync::Arc<str>>,
    package: Option<std::sync::Arc<str>>,
}

impl ModuleState {
    /// The body of a package or a class starts. It is not the top level of the
    /// `EVAL` unit it sits in: its routines keep their lexicals in the package
    /// store, and two bodies of one unit may each declare the same name
    /// (#17944). The variables of the caller still go to the unit's bucket.
    // Cost: O(1).
    pub(crate) fn enter_package_of_unit(&mut self) -> UnitCaptureKeys {
        let unit = self.eval_unit_capture_key.take();
        let package = match &unit {
            Some(key) => self.eval_package_capture_key.replace(key.clone()),
            None => self.eval_package_capture_key.clone(),
        };
        UnitCaptureKeys { unit, package }
    }

    /// The body that [`Self::enter_package_of_unit`] started ends.
    // Cost: O(1).
    pub(crate) fn leave_package_of_unit(&mut self, around: UnitCaptureKeys) {
        self.eval_unit_capture_key = around.unit;
        self.eval_package_capture_key = around.package;
    }

    pub(crate) fn new() -> Self {
        Self {
            world: ModuleWorld::default(),
            imported_operator_names: Default::default(),
            registration_deferral: None,
            registration_materializing: 0,
            next_mainline_doc_names: Default::default(),
            materialized_alias_keys: Default::default(),
            operator_import_units: Default::default(),
            package_multi_names: Default::default(),
            unscoped_import_units: Default::default(),
            operator_import_gen: 0,
            undecided_infix_decls: Vec::new(),
            used_repositories: Vec::new(),
            repo_consultation: None,
            standalone_eval_unit: false,
            eval_through_caller: false,
            evals_through_caller: Vec::new(),
            standalone_eval_unit_depth: None,
            stash_unit_exports: HashMap::new(),
            parse_time_repo_consulted: Vec::new(),
            bundled_lib_paths: std::sync::OnceLock::new(),
            bundle_pinned: false,
            require_propagates_missing_module: false,
            preload_modules: Vec::new(),
            cli_use_count: 0,
            pending_dist_selectors: Vec::new(),
            last_dist_meta: None,
            pending_use_export_args: None,
            pending_inner_export_subs: ValueMap::default(),
            pending_generated_lexicals: Vec::new(),
            parse_time_import_overlay: Vec::new(),
            parse_time_lib_specs: std::collections::VecDeque::new(),
            begin_block_scopes: HashMap::new(),
            module_export_defs: HashMap::new(),
            module_own_families: HashMap::new(),
            chain_declared_packages: Default::default(),
            chain_reused_types: Default::default(),
            module_toplevel: Default::default(),
            module_load_stack: Vec::new(),
            load_imported_type_aliases: HashMap::new(),
            current_distribution: None,
            current_distribution_frame_floor: 0,
            module_imported_names: Vec::new(),
            body_imports: Vec::new(),
            module_export_terms: Vec::new(),
            importer_export_terms: Vec::new(),
            module_unit_bound_imports: Vec::new(),
            role_body_bound_imports: None,
            body_hook_values: Default::default(),
            module_imported_lexical_names: std::sync::Arc::new(PackageKeyed::default()),
            lexical_package_memo: std::cell::Cell::new([None; 2]),
            no_module_packages_epoch: std::cell::Cell::new(u64::MAX),
            unit_module_loading_stack: Vec::new(),
            import_target_package: None,
            module_loading_unit_stack: Vec::new(),
            module_scope_runs: 0,
            export_hook_importer_envs: Vec::new(),
            suppress_exports: false,
            loading_without_import: false,
            repository_need: false,
            import_scope_stack: Vec::new(),
            use_attach_depth: None,
            imported_routine_aliases: Default::default(),
            module_body_import_aliases: Default::default(),
            imported_protos: Default::default(),
            unit_env_imports: Default::default(),
            lexical_imports: Default::default(),
            unit_hook_routines: HashMap::new(),
            unit_sets_hidden: false,
            builtin_op_fallback_depth: 0,
            eval_import_chain: None,
            eval_import_unit: None,
            eval_context_lexicals: None,
            eval_unit_functions_base: None,
            eval_unit_region: None,
            eval_unit_block_depth: 0,
            eval_unit_routine_depth: 0,
            role_body_names: None,
            eval_unit_capture_key: None,
            eval_package_capture_key: None,
            eval_unit_counter: 0,
            eval_failed_classes: HashSet::new(),
            eval_prerun_modules: HashSet::new(),
            eval_prerun_sets: Vec::new(),
            eval_hook_results: HashMap::new(),
            eval_hook_recording: false,
            parse_time_hook_results: HashMap::new(),
            parse_time_hook_fact_maps: HashMap::new(),
            parse_time_hook_site: 0,
            pending_use_site: 0,
            export_hook_run_for_parse: false,
            parse_time_hook_depth: None,
            foreign_main_clean_version: None,
            lexical_import_replays: Default::default(),
            lexical_operator_candidate_defs: Default::default(),
            lexical_import_capture: None,
            block_import_tags: Default::default(),
            strict_mode: false,
            fatal_mode: false,
            lexical_fatal_mode: false,
            suppress_cross_eval_class_redeclaration_check: false,
            attributes_pragma: String::new(),
            require_loaded_type_names: Default::default(),
            precomp_enabled: crate::precomp::enabled_by_default(),
            monkey_typing: false,
            imported_compiled_fns: HashMap::new(),
            export_amp_override_names: Default::default(),
            export_amp_overrides_subscript: false,
            unit_imported_callables: std::collections::HashMap::new(),
            export_term_override_names: std::collections::HashSet::new(),
        }
    }

    /// The spawned thread's copy: load-time knowledge (loaded modules,
    /// export/import tables, pragmas) is carried over; the per-load stacks
    /// and handoff state of an in-flight `use` start empty.
    pub(crate) fn fork_for_thread(&self) -> Self {
        Self {
            world: self.world.share(),
            imported_operator_names: self.imported_operator_names.clone(),
            registration_deferral: None,
            registration_materializing: 0,
            next_mainline_doc_names: Default::default(),
            materialized_alias_keys: Default::default(),
            operator_import_units: self.operator_import_units.clone(),
            package_multi_names: self.package_multi_names.clone(),
            unscoped_import_units: self.unscoped_import_units.clone(),
            operator_import_gen: self.operator_import_gen,
            // One interpreter settles each count.
            undecided_infix_decls: Vec::new(),
            used_repositories: self.used_repositories.clone(),
            repo_consultation: None,
            standalone_eval_unit: false,
            eval_through_caller: false,
            evals_through_caller: Vec::new(),
            standalone_eval_unit_depth: None,
            stash_unit_exports: self.stash_unit_exports.clone(),
            parse_time_repo_consulted: Vec::new(),
            bundled_lib_paths: self.bundled_lib_paths.clone(),
            bundle_pinned: self.bundle_pinned,
            require_propagates_missing_module: false,
            preload_modules: Vec::new(),
            cli_use_count: 0,
            pending_dist_selectors: Vec::new(),
            last_dist_meta: None,
            pending_use_export_args: None,
            pending_inner_export_subs: ValueMap::default(),
            pending_generated_lexicals: Vec::new(),
            parse_time_import_overlay: Vec::new(),
            parse_time_lib_specs: std::collections::VecDeque::new(),
            begin_block_scopes: HashMap::new(),
            module_export_defs: HashMap::new(),
            module_own_families: HashMap::new(),
            chain_declared_packages: self.chain_declared_packages.clone(),
            chain_reused_types: self.chain_reused_types.clone(),
            module_toplevel: self.module_toplevel.for_thread(),
            module_load_stack: Vec::new(),
            load_imported_type_aliases: HashMap::new(),
            current_distribution: self.current_distribution.clone(),
            current_distribution_frame_floor: 0,
            module_imported_names: Vec::new(),
            body_imports: Vec::new(),
            module_export_terms: Vec::new(),
            importer_export_terms: Vec::new(),
            module_unit_bound_imports: Vec::new(),
            role_body_bound_imports: None,
            body_hook_values: Default::default(),
            module_imported_lexical_names: self.module_imported_lexical_names.clone(),
            lexical_package_memo: std::cell::Cell::new([None; 2]),
            no_module_packages_epoch: std::cell::Cell::new(u64::MAX),
            unit_module_loading_stack: Vec::new(),
            import_target_package: None,
            module_loading_unit_stack: Vec::new(),
            module_scope_runs: 0,
            export_hook_importer_envs: Vec::new(),
            suppress_exports: false,
            loading_without_import: false,
            repository_need: false,
            import_scope_stack: Vec::new(),
            use_attach_depth: None,
            imported_routine_aliases: self.imported_routine_aliases.clone(),
            module_body_import_aliases: self.module_body_import_aliases.clone(),
            imported_protos: self.imported_protos.clone(),
            unit_env_imports: self.unit_env_imports.clone(),
            lexical_imports: self.lexical_imports.share(),
            unit_hook_routines: self.unit_hook_routines.clone(),
            unit_sets_hidden: false,
            builtin_op_fallback_depth: 0,
            // The child copies the sets, so it shares their generation
            // (`registry_gen`).
            eval_import_chain: self.eval_import_chain.clone(),
            eval_import_unit: self.eval_import_unit,
            eval_context_lexicals: self.eval_context_lexicals.clone(),
            eval_unit_functions_base: self.eval_unit_functions_base.clone(),
            eval_unit_region: self.eval_unit_region,
            eval_unit_block_depth: self.eval_unit_block_depth,
            eval_unit_routine_depth: self.eval_unit_routine_depth,
            role_body_names: None,
            eval_unit_capture_key: self.eval_unit_capture_key.clone(),
            eval_package_capture_key: self.eval_package_capture_key.clone(),
            eval_unit_counter: self.eval_unit_counter,
            eval_failed_classes: HashSet::new(),
            eval_prerun_modules: self.eval_prerun_modules.clone(),
            eval_prerun_sets: self.eval_prerun_sets.clone(),
            eval_hook_results: self.eval_hook_results.clone(),
            eval_hook_recording: false,
            parse_time_hook_results: HashMap::new(),
            parse_time_hook_fact_maps: HashMap::new(),
            parse_time_hook_site: 0,
            pending_use_site: 0,
            export_hook_run_for_parse: false,
            parse_time_hook_depth: None,
            foreign_main_clean_version: self.foreign_main_clean_version,
            lexical_import_replays: self.lexical_import_replays.clone(),
            lexical_operator_candidate_defs: self.lexical_operator_candidate_defs.clone(),
            lexical_import_capture: None,
            block_import_tags: self.block_import_tags.clone(),
            strict_mode: self.strict_mode,
            fatal_mode: self.fatal_mode,
            lexical_fatal_mode: self.lexical_fatal_mode,
            suppress_cross_eval_class_redeclaration_check: false,
            attributes_pragma: self.attributes_pragma.clone(),
            require_loaded_type_names: self.require_loaded_type_names.clone(),
            precomp_enabled: self.precomp_enabled,
            monkey_typing: self.monkey_typing,
            // Share the parent's captured module-sub bodies by value so a `start`
            // block that calls a module sub with `state` reaches the same compiled
            // body (and thus the same cross-thread `state` cell) the parent used.
            imported_compiled_fns: self.imported_compiled_fns.clone(),
            // Which env keys an EXPORT hook installed is load-time knowledge,
            // not per-thread run state: a routine the parent loaded may run on
            // the thread and must still see its module's hook-installed names
            // (`start { ... }` around Terminal::MultiProgress's `t.hide-cursor`,
            // #9339).
            export_amp_override_names: self.export_amp_override_names.clone(),
            export_amp_overrides_subscript: self.export_amp_overrides_subscript,
            unit_imported_callables: self.unit_imported_callables.clone(),
            export_term_override_names: self.export_term_override_names.clone(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// `operator_has_import_scope_sym` probes this table on every call once a
    /// unit imported an operator, so it must stay a cheap-hash map (#7565).
    /// Compile-time check: it stops compiling if the table is a std map again.
    #[allow(dead_code)]
    fn operator_import_units_is_an_fx_map(state: &ModuleState) {
        fn is_fx<K, V>(_: &std::sync::Arc<rustc_hash::FxHashMap<K, V>>) {}
        is_fx(&state.operator_import_units);
    }
}

/// The lexical import tables of ADR-8751, one world table
/// (`ModuleState::lexical_imports`, #18137).
#[derive(Clone, Default)]
pub(crate) struct LexicalImportTables {
    // Symbol-keyed tables read on every lexical-import lookup: Fx-hashed, as
    // a `u32` key needs no SipHash.
    /// The routines each `use` binds, keyed by the use's lexical import set
    /// id (`OpCode::UseModule::lexical_set_idx`) and then by routine name.
    /// Filled the first time such a `use` runs; the `OpCode::LexImportCall`
    /// sites lexically inside its scope read it.
    pub(crate) sets:
        FxHashMap<Symbol, std::sync::Arc<FxHashMap<Symbol, super::lexical_imports::LexicalImport>>>,
    /// The multi candidates each set binds per family, merged with those of
    /// the earlier `use`s of its scope: a later `use` of the same family name
    /// adds its candidates to the earlier ones rather than hiding them.
    pub(crate) families:
        FxHashMap<Symbol, FxHashMap<Symbol, Vec<std::sync::Arc<crate::ast::FunctionDef>>>>,
    /// The values a `sub EXPORT` hook returned for the names the importing
    /// block declares itself, keyed by set id and then by the name's
    /// declaration key (`x`, `@a`, the term key of a sigilless one). Refilled
    /// by every run of the `use`; the block's `OpCode::GetHookExport`
    /// bindings read it.
    pub(crate) hook_values: FxHashMap<Symbol, std::sync::Arc<FxHashMap<Symbol, Value>>>,
    /// The ids of the sets that bind a built-in operator's dispatcher
    /// (ADR-8751 stage 2). A built-in op compiled under an import chain asks
    /// the chain only while one exists (#13906).
    pub(crate) operator_sets: FxHashSet<Symbol>,
    /// The set ids each unit's own top-level `use`s filled, oldest first: the
    /// sets no import scope holds (a block's scope holds its own,
    /// `ImportScopeSnapshot::lexical_sets`). A lookup by a run-time name reads
    /// the running unit's after every open scope's.
    pub(crate) unit_sets: FxHashMap<Symbol, Vec<Symbol>>,
    /// Whether any set binds a trait handler family (`trait_mod:<is>`),
    /// which trait application then asks before its by-name dispatch
    /// (`Interpreter::imported_trait_dispatcher`). Sticky: a program that
    /// never imports one in a block pays one flag read per trait.
    pub(crate) binds_trait_family: bool,
    /// The ids of the sets that bind a trait family as a dispatcher.
    pub(crate) trait_sets: FxHashSet<Symbol>,
}
