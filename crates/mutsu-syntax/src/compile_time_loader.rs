//! The compile-time loader seam (ADR-17558 §2.1): the parser asks the
//! interpreter that is compiling the unit to load a `use`d module when the
//! parser reaches the `use`, as rakudo does at BEGIN time.
//!
//! A leaf module, like [`crate::slang_link`]: the parser names only the
//! [`CompileTimeLoader`] trait and the free functions here, never
//! `crate::runtime` (ADR-10779's upward-call rule). The interpreter implements
//! the trait and pushes itself with [`LoaderGuard::push`] for the extent of a
//! parse whose unit it compiles: the program (`run`, `-c`), an `EVAL`, a
//! `Str.AST`, and a module's own compile. A `require`d file does not push one
//! yet (its `use`s load in its prologue; ADR-17558 §7.7), so a parse nested in
//! such a load finds the busy entry of the load and loads nothing.
//!
//! **Fail-closed** (ADR-17558 §2.5, §7.5): a parse with no loader on this
//! thread's stack — every analysis path (`--dump-*`, `src/analysis/`,
//! `crates/mutsu-lsp`), a module's static export scan, any thread nobody
//! pushed one on — loads nothing, and the parser falls back to the static
//! scan. A `NoExecuteGuard` held on the thread refuses too.

use crate::ast::parse_failure::ParseFailure;
use std::cell::RefCell;

mod parse_effects;
pub use parse_effects::{
    note_declarator_action, note_uncacheable_parse_effect, take_declarator_action,
    with_parse_effects,
};

/// One `use` statement the parser finished, as the loader needs it.
pub struct UseRequest<'a> {
    /// The module name, dist selectors included (`Foo:ver<1.2>`).
    pub module: &'a str,
    /// The adverb tags of the `use` (`:from`, export tags).
    pub tags: &'a [String],
    /// Whether the `use` carries a positional argument list (for `sub EXPORT`).
    pub has_arg: bool,
    /// `use M ()` or `use M Empty` loads M without importing or running its
    /// export hook, like `need M`.
    pub empty_import: bool,
    /// That argument list's values, when every element is a literal the
    /// parser can hand over as it stands (`use M <a b>`, `use M 'x', 2`);
    /// `None` for an argument list that has to be evaluated.
    pub literal_args: Option<Vec<crate::ast::Literal>>,
    /// Whether the `use` carries a `:if(...)` condition.
    pub has_condition: bool,
    /// Whether the `use` is inside a block rather than at the unit's top
    /// level: what the module installs while it loads is then lexical to that
    /// block, as for the prologue's preload of a nested `use`.
    pub nested: bool,
    /// Whether the module activates a slang (it `use`s Slangify): the loader
    /// then loads it with the parse's `$*LANG` bound, and the parser reads the
    /// slang it registered ([`slang_activation`]).
    pub activates_slang: bool,
    /// The package the `use` stands in (`unit module Foo;` or a package
    /// block), `None` at the unit's top level outside any.
    pub package: Option<String>,
    /// The statement's parse site (`Stmt::Use::site`).
    pub site: u32,
    /// The parser's module search path at the `use`: the interpreter's chain
    /// plus the unit's parse-time `use lib` additions, in order.
    pub lib_paths: &'a [String],
}

/// A fresh parse site for a `use` statement (`Stmt::Use::site`): the key its
/// module's `sub EXPORT` map is kept under when the loader runs the hook.
/// Never `0`, which stands for no site.
// Cost: O(1).
pub fn next_use_site() -> u32 {
    static SITES: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(1);
    SITES
        .fetch_add(1, std::sync::atomic::Ordering::Relaxed)
        .max(1)
}

/// What the loader did with a [`UseRequest`].
pub enum LoadOutcome {
    /// The module is loaded (now, or by an earlier `use`); the run-time `use`
    /// only imports.
    Loaded,
    /// The loader did not take this `use` (no loader, a pragma, a module it
    /// cannot resolve at parse time, a shape it does not load yet); it loads
    /// at run time as before.
    NotTaken,
    /// The module died while loading: the importing unit's compile fails at
    /// the `use` with this error.
    Failed(ParseFailure),
}

/// What the loader did with a unit-level `BEGIN` the parser finished
/// (ADR-17558 slice 5).
pub enum BeginOutcome {
    /// The phaser ran now; the unit's prologue must not run it again. It
    /// left these values in the unit's top-level variables it reached (by
    /// the compiler's name), which the prologue writes into them at its
    /// position (ADR-17558 §7.17).
    /// For a nested `BEGIN` of the program, also the value it gave, which a
    /// `BEGIN` ending its block is the value of (ADR-20166).
    /// The flag says it is a module's `BEGIN` with an effect a cache hit
    /// would not replay, whose body the tree keeps beside the replay
    /// (ADR-21056 A2).
    Ran(
        Vec<(String, crate::ast::Literal)>,
        Option<crate::ast::Literal>,
        bool,
    ),
    /// The phaser of a `Str.AST` unit ran now (ADR-18342 D1). The tree keeps
    /// it, marked as run with what it left (D3): its DEPARSE shows the
    /// phaser, and lowering the tree writes the values instead of running it
    /// again.
    RanKept(
        Vec<(String, crate::ast::Literal)>,
        Option<crate::ast::Literal>,
    ),
    /// The loader did not take it (no loader, a parse that is not the
    /// program's, a body that reads or names something of the unit); it runs
    /// in the unit's BEGIN prologue as before.
    NotTaken,
    /// The phaser died: the unit's compile fails at the `BEGIN` with this
    /// error.
    Failed(ParseFailure),
}

/// What the trait whose argument runs at the parse is applied to: rakudo
/// reports what the argument dies of as it is, not as the `X::Comp::BeginTime`
/// of a `BEGIN`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum TraitTarget {
    /// A variable: the exception itself leaves the compile.
    Variable,
    /// The attribute or routine with this spelling (`$.x`): the exception does
    /// `X::Comp` and points at the name.
    Attribute(String),
}

/// What of the unit being parsed a parse-time `BEGIN` may reach besides core
/// names (ADR-17558 §7.16, §7.17).
pub struct UnitAtParse<'a> {
    /// The line the `BEGIN` is written on, when the parser knows it.
    pub line: Option<i64>,
    /// The unit's top-level `use` statements ahead of the `BEGIN` that loaded
    /// at parse time (and `use Test`), in source order: a `BEGIN` that calls a
    /// routine one of them imports runs after that import.
    pub uses: &'a [crate::ast::Stmt],
    /// The unit's plain top-level `my` variables declared ahead of the
    /// `BEGIN` (by the compiler's name), each with the value an earlier
    /// parse-time `BEGIN` left in it, or `None` while none has.
    pub vars: &'a [(String, Option<crate::ast::Literal>)],
    /// The `BEGIN` stands in a block, a routine or a package body rather
    /// than at the unit's top level: only a `Str.AST` unit runs such a one
    /// at parse time (ADR-18342 slice 4), and it reaches none of the unit's
    /// variables and none of the caller's.
    pub nested: bool,
    /// The `BEGIN` is a value (`my $x = BEGIN f()`): its run hands back the
    /// value its body ends with, which the parse puts in its place
    /// (ADR-20414).
    pub wants_value: bool,
    /// The `BEGIN` is a statement-form phaser, which can keep its body
    /// beside its replay: a module's with an effect a cache hit would not
    /// replay runs at the parse only then (ADR-21056 A2).
    pub both_forms: bool,
    /// For a nested `BEGIN`: how each variable of the enclosing scopes is
    /// reached at its position, innermost declaration first (ADR-18342
    /// amendment 1). Empty at the top level.
    pub scope_vars: &'a [(String, crate::parser::ScopeVarReach)],
    /// The unit's top-level `sub` declarations ahead of the `BEGIN` that a
    /// parse-time install can take, by name (ADR-20166 slice 4): a `BEGIN`
    /// that calls one installs it first.
    pub subs: &'a [(crate::symbol::Symbol, crate::ast::Stmt)],
    /// For a nested `BEGIN`: the names the scopes inside the unit's top level
    /// declare or bind. A program's nested `BEGIN` reaches only the unit's
    /// variables none of them shadows (ADR-20166).
    pub inner_names: &'a [String],
    /// For a nested `BEGIN`: the routine, type and term names the scopes
    /// inside the unit's top level bind. A program's nested `BEGIN` reaches
    /// only the unit's top-level routines and packages none of them shadows
    /// (ADR-20414).
    pub inner_symbols: &'a [String],
    /// For a nested `BEGIN`: the `token`s, `rule`s and `regex`es the scopes
    /// inside the unit's top level declared, outermost scope first, each with
    /// its declaration: a regex in its body may call one as a subrule, which
    /// the loader installs for its run only (#20166).
    pub scope_tokens: &'a [(String, crate::ast::Stmt)],
    /// For a nested `BEGIN`: the lexical pragmas of the scopes inside the
    /// unit's top level ahead of it, outermost scope first, that the loader
    /// repeats ahead of its body (`parser::scope_pragma::repeat_of`, #20166).
    pub scope_pragmas: &'a [crate::ast::Stmt],
    /// The `sub`s the scopes around a program's nested `BEGIN` declared,
    /// each the innermost binding of its name: one the `BEGIN` calls is
    /// installed for its run only (#20166). Each comes with the variables
    /// of the scopes around the `BEGIN` it sees as the `BEGIN` does (no scope
    /// between its own and the `BEGIN`'s rebinds them), which it reaches
    /// through the same parse-time copies (ADR-20414).
    pub scope_subs: &'a [(String, crate::ast::Stmt, Vec<String>)],
    /// The `multi` families the scopes around a program's nested `BEGIN`
    /// declared, by name, each with its members (outermost first, each with
    /// the scope variables it sees as `scope_subs`' do) and whether no
    /// `proto` closes it: one the `BEGIN` calls is installed for its run only
    /// (ADR-20414).
    pub scope_multis: &'a [crate::parser::ScopeFamily],
    /// The `proto`s the scopes around a program's nested `BEGIN` declare,
    /// the unit's top level left out: each name with its declaration's site
    /// (ADR-20879 R1).
    pub scope_protos: &'a [(String, u64)],
    /// The operator routines (`infix:<+>`) the open scopes (the unit's top
    /// level included) declare `multi` candidates or a `proto` of: the
    /// body's operators reach them without naming them (ADR-20414).
    pub scope_operators: &'a [String],
    /// The lexical classes (`my class K`) the scopes around the `BEGIN`
    /// declared and the parse composed, the innermost declaration of a name
    /// first, each with the declaration-site key it registered under
    /// (ADR-0047 D1): the run binds the name to it (ADR-20414).
    pub lexical_types: &'a [(String, String)],
    /// The values of the `my enum`s the scopes around the `BEGIN` (or the
    /// unit's top level) declared and the parse made, each with its enum's
    /// registry key: the run binds each name to its value (ADR-20414).
    pub lexical_enum_values: &'a [(String, String)],
    /// Whether `no strict` is in effect at the `BEGIN`: an undeclared
    /// variable it reaches is then a package variable (ADR-20414 B1).
    pub no_strict: bool,
    /// A class declaration the parser just closed that composes roles whose
    /// bodies run with its compose (#20911): the `BEGIN`'s body is those
    /// role bodies, which the loader analyzes as it analyzes a `BEGIN`'s,
    /// and what it runs is the class's compose, which runs them over the
    /// unit's pad. The unit adopts the composed class.
    pub compose: Option<&'a crate::ast::Stmt>,
    /// The `BEGIN` is the argument of a trait of this.
    pub trait_target: Option<TraitTarget>,
}

/// One routine a loaded module exports to a `use`: its name (sigil-less,
/// `postfix:<USD>`) and, for an operator declared with `is tighter` / `is
/// looser` / `is equiv` / `is assoc`, its `Routine.prec` record.
#[derive(Clone)]
pub struct LoadedExport {
    pub name: String,
    pub op_prec: Option<crate::op_prec::OpPrec>,
}

/// One package declarator a loaded module's `EXPORTHOW` provides
/// (ADR-17558 §6 slice 3): the directive (`DECLARE` / `SUPERSEDE`), the
/// keyword, and what its HOW object builds.
pub struct LoadedDeclarator {
    pub directive: String,
    pub keyword: String,
    /// Whether the declarator's HOW builds a parametric role (it is, or
    /// inherits from, `Metamodel::ParametricRoleHOW`): the declaration then
    /// parses like `role`, a `[...]` signature included, as rakudo's
    /// `package_def` decides from the HOW's `archetypes.parametric`.
    pub is_role: bool,
}

/// What a loaded unit provides to the parse of the `use` that loaded it
/// (ADR-17558 §2.2): the routines it exports under the tags the `use`
/// imports, the declarators of its `EXPORTHOW` (`DECLARE`/`SUPERSEDE`),
/// a BEGIN-time merge included, and the types its own body declared.
#[derive(Default)]
pub struct LoadedFacts {
    pub exports: Vec<LoadedExport>,
    pub declarators: Vec<LoadedDeclarator>,
    /// The fully qualified names of the types (packages, classes, roles,
    /// enums, subsets) the module's own body declared, not its
    /// dependencies'. Sorted.
    pub types: Vec<String>,
    /// The variables and constants the module exports under the `use`'s
    /// tags, as its export table spells them (`x` for `$x`, `@list`, `K`).
    /// Sorted.
    pub vars: Vec<String>,
    /// Every variable and constant the module's export table lists, under
    /// any tag, with its tags: the export key (`x` for `$x`, `@list`, `\K`
    /// for a constant `K`). The block-scoped `use` binds the ones its tags
    /// import (ADR-17558 §7.28).
    pub table_vars: Vec<(String, Vec<String>)>,
    /// The literal keys of the map a `sub EXPORT` returned for this `use`
    /// that name no type (`'$x'`, `'@x'`, `'vrai'`).
    pub hook_vars: Vec<String>,
    /// Every key of that map, as written (`'&describe'`).
    pub hook_keys: Vec<String>,
}

/// Implemented by the interpreter that compiles and will run a unit.
pub trait CompileTimeLoader {
    /// Load the module `request` names, without importing it.
    fn load_use(&mut self, request: &UseRequest<'_>) -> LoadOutcome;

    /// The facts of `module`, which this loader has loaded, that a `use` of
    /// it with `import_tags` imports (`None`: the `use`'s arguments go to a
    /// `sub EXPORT`, so every tag counts). `site` is the `use`'s parse site
    /// (`0`: none): the map a `sub EXPORT` returned for that site adds the
    /// routines it binds, whatever names it computed.
    fn loaded_facts(
        &mut self,
        module: &str,
        import_tags: Option<&[String]>,
        site: u32,
    ) -> LoadedFacts;

    /// The slang `module` activated when this loader loaded it for a `use`
    /// with the literal arguments `args` (ADR-17558 slice 4): what its
    /// `define_slang` registered. `None` when this loader activated no slang
    /// for that `use` (it did not take the `use`, or the slang needs a host).
    fn slang_activation(
        &mut self,
        module: &str,
        args: Option<&[crate::slang_link::SlangUseArg]>,
    ) -> Option<crate::slang_link::SlangActivation>;

    /// Run `begin`, a statement-form `BEGIN` phaser of the unit's top level
    /// that the parser just finished, now, when running it ahead of the
    /// unit's frame is unobservable (ADR-17558 slice 5), given what of the
    /// unit it may reach (`unit`).
    fn run_begin(&mut self, begin: &crate::ast::Stmt, unit: &UnitAtParse<'_>) -> BeginOutcome;

    /// Register `paths`, the folded paths of a top-level `use lib` of the
    /// program the parser just finished, in the interpreter's `$*REPO` now, as
    /// rakudo does at BEGIN time (ADR-20414 A2). Whether it did: only the
    /// program's own parse applies one.
    fn apply_use_lib(&mut self, paths: &[String]) -> bool;

    /// Run one production of a slang this loader hosts (ADR-17558 slice 4b):
    /// the slang's token, or its action over `request.node`, with
    /// `back_call` answering the core productions the token reaches back for.
    fn run_slang_hook(
        &mut self,
        request: crate::slang_link::HookRequest,
        back_call: &mut crate::slang_link::BackCall<'_>,
    ) -> crate::slang_link::HostAnswer;

    /// The installation stamp of a `multi` candidate the parser just finished
    /// at the program's top level: rakudo installs a candidate when the parser
    /// reaches it, so it ranks against the candidates of the modules loaded
    /// at parse time in source order (ADR-17558 slice 5b). `None` when the
    /// stamp would not outlive this process's parse (a module's compile can
    /// be precompiled) or this loader does not run the unit.
    fn reserve_decl_order(&mut self) -> Option<u64>;

    /// Install `decl`, a `sub` declaration of the unit's top level that
    /// parse-time code needs (a `use M &name`), now, when its body reaches
    /// nothing of the unit (ADR-19959 slice 1): rakudo installs a routine when
    /// the parser reaches it. The unit adopts the installed routine when it
    /// runs. Whether it was installed.
    fn install_sub(&mut self, decl: &crate::ast::Stmt) -> bool;

    /// Perform the import of `use_stmt`, a `use` of the unit's top level this
    /// loader loaded at parse time, now (ADR-17558 §7.19): rakudo imports at
    /// BEGIN time, so code that runs during the rest of the parse sees the
    /// imported names. The prologue's import of the same `use` finds it done.
    fn import_use(&mut self, use_stmt: &crate::ast::Stmt) -> Result<(), ParseFailure>;

    /// Declare and compose `decl`, a package declaration the parser just
    /// closed whose body ran a declarator slang action in process, now, as
    /// rakudo composes a package when its body closes (ADR-19959 slice 2):
    /// the action's effects and the package's `compose` then interleave as on
    /// rakudo. The unit adopts the composed package when it runs. Whether it
    /// was composed.
    /// `uses` are the unit's parse-time `use` statements before it, which
    /// the declaration may need (an `EXPORTHOW` declarator's HOW).
    /// `declarative`: the declaration ran no action, and composes because
    /// it is a purely declarative package of the program's top level
    /// (#20243); only the program's own parse takes such one.
    fn compose_package(
        &mut self,
        decl: &crate::ast::Stmt,
        uses: &[crate::ast::Stmt],
        declarative: bool,
        role_index: usize,
    ) -> bool;

    /// Record a `:ver<…>` / `:auth<…>` / `:api<…>` adverb of a package the
    /// parse composed, as the unit's `__MUTSU_SET_META__` does when it runs,
    /// so a parse-time `BEGIN` sees it (#22101).
    fn set_type_metadata(&mut self, type_name: &str, key: &str, value: &crate::ast::Literal);

    /// The routine `&name` resolves to at this point of the parse: one the
    /// unit installed at parse time or one an earlier parse-time `use`
    /// imported (ADR-19959 slice 1).
    fn parse_time_routine(&mut self, name: &str) -> Option<crate::ast::Literal>;

    /// Forget that the parse composed the package `name`, so each of the
    /// unit's declarations of it registers when it runs: a name the unit
    /// declares a second time, which no single composed package stands for.
    fn forget_composed_package(&mut self, name: &str);

    /// The routine value of `decl`, a `sub` a block of the unit declares,
    /// for a `use M &name` (#20289); `None` when its body reaches more than
    /// a parse-time install takes.
    fn scope_sub_value(&mut self, decl: &crate::ast::Stmt) -> Option<crate::ast::Literal>;

    /// Whether the parse composed a package of this (qualified) name, which
    /// the unit adopts (ADR-19959 §2.1).
    fn composed_package(&mut self, name: &str) -> bool;

    /// Register the shared part of `decl`, a `my enum` of the program the
    /// parser just finished, as its run-time registration would, and give
    /// the registry key it is under; `None` when the program's parse is not
    /// the one in progress, or the name is taken by something else
    /// (ADR-20414).
    fn register_lexical_enum(&mut self, decl: &crate::ast::Stmt) -> Option<String>;

    /// Whether a declaration the parser finishes at the top level is
    /// installed for this loader's unit at parse time, as far as the order of
    /// later `use` loads goes: the same units [`Self::reserve_decl_order`]
    /// stamps for.
    fn installs_at_parse(&mut self) -> bool;

    /// Whether a value-position `BEGIN` (`my $x = BEGIN EXPR`) the parser
    /// finishes runs now: in the program's own parse and in a module's
    /// (ADR-21056 M1).
    fn runs_value_begins_at_parse(&mut self) -> bool;
}

/// The internal routine trait that carries a stamp [`reserve_decl_order`]
/// handed out, from the parse to the candidate's registration.
pub const PARSE_DECL_ORDER_TRAIT: &str = "__decl_order";

/// The internal routine trait that carries how deep the scope declaring a
/// `multi` candidate is nested (`FunctionDef::scope_depth`), from the parse
/// to the candidate's registration.
pub const PARSE_SCOPE_DEPTH_TRAIT: &str = "__scope_depth";

/// The internal routine trait that carries the stamp [`reserve_decl_order`]
/// handed out when the parser finished a nested scope's `multi` candidate
/// (`FunctionDef::parse_order`), from the parse to its registration: where
/// the scope's derived family is made (#21049).
pub const PARSE_SCOPE_ORDER_TRAIT: &str = "__scope_order";

/// Whether `name` is one of the internal traits the parse stamps on a
/// routine declaration ([`PARSE_DECL_ORDER_TRAIT`],
/// [`PARSE_SCOPE_DEPTH_TRAIT`], [`PARSE_SCOPE_ORDER_TRAIT`]): no trait the
/// program wrote.
// Cost: O(1).
pub fn is_parse_stamp_trait(name: &str) -> bool {
    name == PARSE_DECL_ORDER_TRAIT
        || name == PARSE_SCOPE_DEPTH_TRAIT
        || name == PARSE_SCOPE_ORDER_TRAIT
}

thread_local! {
    /// The loaders whose parse is in progress on this thread, innermost last.
    /// `None` marks a parse that must not load: a static scan nested in a
    /// loading parse, or the loader that is already running.
    static LOADERS: RefCell<Vec<Option<*mut dyn CompileTimeLoader>>> =
        const { RefCell::new(Vec::new()) };
    /// The load failure that made the parse in progress fail, for the parse's
    /// caller to report instead of the parser's own error text.
    static FAILURE: RefCell<Option<ParseFailure>> = const { RefCell::new(None) };
}

/// RAII registration of the loader for one parse.
#[must_use = "the loader is only reachable while the guard is alive"]
pub struct LoaderGuard {
    depth: usize,
}

impl LoaderGuard {
    /// Make `loader` the loader of the parse that runs while the guard lives.
    ///
    /// # Safety
    /// `loader` must stay valid for the lifetime of the guard, and the caller
    /// must not otherwise access it until the guard is dropped: callers derive
    /// the pointer from the live `&mut Interpreter` that is about to parse,
    /// and only call the parser (which does not hold the interpreter) until
    /// the parse returns. The loader is re-borrowed only inside [`load_use`],
    /// with its stack entry marked busy, so a nested parse can reach the same
    /// interpreter only through a pointer it pushes itself, derived from the
    /// re-borrow that is live at that point.
    pub unsafe fn push(loader: *mut dyn CompileTimeLoader) -> LoaderGuard {
        LOADERS.with(|stack| {
            let mut stack = stack.borrow_mut();
            stack.push(Some(loader));
            LoaderGuard { depth: stack.len() }
        })
    }

    /// Keep the parse that runs while the guard lives from loading anything
    /// (a module's static export scan).
    // Cost: O(1).
    pub fn suppress() -> LoaderGuard {
        LOADERS.with(|stack| {
            let mut stack = stack.borrow_mut();
            stack.push(None);
            LoaderGuard { depth: stack.len() }
        })
    }
}

impl Drop for LoaderGuard {
    fn drop(&mut self) {
        LOADERS.with(|stack| stack.borrow_mut().truncate(self.depth - 1));
    }
}

/// Ask this thread's current loader to load the module of a finished `use`.
// Cost: O(1) when there is no loader; the module load otherwise.
pub fn load_use(request: &UseRequest<'_>) -> LoadOutcome {
    with_loader(|loader| loader.load_use(request)).unwrap_or(LoadOutcome::NotTaken)
}

/// The facts of `module`, which this thread's current loader loaded for the
/// `use` being parsed at parse site `site` (`0`: none); `None` when no loader
/// is reachable.
// Cost: O(1) when there is no loader; the loader's fact read otherwise.
pub fn loaded_facts(
    module: &str,
    import_tags: Option<&[String]>,
    site: u32,
) -> Option<LoadedFacts> {
    with_loader(|loader| loader.loaded_facts(module, import_tags, site))
}

/// The slang this thread's current loader activated for a `use` of `module`
/// with the literal arguments `args`; `None` when no loader is reachable or it
/// activated none.
// Cost: O(1) when there is no loader; the loader's lookup otherwise.
pub fn slang_activation(
    module: &str,
    args: Option<&[crate::slang_link::SlangUseArg]>,
) -> Option<crate::slang_link::SlangActivation> {
    with_loader(|loader| loader.slang_activation(module, args)).flatten()
}

/// Ask this thread's current loader to run a finished unit-level `BEGIN`.
// Cost: O(1) when there is no loader; the phaser's analysis and run otherwise.
pub fn run_begin(begin: &crate::ast::Stmt, unit: &UnitAtParse<'_>) -> BeginOutcome {
    with_loader(|loader| loader.run_begin(begin, unit)).unwrap_or(BeginOutcome::NotTaken)
}

/// Ask this thread's current loader to register a top-level `use lib`'s
/// folded paths in `$*REPO` now (see [`CompileTimeLoader::apply_use_lib`]).
/// No loader, nothing registered: a parse-only path executes nothing (§2.5).
// Cost: O(1) when there is no loader; O(p) otherwise, p = `paths`.
pub fn apply_use_lib(paths: &[String]) -> bool {
    with_loader(|loader| loader.apply_use_lib(paths)).unwrap_or(false)
}

/// Ask this thread's current loader to install a `sub` declaration of the
/// unit's top level the parser just finished (see
/// [`CompileTimeLoader::install_sub`]).
// Cost: O(1) when there is no loader; the analysis and the install otherwise.
pub fn install_sub(decl: &crate::ast::Stmt) -> bool {
    with_loader(|loader| loader.install_sub(decl)).unwrap_or(false)
}

/// Ask this thread's current loader to import a top-level `use` it loaded at
/// parse time (see [`CompileTimeLoader::import_use`]). No loader, no import:
/// a parse-only path executes nothing (§2.5).
// Cost: O(1) when there is no loader; the import otherwise.
pub fn import_use(use_stmt: &crate::ast::Stmt) -> Result<(), ParseFailure> {
    with_loader(|loader| loader.import_use(use_stmt)).unwrap_or(Ok(()))
}

/// Ask this thread's current loader to compose a package declaration the
/// parser just closed (see [`CompileTimeLoader::compose_package`]).
// Cost: O(1) when there is no loader; the package's registration otherwise.
pub fn compose_package(
    decl: &crate::ast::Stmt,
    uses: &[crate::ast::Stmt],
    declarative: bool,
    role_index: usize,
) -> bool {
    with_loader(|loader| loader.compose_package(decl, uses, declarative, role_index))
        .unwrap_or(false)
}

/// See [`CompileTimeLoader::set_type_metadata`].
// Cost: O(1) when there is no loader; one table write otherwise.
pub fn set_type_metadata(type_name: &str, key: &str, value: &crate::ast::Literal) {
    with_loader(|loader| loader.set_type_metadata(type_name, key, value));
}

/// See [`CompileTimeLoader::scope_sub_value`].
// Cost: O(1) when there is no loader; the routine's analysis and compile.
pub fn scope_sub_value(decl: &crate::ast::Stmt) -> Option<crate::ast::Literal> {
    with_loader(|loader| loader.scope_sub_value(decl)).flatten()
}

/// See [`CompileTimeLoader::register_lexical_enum`].
// Cost: O(1) when there is no loader; O(v) otherwise, v = the variants.
pub fn register_lexical_enum(decl: &crate::ast::Stmt) -> Option<String> {
    with_loader(|loader| loader.register_lexical_enum(decl)).flatten()
}

/// Whether this thread's current loader's parse composed a package named
/// `name` (see [`CompileTimeLoader::composed_package`]).
// Cost: O(1).
pub fn composed_package(name: &str) -> bool {
    with_loader(|loader| loader.composed_package(name)).unwrap_or(false)
}

/// See [`CompileTimeLoader::forget_composed_package`].
// Cost: O(1).
pub fn forget_composed_package(name: &str) {
    with_loader(|loader| loader.forget_composed_package(name));
}

/// The routine `&name` resolves to at this point of the parse (see
/// [`CompileTimeLoader::parse_time_routine`]).
// Cost: O(1) when there is no loader; one lookup otherwise.
pub fn parse_time_routine(name: &str) -> Option<crate::ast::Literal> {
    with_loader(|loader| loader.parse_time_routine(name)).flatten()
}

/// Ask this thread's current loader to run a production of a slang it hosts.
// Cost: O(1) when there is no loader; the production otherwise.
pub fn run_slang_hook(
    request: crate::slang_link::HookRequest,
    back_call: &mut crate::slang_link::BackCall<'_>,
) -> crate::slang_link::HostAnswer {
    with_loader(|loader| loader.run_slang_hook(request, back_call))
        .unwrap_or_else(|| Err("the slang's host is not reachable from this parse".to_string()))
}

/// Ask this thread's current loader for the installation stamp of a `multi`
/// candidate the parser just finished (see
/// [`CompileTimeLoader::reserve_decl_order`]).
// Cost: O(1).
pub fn reserve_decl_order() -> Option<u64> {
    with_loader(|loader| loader.reserve_decl_order()).flatten()
}

/// Whether this thread's current loader installs a finished top-level
/// declaration at parse time (see [`CompileTimeLoader::installs_at_parse`]).
// Cost: O(1).
pub fn installs_at_parse() -> bool {
    with_loader(|loader| loader.installs_at_parse()).unwrap_or(false)
}

/// See [`CompileTimeLoader::runs_value_begins_at_parse`].
// Cost: O(1).
pub fn runs_value_begins_at_parse() -> bool {
    with_loader(|loader| loader.runs_value_begins_at_parse()).unwrap_or(false)
}

/// Whether this thread has a loader reachable for the parse in progress (see
/// [`with_loader`]): a `use` the parser reaches may load at parse time.
// Cost: O(1).
pub fn loader_reachable() -> bool {
    with_loader(|_| ()).is_some()
}

/// Run `call` on this thread's innermost loader, if one is reachable: none
/// while a `NoExecuteGuard` is held, none for a parse that pushed no loader or
/// a suppressing entry.
// Cost: O(1) besides `call`.
fn with_loader<T>(call: impl FnOnce(&mut dyn CompileTimeLoader) -> T) -> Option<T> {
    if crate::parser::no_execute::no_execute() {
        return None;
    }
    // Take the innermost loader out for the extent of the call, so the
    // re-borrow below is the only path to it.
    let (index, loader) = LOADERS.with(|stack| {
        let mut stack = stack.borrow_mut();
        let index = stack.len().checked_sub(1)?;
        stack[index].take().map(|loader| (index, loader))
    })?;
    // SAFETY: the pointer was pushed by `LoaderGuard::push`, whose contract
    // keeps it valid and otherwise unused while its guard lives; the guard
    // outlives this call (it is dropped only after the parse that called us
    // returns). The entry is `None` until we put it back, so no other call
    // can re-borrow it while this `&mut` is live.
    let outcome = call(unsafe { &mut *loader });
    LOADERS.with(|stack| {
        if let Some(slot) = stack.borrow_mut().get_mut(index) {
            *slot = Some(loader);
        }
    });
    Some(outcome)
}

/// Record the load failure that is failing the parse in progress.
// Cost: O(1).
pub fn note_failure(error: ParseFailure) {
    FAILURE.with(|slot| *slot.borrow_mut() = Some(error));
}

/// The load failure that failed the parse that just returned, if one did.
// Cost: O(1).
pub fn take_failure() -> Option<ParseFailure> {
    FAILURE.with(|slot| slot.borrow_mut().take())
}
