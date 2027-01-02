//! The compile-time name checks an `EVAL`'d snippet goes through before it
//! runs: calls to routines that are declared only after a `BEGIN` that uses
//! them, illegally post-declared types, calls to undeclared routines and
//! undeclared bareword names.
//!
//! Every walk is the typed AST visitor (ADR-0137), so a name is judged in
//! every position rakudo judges it — a routine body, a method of a class, a
//! closure, a parameter default — not only at the snippet's top level.

use super::package_type_names::{PackageTypes, package_with_body};
use super::undeclared_routines::scope_blind_declared_names;
use super::*;
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmt, walk_stmts};

/// Statement keywords and terms the parser can leave as a `BareWord` that do
/// not name a symbol, so an undeclared-name check must not report them.
const NON_SYMBOL_BAREWORDS: &[&str] = &[
    "NaN",
    "Inf",
    "Empty",
    "True",
    "False",
    "Nil",
    "Any",
    "Mu",
    "self",
    "given",
    "when",
    "default",
    "if",
    "elsif",
    "else",
    "unless",
    "with",
    "without",
    "orwith",
    "for",
    "while",
    "until",
    "loop",
    "repeat",
    "do",
    "try",
    "anon",
    "my",
    "our",
    "has",
    "state",
    "sub",
    "method",
    "submethod",
    "multi",
    "proto",
    "only",
    "class",
    "role",
    "grammar",
    "token",
    "rule",
    "regex",
    "module",
    "package",
    "enum",
    "subset",
    "constant",
    "return",
    "leave",
    "last",
    "next",
    "redo",
    "succeed",
    "proceed",
    "die",
    "fail",
    "is",
    "does",
    "of",
    "where",
    "but",
    "use",
    "no",
    "need",
    "require",
    "import",
    "lazy",
    "eager",
    "hyper",
    "race",
    "sink",
    "react",
    "supply",
    "whenever",
    // A core routine; outside `react`/`supply` it fails at run time.
    "done",
    "start",
    "gather",
    "take",
    "quietly",
    "now",
    "time",
    "rand",
    "pi",
    "e",
    "tau",
    "i",
    "IterationEnd",
];

/// Rakudo core names mutsu builds lazily or only as the result of a method
/// (`REPL` is registered on first use, `Mu.WALK` returns a `WalkList`), so no
/// type registry knows them before the program runs. `GLOBALish` is the
/// compiler's name for the unit's `GLOBAL`.
const CORE_CLASSES_REGISTERED_ON_USE: &[&str] = &[
    "REPL",
    "WalkList",
    "GLOBALish",
    "PROCESS",
    "Raku::Compiler",
];

/// Whether `name` is one of [`CORE_CLASSES_REGISTERED_ON_USE`].
// Cost: O(k), k = length of the list.
pub(super) fn is_core_class_registered_on_use(name: &str) -> bool {
    CORE_CLASSES_REGISTERED_ON_USE.contains(&name)
}

/// A keyword or core term the parser can leave where a symbol would be.
// Cost: O(k), k = length of the keyword list.
pub(super) fn is_core_term(name: &str) -> bool {
    NON_SYMBOL_BAREWORDS.contains(&name)
}

/// The modules a subtree names (`use`/`need`/`import`/`require`).
#[derive(Default)]
struct ModuleNames {
    names: HashSet<String>,
}

impl<'ast> Visit<'ast> for ModuleNames {
    fn visit_name(&mut self, name: &str, kind: NameKind) {
        if kind == NameKind::Module {
            self.names.insert(name.to_string());
        }
    }

    // `require Module` declares the name `Module` for the statements after it.
    fn visit_expr(&mut self, expr: &'ast Expr) {
        if let Expr::Call { name, args, .. } = expr
            && *name == crate::sym!("require")
            && let Some(Expr::Literal(module)) = args.first()
            && let crate::ast::LitView::Package(module) = module.view()
        {
            self.names.insert(module.resolve());
        }
        walk_expr(self, expr);
    }
}

/// The constants, value terms and types the `use`s of a subtree import, by
/// the parse-time scan of each module: what a `use` declares as lexicals of the
/// scope holding it (`Compiler::bind_block_imported_vars`).
#[derive(Default)]
struct ImportedTerms {
    names: HashSet<String>,
}

impl<'ast> Visit<'ast> for ImportedTerms {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::Use {
            module,
            tags,
            arg: None,
            condition: None,
            ..
        } = stmt
        {
            self.names.extend(
                crate::parser::scanned_exported_vars(module)
                    .iter()
                    .flat_map(|vars| vars.iter())
                    .filter(|var| var.term && var.imported_by(tags))
                    .map(|var| var.name.clone()),
            );
            self.names.extend(
                crate::parser::scanned_exported_types(module)
                    .iter()
                    .flat_map(|types| types.iter())
                    .filter(|ty| ty.imported_by(tags))
                    .map(|ty| ty.name.clone()),
            );
        }
        walk_stmt(self, stmt);
    }
}

/// The first bareword term that names nothing in scope.
/// Whether a statement list imports names the walk cannot see (see
/// `UndeclaredName::opaque`).
pub(super) type OpaqueList = dyn Fn(&[Stmt]) -> bool;

struct UndeclaredName<'a> {
    interp: &'a Interpreter,
    /// Everything the unit declares, scope-blind (the safe direction: a name
    /// declared anywhere is never reported).
    declared: &'a HashSet<String>,
    /// The unit's top-level variables, with their sigils.
    own: HashSet<String>,
    /// Which of them are types of a package's body, known only there.
    package_types: PackageTypes,
    /// The packages whose body the walk is in, outermost first.
    open_packages: Vec<Symbol>,
    found: Option<String>,
    /// Keep scanning past the first hit and record every undeclared name
    /// (`all`), for a message that lists them.
    collect_all: bool,
    /// The walk is past a `unit module` header.
    unit_package: bool,
    all: Vec<(String, i64)>,
    /// The unit is at language revision 6.e (`use v6.e.PREVIEW`).
    revision_6e: bool,
    /// Judge only capitalised (type-like) names. The mainline leaves a
    /// lowercase term to the undeclared-routine check: rakudo reports one as
    /// an undeclared routine, and the parser leaves several lowercase
    /// keywords and regex names as barewords.
    type_like_only: bool,
    /// The line of the statement being walked, for the mainline's message.
    line: i64,
    found_line: i64,
    /// The import sets the unit's own top-level `use`s fill (the pre-run
    /// bound its routines there, not in the registry or the env).
    unit_sets: Vec<Symbol>,
    /// A statement list below the unit's own that this answers for imports
    /// names the walk cannot see (a `use` in it): the walk does not judge
    /// the names in it (#13441).
    opaque: Option<&'a OpaqueList>,
}

impl UndeclaredName<'_> {
    /// Whether the unit declares `name` where the walk is: anywhere, or, for a
    /// type of a package's body, in that body.
    // Cost: O(1) expected, plus `PackageTypes::hides` for a declared name.
    fn declares(&self, name: &str) -> bool {
        self.declared.contains(name) && !self.package_types.hides(name, &self.open_packages)
    }

    fn is_known(&self, name: &str) -> bool {
        let interp = self.interp;
        // A definite/undefined type object (`Str:D`, `K:U`, `Int:_`) is known
        // exactly when its base type is (#10814).
        if let (base, Some(_)) = crate::runtime::types::strip_type_smiley(name)
            && !base.is_empty()
        {
            return self.is_known(base);
        }
        // A parameterised type (`Tree[Type]`) is known when its base type is.
        if let Some(open) = name.find('[')
            && open > 0
            && name.ends_with(']')
        {
            return self.is_known(&name[..open]);
        }
        // `Format`, `Formatter` and `Formatter::Syntax` are 6.e-only types:
        // below 6.e a name nothing in the unit declares is undeclared.
        if matches!(name, "Format" | "Formatter" | "Formatter::Syntax")
            && !self.declares(name)
            && !self.revision_6e
        {
            return false;
        }
        // A keyword is no module's declaration: a module exporting a term named
        // `self` (an enum key) does not make a method's `self` undeclared (#17243).
        if is_core_term(name) {
            return true;
        }
        // A module's own declaration resolves only where that module is
        // merged (ADR-11136); the snippet may merge it itself (`use M; C`).
        // A routine of that spelling in scope is still known: the module's
        // type is hidden, not the name (#17087).
        if interp.module_name_hidden_here(name)
            || Symbol::lookup(name)
                .is_some_and(|sym| interp.main_type_hidden_in_unit(interp.current_unit, sym))
        {
            return self.declares(name)
                || interp.lexical_type_in_scope(name).is_some()
                || interp.has_function(name)
                || interp.has_multi_function_unindexed(name)
                || interp.env().contains_key(&format!("&{name}"));
        }
        is_core_term(name)
            // Package-qualified names are looked up elsewhere.
            || crate::qualified::is_qualified_str(name)
            || self.declares(name)
            || interp.has_type(name)
            || interp.types.has_class(name)
            // A `my` type of a scope around the `EVAL`, whose env entry a
            // `$` variable of the spelling holds (#12109).
            || interp.lexical_type_beside_variable(name)
            // A top-level `package`/`module` another thread declared: its
            // GLOBAL entry is world state (ADR-17216), its env binding is not.
            || interp.types.is_bare_package_decl(name)
            || interp.has_function(name)
            || interp.has_multi_function_unindexed(name)
            // A type of the CORE setting mutsu has no registry entry for
            // (`NQPMatchRole`, which EEL's `&make` tests against, #16888).
            || crate::core_type_names::contains(name)
            // A routine an enclosing block's `use` bound in its lexical import
            // set, not in the registry (ADR-8751).
            || interp.lexically_imported_routine(name)
            || (!self.unit_sets.is_empty()
                && interp
                    .module.lexical_import_binding(&self.unit_sets, Symbol::intern(name))
                    .is_some())
            // The env entry `_` is the topic `$_`, never a term: a sigilless
            // `_` lives under its term key `\_` (ADR-12441).
            || (name != "_" && interp.env_holds_term(name, &self.own))
            || interp.env().contains_key(&format!("&{name}"))
            // An enum key in the bare-name namespace: one the caller's scope
            // declared (env), or a loaded module's top-level key visible from
            // the running package (`module_toplevel.enum_keys`, #11818).
            || interp.enum_bare_value(name).is_some()
            // A key a loaded module declares; which one is not asked.
            || self.type_like_only && interp.module.module_toplevel.enum_keys.read().contains_name(name)
            // A variant of a core enum (`Same`) reads in every scope, a module
            // routine's `EVAL` included, whose env is not the caller's.
            || Interpreter::is_builtin_enum_variant(name)
            // An in-scope sigil-less constant (#9962).
            || interp.term_binding(name).is_some()
            // `our`-scoped constants/variables installed in the package
            // survive in `our_vars` even after their lexical block exits.
            || !self.own.contains(&format!("${name}")) && interp.has_our_term(name)
            // A file-scope constant of the running routine's own module.
            || interp.module_scope_lexical(name).is_some()
            // A type of the running package's own (a module routine's
            // `EVAL 'Bar'` for its `class Bar`).
            || interp.resolve_type_in_current_package(name).is_some()
            // The running package itself (`unit module Foo`'s `Foo`).
            || crate::qualified::package_ancestors(interp.current_package_sym())
                .any(|p| p.as_str() == name)
            || (crate::runtime::enum_bare_names::enum_bare_keys_in_use()
                && interp
                    .module_scope_lexical(&crate::runtime::enum_bare_names::enum_bare_key(name))
                    .is_some())
            || Interpreter::is_builtin_type(name)
            || crate::builtin_types::catalog::builtin_type_info(name).is_some()
            || Interpreter::is_pseudo_package_name(name)
            // The `RakuAST` namespace root.
            || crate::rakuast::is_registered_type_object(name)
            || is_core_class_registered_on_use(name)
            || Interpreter::is_implicit_zero_arg_builtin(name)
            || Interpreter::is_builtin_function(name)
            || super::system_eval_names::EVAL_KNOWN_ROUTINE_NAMES.contains(&name)
            || crate::parser::is_imported_function(name)
            || crate::parser::is_imported_value_term(name)
            // `GLOBAL::<Name> := Name` published a type to every scope.
            || !self.own.contains(&format!("${name}"))
                && Interpreter::stash_lookup_term(
                    &interp.package_stash_value_ref_for_type("GLOBAL"),
                    name,
                )
                .is_some()
    }
}

/// Whether an undeclared `name` is judged with the type names: a capitalised
/// one, or a C constant (`__FILE__`). Other names with two underscores in
/// front are the compiler's.
// Cost: O(l), l = length of the name.
fn reads_as_type(name: &str) -> bool {
    let inner = name
        .strip_prefix("__")
        .and_then(|rest| rest.strip_suffix("__"))
        .filter(|inner| !inner.contains('_') && *inner != "DYNAMIC");
    inner.unwrap_or(name).starts_with(|c: char| c.is_ascii_uppercase())
}

impl UndeclaredName<'_> {
    /// Judges `name` as the bare name to the left of a `=`. A lowercase one is
    /// the undeclared-routine check's.
    // Cost: as `is_known`, and `note`.
    fn assigned(&mut self, name: &str) {
        if reads_as_type(name) && !self.is_known(name) {
            self.note(name);
        }
    }

    /// Records an undeclared name at the line the walk is on.
    // Cost: O(u), u = the names recorded.
    fn note(&mut self, name: &str) {
        if self.found.is_none() {
            self.found = Some(name.to_string());
            self.found_line = self.line;
        }
        // rakudo reports a term at its last use.
        if self.collect_all {
            match self.all.iter_mut().find(|(n, _)| n == name) {
                Some(seen) => seen.1 = self.line,
                None => self.all.push((name.to_string(), self.line)),
            }
        }
    }
}

impl<'ast> Visit<'ast> for UndeclaredName<'_> {
    fn visit_stmts(&mut self, body: &'ast [Stmt]) {
        if self.opaque.is_some_and(|opaque| opaque(body)) {
            return;
        }
        crate::ast_visit::walk_stmts(self, body);
    }

    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found.is_some() && !self.collect_all {
            return;
        }
        if let Stmt::SetLine(n, _) = stmt {
            self.line = *n;
        }
        // A method hoisted out of a nested block: the block still has its
        // code, where the names of the block are in scope.
        if let Stmt::MethodDecl {
            nested_capture_index: Some(_),
            ..
        } = stmt
        {
            return;
        }
        self.unit_package |= matches!(stmt, Stmt::Package { is_unit: true, .. });
        // `also is TRAIT(ARG);` in a `unit module` names a trait.
        if self.unit_package
            && let Stmt::Expr(Expr::InfixFunc { right, .. }) = stmt
            && crate::parser::stmt_also_is(stmt).is_some()
        {
            for argument in &right[1..] {
                self.visit_expr(argument);
            }
            return;
        }
        if let Stmt::Assign {
            name,
            target_is_sigilless: true,
            ..
        } = stmt
        {
            self.assigned(name);
        }
        let package = package_with_body(stmt);
        self.open_packages.extend(package);
        walk_stmt(self, stmt);
        if package.is_some() {
            self.open_packages.pop();
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found.is_some() && !self.collect_all {
            return;
        }
        if let Expr::BareWord(name) = expr
            && (!self.type_like_only || reads_as_type(name))
            && !self.is_known(name)
        {
            self.note(name);
            return;
        }
        // `say Foo = 3`, `Foo := 3`
        if let Expr::AssignExpr { name, .. } = expr
            && let Some(name) = name.strip_prefix('\\')
        {
            self.assigned(name);
        }
        walk_expr(self, expr);
    }

    fn visit_name(&mut self, name: &str, kind: crate::ast_visit::NameKind) {
        // `FOO(1)`, `say FOO "a"`: the routine scan of a mainline leaves the
        // capitalised callees, most of which are coercions to a type.
        if self.type_like_only
            && self.collect_all
            && matches!(
                kind,
                crate::ast_visit::NameKind::Call | crate::ast_visit::NameKind::CodeVar
            )
            && reads_as_type(name)
            && !name.contains([':', '[', '?', '*', '!', '.'])
            && !crate::ast::PhaserKind::is_phaser_keyword(name)
            && !self.is_known(name)
        {
            self.note(name);
        }
    }

    fn visit_regex_node(&mut self, node: &'ast crate::regex_tree::RegexNode) {
        // `<value:sym<number>>` keeps its `:sym<number>` adverb as the
        // argument `sym<number>`, whose `sym` is no term.
        if let crate::regex_tree::RegexNode::Subrule {
            args: Some(args), ..
        }
        | crate::regex_tree::RegexNode::SubruleAlias {
            args: Some(args), ..
        } = node
            && args.sym_adverb().is_some()
        {
            return;
        }
        crate::ast_visit::walk_regex_node(self, node);
    }
}

/// The first `enum` of a unit whose body has to run to tell its keys
/// (`enum E (<a b>.reverse)`): any bareword after it may be one of them, but
/// none in the body itself is.
#[derive(Default)]
struct ComputedEnum<'ast> {
    body: Option<&'ast Expr>,
}

impl<'ast> Visit<'ast> for ComputedEnum<'ast> {
    // Cost: O(v) at an enum, v = its variants.
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::EnumDecl { variants, .. } = stmt
            && self.body.is_none()
            && !crate::parser::enum_value_names_are_complete(variants)
        {
            self.body = variants.iter().find_map(|(_, body)| body.as_ref());
        }
        walk_stmt(self, stmt);
    }
}

impl Interpreter {
    /// Every undeclared bareword term (`collect_all`), else only the first:
    /// a bareword of `stmts` that names nothing in `declared` or in the
    /// interpreter's scope, with the line it is on.
    // Cost: O(n * l), n = size of the unit's AST, l = cost of one
    // registry/env lookup; the scan no longer stops at the first hit when
    // `collect_all`.
    pub(super) fn undeclared_names(
        &self,
        stmts: &[Stmt],
        declared: &HashSet<String>,
        type_like_only: bool,
        collect_all: bool,
    ) -> Vec<(String, i64)> {
        self.undeclared_names_in(stmts, declared, type_like_only, collect_all, None)
    }

    /// [`Self::undeclared_names`], skipping the statement lists `opaque`
    /// answers for.
    // Cost: as `undeclared_names`, plus `opaque` per statement list.
    pub(super) fn undeclared_names_in(
        &self,
        stmts: &[Stmt],
        declared: &HashSet<String>,
        type_like_only: bool,
        collect_all: bool,
        opaque: Option<&OpaqueList>,
    ) -> Vec<(String, i64)> {
        let revision_6e = crate::parser::current_language_version().starts_with("6.e")
            || stmts.iter().any(|stmt| {
                matches!(stmt, Stmt::LanguageVersion { version } if version.starts_with("6.e"))
            });
        let mut scan = UndeclaredName {
            interp: self,
            declared,
            own: super::undeclared_routines::unit_variables(stmts),
            package_types: PackageTypes::of_unit(stmts),
            open_packages: Vec::new(),
            found: None,
            collect_all,
            unit_package: false,
            all: Vec::new(),
            revision_6e,
            type_like_only,
            line: 1,
            found_line: 1,
            unit_sets: crate::compiler::Compiler::eval_unit_use_set_ids(stmts)
                .into_iter()
                .flatten()
                .chain(self.module.eval_prerun_sets.iter().copied())
                .collect(),
            opaque,
        };
        walk_stmts(&mut scan, stmts);
        if collect_all {
            scan.all
        } else {
            scan.found.map(|name| (name, scan.found_line)).into_iter().collect()
        }
    }

    /// Detect a call to an undeclared *routine* in EVAL'd code. Raku resolves
    /// routine names at compile time, so `EVAL '$x = 1; no_such_routine()'`
    /// throws X::Undeclared::Symbols *before* `$x = 1` runs. This is the
    /// mainline CHECK-time analysis (`undeclared_routines`) in its `EVAL` mode,
    /// so a call is judged in every position — a method body included — and a
    /// name resolving to a routine, type or `&name` the caller has in scope is
    /// fine.
    // Cost: see `check_eval_unit_routines`, plus `eval_declared_types`.
    pub(crate) fn check_eval_undeclared_routines(
        &self,
        stmts: &[Stmt],
    ) -> Result<(), RuntimeError> {
        self.with_eval_call_explained(stmts, |explained| {
            self.check_eval_unit_routines(stmts, explained)
        })
    }

    /// The calls of an `EVAL` unit that resolve to nothing (by name and line), judged
    /// with the same "explained" rule as [`Self::check_eval_undeclared_routines`].
    // Cost: see `check_eval_unit_routines`.
    fn eval_undeclared_call_names(&self, stmts: &[Stmt]) -> Vec<(String, i64)> {
        self.with_eval_call_explained(stmts, |explained| {
            self.undeclared_eval_calls(stmts, explained)
        })
    }

    fn with_eval_call_explained<R>(
        &self,
        stmts: &[Stmt],
        run: impl FnOnce(&dyn Fn(&str) -> bool) -> R,
    ) -> R {
        let imported = self.eval_declared_types(stmts);
        // A `sub EXPORT` hook's names are known only once it runs (see
        // `check_eval_undeclared_names`), and what such a hook installs is
        // overwhelmingly a routine or a term (`%( 'other' => 42 )`), so a
        // lowercase call is not judged; a capitalised one still is.
        // TODO: a top-level `use` of a hook module already ran before this
        // validation (`run_eval_hook_uses`); one nested in a block is still
        // only approximated by this split (#13441).
        let hook = imported.imports_through_export_hook;
        // A term a hook bound in the import sets of the blocks the `EVAL`
        // runs in (ADR-8751): a bare word of the snippet reads it.
        let hook_terms = self.active_lexical_import_hook_terms();
        // The constants the snippet's `use`s declare (`ImportedTerms`).
        let mut terms = ImportedTerms::default();
        walk_stmts(&mut terms, stmts);
        // The routines the pre-run of its top-level `use`s bound in the
        // unit's own lexical import sets (`run_eval_hook_uses`).
        let unit_sets: Vec<Symbol> = crate::compiler::Compiler::eval_unit_use_set_ids(stmts)
            .into_iter()
            .flatten()
            .chain(self.module.eval_prerun_sets.iter().copied())
            .collect();
        run(&|name: &str| {
            imported.types.contains(name)
                || (hook && name.starts_with(|c: char| c.is_lowercase()))
                || hook_terms.iter().any(|term| term == name)
                || terms.names.contains(name)
                || (!unit_sets.is_empty()
                    && (self
                        .lexical_import_operator_binding(&unit_sets, Symbol::intern(name))
                        .is_some()
                        || self
                            .lexical_import_hook_term(&unit_sets, Symbol::intern(name))
                            .is_some()))
        })
    }

    /// The variables in scope at the running `EVAL` call, with their sigils.
    // Cost: O(n), n = the names of the scopes around the call.
    fn eval_scope_variables(&self) -> impl Iterator<Item = String> + '_ {
        self.eval_scope_names()
            .iter()
            .flat_map(|scope| &scope.names)
            .filter_map(|name| {
                if name.starts_with(['@', '%']) {
                    Some(name.clone())
                } else {
                    name.starts_with(|c: char| c.is_alphabetic())
                        .then(|| format!("${name}"))
                }
            })
    }

    /// Whether a scope that has not exited declares a `my` type `name` beside a
    /// `$` variable of the spelling, which holds the env entry (#12109).
    // Cost: O(1) expected.
    pub(crate) fn lexical_type_beside_variable(&self, name: &str) -> bool {
        self.env().contains_key(name)
            && !self.types.is_name_suppressed(name)
            && self.types.registry().has_lexical_type_key_for(name)
    }

    /// Whether the bare word `name` reads the env entry of that name. A term is
    /// stored under its term key and a type under its bare name, but a `$c` has
    /// its entry under `c` too, and does not declare the term `c` (#24732).
    /// `own` holds the judged unit's own variables with their sigils
    /// (`unit_variables`): a constant or an `our` one is entered before the
    /// unit runs.
    // Cost: O(d + s log n), d = env tiers, s = the scopes around the running
    // `EVAL` call, n = their names.
    pub(crate) fn env_holds_term(&self, name: &str, own: &HashSet<String>) -> bool {
        let Some(value) = self.env().get(name) else {
            return false;
        };
        let is_variable = own.contains(&format!("${name}"))
            || self.eval_scope_names().iter().any(|scope| {
                scope
                    .names
                    .binary_search_by(|known| known.as_str().cmp(name))
                    .is_ok()
            });
        match value.view() {
            // The variable may hold a type of another name.
            ValueView::Package(package) => {
                !is_variable
                    || crate::qualified::unqualified_part(Symbol::intern(
                        &crate::value::type_arg_display_name(package.as_str()),
                    ))
                    .as_str()
                        == name
            }
            ValueView::ParametricRole { .. }
            | ValueView::CustomType(_)
            | ValueView::Mixin(..)
            | ValueView::Enum { .. }
            | ValueView::Instance { .. }
            | ValueView::Routine { .. }
            | ValueView::Sub(_) => !is_variable,
            // Plain data: a variable's, whichever scope left it here.
            _ => false,
        }
    }

    /// Reject a bareword term that names nothing — not a type, routine,
    /// constant or other declaration of this unit, nor anything the caller
    /// has in scope — anywhere in an `EVAL`'d snippet (rakudo: "Undeclared
    /// name").
    // Cost: O(n * l), n = size of the unit's AST, l = cost of one
    // registry/env lookup.
    pub(crate) fn check_eval_undeclared_names(&self, stmts: &[Stmt]) -> Result<(), RuntimeError> {
        // A slang hook's host sees none of the importing unit's classes (a
        // `mold ... do { Node.new }` body names one declared above it), so it
        // must not judge a bareword undeclared either.
        if super::slang_host::in_hook() {
            return Ok(());
        }
        // A class or sub named by a run-time value declares a name the walk cannot
        // see: no bareword of the unit is judged (as for the mainline check).
        let mut dynamic = super::undeclared_names::DynamicDeclaration::default();
        walk_stmts(&mut dynamic, stmts);
        if dynamic.found {
            return Ok(());
        }
        let mut declared = scope_blind_declared_names(stmts);
        // What the snippet's `use`/`need` statements bring in: the modules
        // themselves and the types their sources declare (`use A; A.new`).
        // They are not loaded yet when this check runs.
        let mut modules = ModuleNames::default();
        walk_stmts(&mut modules, stmts);
        declared.extend(modules.names);
        let mut imported = ImportedTerms::default();
        walk_stmts(&mut imported, stmts);
        declared.extend(imported.names);
        let types = self.eval_declared_types(stmts);
        // A `use` of a module that imports through a `sub EXPORT` hook brings
        // in whatever names the hook returns for the `use`'s arguments
        // (`use M <U>; U.k`), known only once it runs. Rakudo runs `use` at
        // compile time, so such a term is declared; the check cannot see it
        // and must not judge any bareword of the unit (the mainline
        // undeclared-routine check bails out on unseen imports the same way).
        if types.imports_through_export_hook {
            return Ok(());
        }
        declared.extend(types.types);
        declared.extend(types.packages);
        // The terms a hook bound in the import sets of the blocks the `EVAL`
        // runs in (ADR-8751): the snippet's bare words read them.
        declared.extend(self.active_lexical_import_hook_terms());
        declared.extend(self.module.eval_unit_hook_terms(stmts));
        let mut computed = ComputedEnum::default();
        walk_stmts(&mut computed, stmts);
        let mut undeclared = match computed.body {
            Some(body) => {
                self.undeclared_names(&[Stmt::Expr(body.clone())], &declared, false, true)
            }
            None => self.undeclared_names(stmts, &declared, false, true),
        };
        // The types the code of the call declares: a caller's own one of the
        // same name may be bound while it runs.
        let scopes = self.eval_scope_names();
        undeclared.retain(|(name, _)| {
            let mut packages = scopes.iter().flat_map(|scope| &scope.packages);
            !packages.any(|package| package.name == *name)
        });
        // A bareword term is a routine call to rakudo, so it is reported in one
        // "Undeclared routine(s):" list with the snippet's undeclared calls,
        // sorted by name (#20060).
        if undeclared.is_empty() {
            return Ok(());
        }
        let mut own = super::undeclared_routines::unit_variables(stmts);
        own.extend(super::undeclared_routines::unit_terms(stmts));
        own.extend(self.eval_scope_variables());
        let mut entries: Vec<(String, i64, Vec<String>)> = undeclared
            .iter()
            .map(|(name, line)| self.types.undeclared_term_entry(name, *line, &own))
            .collect();
        for (name, line) in self.eval_undeclared_call_names(stmts) {
            if !entries.iter().any(|(n, ..)| *n == name) {
                entries.push((name, line, Vec::new()));
            }
        }
        Err(crate::runtime::undeclared_routines::undeclared_routines_report(entries))
    }
}
