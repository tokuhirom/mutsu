//! The AST walk of the undeclared-routine check: which names the unit
//! declares, and which bareword calls it makes.
//!
//! Declarations are collected scope-blind, except a routine (`sub`, `proto`)
//! declared inside a statement list other than the unit's own (a `sub`/
//! `method`/`proto` body, a bare or control-flow block, a package body):
//! rakudo installs it in that list's lexical scope (an `our` one additionally
//! as a package symbol, which only a qualified call reaches), so a bare call
//! outside the list is `Undeclared routine` (#13111, #15861). Such a routine
//! is recorded in the list's [`Frame`], and a call is explained by it only
//! when the call sits in that scope — before or after the declaration, since
//! the check runs at CHECK time. An `is export` routine is in the scope of an
//! `import` of its package too ([`unit_exports`]); it is taken as unit-wide when
//! what the unit imports is not known.
//! Types and variables stay scope-blind here: a `class K` in a routine body is
//! `our`-scoped and reachable from outside.
//!
//! A *term* — a sigilless variable (`my \x`), a `constant`, an enum key, a type
//! declared with `my` — is visible from its declaration on, in the statement list that declares it and
//! the lists nested in it (ADR-15760 Amendment 1, slice 1b). Rakudo hoists
//! routines only, so `say x; my \x = 1` is `Undeclared routine` there. A scan
//! made in *term order* (`Scan::term_order`, over a unit still in source
//! order) excuses a call by a term only if the term's list is still open and
//! the term was declared before the call. The ordinary scan runs on the
//! phaser-reordered tree, where declarations have been hoisted and the order
//! is gone, so it takes every term as declared everywhere.

use crate::ast::{AssignOp, CallArg, ConstantSigil, Expr, LitView, ParamDef, Stmt};
use crate::ast_visit::{
    NameKind, Visit, walk_call_arg, walk_expr, walk_param, walk_regex_node, walk_regex_tree,
    walk_stmt, walk_stmts,
};
use crate::ast_visit::require_targets::is_prefix_try_body;
use crate::regex_tree::{RegexExtension, RegexNode};
use crate::symbol::Symbol;
use std::collections::{HashMap, HashSet};

use super::{conditional, operators, unit_exports};
use super::names::{bare_name, is_term_decl, term_name};

/// The lexical scope of one statement list below the unit's top level.
pub(super) struct Frame {
    /// The enclosing scope, if any.
    pub(super) parent: Option<usize>,
    /// The routines declared in this scope (outside any nested scope).
    pub(super) routines: HashSet<String>,
    /// A `use` in this scope imports names the walk cannot see: a call in it
    /// (or in a scope nested in it) is not judged. The import is lexical, so
    /// a call outside the scope still is (#13441).
    pub(super) opaque_imports: bool,
    /// The scope is in the body of a `BEGIN` of the unit's top level, where
    /// the prologue holds copies of the routines a nested `BEGIN` calls.
    pub(super) in_begin: bool,
}

#[derive(Default)]
pub(super) struct Scan<'u> {
    /// The unit's own statements.
    unit: &'u [Stmt],
    /// The answer of [`Scan::imports_known`], once asked.
    imports_known: Option<bool>,
    pub(super) declared: HashSet<String>,
    /// The subset of `declared` that is a *routine* declaration (`sub`, `multi
    /// sub`), plus the unit's top-level variables with their sigils
    /// (`unit_variables`). `declared` also absorbs types and terms, because
    /// suppressing a call on any of them is the safe direction, but a
    /// suggestion drawn from it would propose a type as the routine the user
    /// meant. Suggestions read this instead.
    pub(super) declared_routines: HashSet<String>,
    /// The routines declared inside some routine body, which `declared` does
    /// not hold (they are in their [`Frame`]).
    pub(super) body_routines: HashSet<String>,
    /// The calls in source order. Until [`Scan::resolve_body_scoped_calls`]
    /// has run, a call explained by an enclosing body's routine is still here.
    pub(super) calls: Vec<(String, i64)>,
    /// The entries of `calls` that are a capitalised bareword (`O`, `O.uc`),
    /// not a call: see [`Scan::keep_judged_uppercase_calls`].
    pub(super) capital_words: HashSet<usize>,
    /// The innermost routine body of each entry of `calls`.
    pub(super) call_frames: Vec<Option<usize>>,
    pub(super) frames: Vec<Frame>,
    /// The routine body the walk is in.
    pub(super) current: Option<usize>,
    /// The name of the `proto` whose declaration is being walked: the visitor
    /// reports it as a plain `Decl`, but it declares a routine.
    proto_name: Option<String>,
    /// Judge terms by their position (see the module docs).
    pub(super) term_order: bool,
    /// The terms in scope at the walk's position: one set per open statement
    /// list, outermost first (never empty).
    pub(super) terms: Vec<HashSet<String>>,
    /// Where in `terms` the statement list of each open package body is.
    pub(super) package_terms: Vec<usize>,
    /// The next statement list walked is the body of a package.
    pub(super) at_package_body: bool,
    /// Every term the unit declares, wherever: `declared`'s share that is
    /// order-aware for the call check but scope-blind for the `EVAL`
    /// undeclared-name check.
    pub(super) all_terms: HashSet<String>,
    /// The keys of the enum being walked, which the visitor reports as plain
    /// `Decl`s after [`Scan::declare_term`] has taken them.
    enum_keys: Vec<String>,
    /// The `my` type whose declaration the walk entered last, likewise.
    lexical_type: Option<Symbol>,
    /// The method or token of a package whose declaration the walk entered
    /// last: found through an invocant or a grammar, it declares no `foo` of
    /// the scope.
    method_name: Option<Symbol>,
    /// The methods and tokens whose declarations the walk has passed.
    methods: HashSet<Symbol>,
    pub(super) line: i64,
    /// The walk is past a `unit module` / `unit package` header.
    unit_package: bool,
    /// The unit imports names the walker cannot see (use/require/...): skip
    /// the whole check rather than risk a false positive.
    pub(super) bail: bool,
    /// The `EVAL` flavour of the check (`ScanMode::Eval`).
    pub(super) eval: bool,
    /// The unit's top-level unconditional `use`s that the parse loaded
    /// (`Stmt::Use::site` set): instead of ending the check, they are judged
    /// by the interpreter that loaded them, which knows what they import
    /// ([`LoadedUse`]).
    pub(super) loaded_uses: Vec<LoadedUse>,
    /// The unit's top-level conditional `use`s (see [`conditional`]).
    pub(super) conditional_uses: Vec<conditional::ConditionalUse>,
    /// The scope of each class or package body walked so far, by name: the
    /// run-time part the BEGIN prologue splits off a body
    /// (`Stmt::PackageRuntimeBody`) is walked in it again.
    pub(super) package_frames: HashMap<Symbol, usize>,
    /// The `&name` references, with their lines and the scopes they are in.
    /// They are judged as calls are ([`Scan::adopt_code_vars`]).
    pub(super) code_vars: Vec<(String, i64, Option<usize>)>,
    /// Those of `code_vars` that name an operator, with their lines.
    pub(super) operator_vars: Vec<(String, i64)>,
    /// The `&` parameters of the closure or loop being walked, whose scope is
    /// the body that follows them.
    body_code_params: Vec<String>,
    /// The walk is in the parameters of such a closure or loop.
    in_body_params: bool,
    /// The `Stmt::VarDecl` being walked is a `constant &x`.
    code_constant: bool,
    /// The `Stmt::VarDecl` being walked declares a sigiled variable: a
    /// lowered `my $x` names it `x`, the bare spelling of a term (#22183).
    plain_var_decl: bool,
    /// The bare names of the unit's plain variables (`$x`, `@x`, `%x`),
    /// parameters included. None of them declares the term `x` (#24732).
    variables: HashSet<String>,
    /// Block parameters by their bare names, which do not tell `$x` from `\x`:
    /// one that no `$x` parameter explains counts as a declaration
    /// ([`Scan::declare_block_params`]).
    block_params: HashSet<String>,
    /// The `Stmt::VarDecl` being walked declares for its package.
    our_var_decl: bool,
    /// The walk is in the body of a `BEGIN` of the unit's top level.
    in_begin: bool,
}

/// A top-level `use` the parse loaded (ADR-17558): what the check needs to ask
/// the loading interpreter what it imports (#21406).
#[derive(Clone)]
pub(crate) struct LoadedUse {
    pub(crate) module: String,
    pub(crate) tags: Vec<String>,
    pub(crate) site: u32,
    /// The routine names the loaded unit imported (`Stmt::Use::imports`).
    pub(crate) imports: Vec<String>,
}

impl<'u> Scan<'u> {
    pub(super) fn new(unit: &'u [Stmt], eval: bool, term_order: bool) -> Self {
        Scan {
            unit,
            line: 1,
            term_order,
            terms: vec![HashSet::new()],
            eval,
            ..Default::default()
        }
    }

    /// Count the block parameters no walked signature described as declarations.
    // Cost: O(p), p = block parameters of the unit.
    pub(super) fn declare_block_params(&mut self) {
        for name in std::mem::take(&mut self.block_params) {
            if !self.variables.contains(&name) {
                self.declare(&name);
            }
        }
    }

    // Cost: O(n), n = size of the walked AST.
    pub(super) fn walk_unit(&mut self, stmts: &[Stmt]) {
        walk_stmts(self, stmts);
    }

    // Cost: O(n), n = size of the statement's AST.
    pub(super) fn walk_top_level(&mut self, stmt: &Stmt) {
        self.visit_stmt(stmt);
    }

    /// Walk a routine declaration whose name the caller has declared: its
    /// signature and body are the new routine body's scope.
    fn walk_routine_body(&mut self, stmt: &Stmt) {
        let parent = self.open_frame();
        let params = std::mem::take(&mut self.body_code_params);
        let within = std::mem::replace(&mut self.in_body_params, false);
        walk_stmt(self, stmt);
        self.in_body_params = within;
        self.body_code_params = params;
        self.current = parent;
    }

    /// Record a routine declaration: both a suppressor (like any other name)
    /// and a suggestion candidate — or, inside a routine body, a suppressor
    /// for the calls in that body only.
    fn declare_routine(&mut self, name: &str) {
        self.declare_routine_in(name, self.current);
    }

    /// Whether every `import` of the unit is judged by what it brings in, so
    /// an exported routine is visible outside its scope only through one.
    // Cost: O(1) once answered; the first ask is `every_import_is_known`.
    fn imports_known(&mut self) -> bool {
        let unit = self.unit;
        *self
            .imports_known
            .get_or_insert_with(|| unit_exports::every_import_is_known(unit))
    }

    /// Record a routine that an import makes reachable outside its scope.
    fn declare_unit_wide_routine(&mut self, name: &str) {
        self.declare_routine_in(name, None);
    }

    fn declare_routine_in(&mut self, name: &str, scope: Option<usize>) {
        let bare = bare_name(name);
        if bare.is_empty() {
            return;
        }
        // The callable itself is a routine, but its bare `term:<x>` spelling
        // becomes a term only from this declaration onward. A later term
        // routine must not excuse an earlier bare `x` during the ordered scan.
        let term = term_name(bare);
        if let Some(inner) = term {
            self.all_terms.insert(inner.to_string());
            if self.term_order
                && let Some(open) = self.terms.last_mut()
            {
                open.insert(inner.to_string());
            }
        }
        if let Some(i) = scope {
            let routines = &mut self.frames[i].routines;
            routines.insert(bare.to_string());
            // The unordered scan still resolves the term through its lexical
            // frame; the ordered scan uses the term stack above instead.
            if !self.term_order
                && let Some(inner) = term
            {
                routines.insert(inner.to_string());
            }
            self.body_routines.extend(routines.iter().cloned());
            return;
        }
        if self.term_order && term.is_some() {
            self.declared.insert(bare.to_string());
        } else {
            self.declare(name);
        }
        self.declared_routines.insert(bare.to_string());
    }

    /// Record a term declaration: visible to the calls after it in the
    /// current statement list and the lists nested in it.
    ///
    /// An `our` one (`constant X` without `my`) is its package's: the lists
    /// around it up to the package's body see it too.
    // Cost: O(d), d = statement lists open around it.
    fn declare_term(&mut self, name: &str, is_our: bool) {
        let bare = bare_name(name);
        if bare.is_empty() {
            return;
        }
        self.all_terms.insert(bare.to_string());
        if !self.term_order {
            self.declare(name);
            return;
        }
        let package = if is_our {
            self.package_terms.last().copied().unwrap_or(0)
        } else {
            self.terms.len() - 1
        };
        for open in &mut self.terms[package..] {
            open.insert(bare.to_string());
        }
    }

    /// Record the type `stmt` declares with `my`, if it does: its name ends with
    /// the statement list, like a term's (#24254). An exported one is what an
    /// `import` brings in elsewhere, so it stays a plain declaration.
    // Cost: O(l), l = length of the name.
    fn declare_lexical_type(&mut self, stmt: &Stmt) {
        self.lexical_type = match stmt {
            Stmt::ClassDecl {
                name,
                is_lexical: true,
                export_tags: None,
                ..
            }
            | Stmt::RoleDecl {
                name,
                is_lexical: true,
                is_export: false,
                ..
            }
            | Stmt::SubsetDecl {
                name,
                is_my: true,
                is_export: false,
                ..
            }
            | Stmt::EnumDecl {
                name,
                is_my: true,
                is_export: false,
                ..
            } if self.term_order && !crate::qualified::is_qualified(*name) => Some(*name),
            _ => return,
        };
        if let Some(name) = self.lexical_type {
            self.declare_term(name.as_str(), false);
        }
    }

    fn term_in_scope(&self, name: &str) -> bool {
        self.terms.iter().any(|open| open.contains(name))
    }

    fn declare(&mut self, name: &str) {
        let bare = bare_name(name);
        if bare.is_empty() {
            return;
        }
        self.declared.insert(bare.to_string());
        // `constant term:<$bar> = 42` declares `$bar`, which the parser reads
        // as a bare term, sigil and all.
        if bare.len() != name.len() {
            self.declared.insert(name.to_string());
        }
        // `sub term:<x> {...}` declares the bare term `x`.
        if let Some(inner) = term_name(bare) {
            self.declared.insert(inner.to_string());
        }
    }

    /// Record the variable or parameter `name` (`&f`): a call `f()` of its
    /// scope reaches it, one outside does not.
    // Cost: O(l), l = length of the name.
    fn declare_code_var(&mut self, name: &str) {
        if self.in_body_params {
            let bare = bare_name(name).to_string();
            self.body_routines.insert(bare.clone());
            self.body_code_params.push(bare);
            return;
        }
        match self.current {
            Some(frame) => {
                let bare = bare_name(name).to_string();
                self.body_routines.insert(bare.clone());
                self.frames[frame].routines.insert(bare);
            }
            None => self.declare(name),
        }
    }

    /// Note a read of the routine `name` as a value (`&name`), where it is a
    /// plain identifier or an operator the setting does not have.
    // Cost: O(l), l = length of the name.
    fn record_code_var(&mut self, name: &str) {
        let plain = || {
            name.starts_with(|c: char| c.is_alphabetic() || c == '_')
                && name
                    .chars()
                    .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''))
        };
        let foreign_operator = || operators::is_operator(name) && !operators::is_core_operator(name);
        if !self.bail && (plain() || foreign_operator()) {
            self.code_vars
                .push((name.to_string(), self.line, self.current));
        }
    }

    /// Walk a closure or a loop with `walk`: its `&` parameters are in scope
    /// in its body, not around it.
    // Cost: O(1) beyond `walk`.
    fn with_body_params(&mut self, walk: impl FnOnce(&mut Self)) {
        let params = std::mem::take(&mut self.body_code_params);
        let within = std::mem::replace(&mut self.in_body_params, true);
        walk(self);
        self.in_body_params = within;
        self.body_code_params = params;
    }

    /// Open a scope that holds the `&` parameters seen so far, and answer the
    /// one around it.
    // Cost: O(p), p = those parameters.
    fn open_frame(&mut self) -> Option<usize> {
        let parent = self.current;
        self.frames.push(Frame {
            parent,
            routines: self.body_code_params.iter().cloned().collect(),
            opaque_imports: false,
            in_begin: self.in_begin,
        });
        self.current = Some(self.frames.len() - 1);
        parent
    }

    pub(super) fn record_call(&mut self, name: &str) {
        if self.bail {
            return;
        }
        // `require`/`import` in call form pull in names at runtime that the
        // walker cannot see — give up on the whole unit.
        if matches!(name, "require" | "import" | "need" | "use" | "EVALFILE") {
            self.bail = true;
            return;
        }
        let Some(first) = name.chars().next() else {
            return;
        };
        // Only plain bareword calls that start with no uppercase letter (`foo`,
        // `été`, `一`) are checked: uppercase names are
        // type coercions (a different error class with many more legitimate
        // sources; the ordered scan keeps them, as it judges only the names
        // the unit declares as terms, and the others those that
        // `keep_judged_uppercase_calls` leaves), qualified/adverbed names carry
        // `:`/`::`, and `__`-names are compiler-synthesized.
        // A phaser's name in call form (`BEGIN(1)`, `INIT(2)`) is a call of a
        // routine of that name, which the program has to declare (#20213).
        // `_a` is a routine too; `_` alone is refused when it runs.
        if !(first.is_ascii_lowercase()
            || first == '_' && name.len() > 1
            || !first.is_ascii() && first.is_alphabetic() && !first.is_uppercase()
            || first.is_ascii_uppercase()
            || crate::ast::PhaserKind::is_phaser_keyword(name))
            || name.contains(':')
            || name.starts_with("__")
        {
            return;
        }
        if self.term_in_scope(name) {
            return;
        }
        self.calls.push((name.to_string(), self.line));
        self.call_frames.push(self.current);
    }
}

impl<'ast> Visit<'ast> for Scan<'_> {
    /// Every statement list below the unit's top level is a lexical scope of
    /// its own.
    fn visit_stmts(&mut self, body: &'ast [Stmt]) {
        let parent = self.open_frame();
        let within = std::mem::replace(&mut self.in_body_params, false);
        let is_package = std::mem::take(&mut self.at_package_body);
        if is_package {
            self.package_terms.push(self.terms.len());
        }
        self.terms.push(HashSet::new());
        walk_stmts(self, body);
        self.terms.pop();
        if is_package {
            self.package_terms.pop();
        }
        self.in_body_params = within;
        self.current = parent;
    }

    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::Package { is_unit, .. } = stmt {
            self.unit_package |= is_unit;
        }
        // `&f = 3` assigns to a variable that has to be declared.
        if let Stmt::Assign {
            name,
            op: AssignOp::Assign,
            ..
        } = stmt
            && let Some(routine) = name.strip_prefix('&')
        {
            self.record_code_var(routine);
        }
        // `foo = 3` assigns to the term `foo`, not to a `$foo` (#24732).
        if let Stmt::Assign {
            name,
            op: AssignOp::Assign,
            target_is_sigilless: true,
            ..
        } = stmt
            && name.starts_with(|c: char| c.is_ascii_lowercase())
            && name != "self"
        {
            self.record_call(name);
        }
        if let Stmt::Package { name, .. }
        | Stmt::ClassDecl { name, .. }
        | Stmt::RoleDecl { name, .. }
        | Stmt::SubsetDecl { name, .. }
        | Stmt::EnumDecl { name, .. } = stmt
        {
            for parent in crate::qualified::package_ancestors(*name).skip(1) {
                self.declared.insert(parent.as_str().to_owned());
            }
        }
        self.declare_lexical_type(stmt);
        self.method_name = match stmt {
            Stmt::MethodDecl {
                name,
                is_my: false,
                is_our: false,
                is_export: false,
                ..
            }
            | Stmt::TokenDecl {
                name,
                is_my: false,
                is_our: false,
                is_export: false,
                ..
            }
            | Stmt::RuleDecl {
                name,
                is_my: false,
                is_our: false,
                is_export: false,
                ..
            } => Some(*name),
            _ => None,
        };
        // The `EVAL` scan keeps walking after a bail: its declarations also
        // feed the undeclared-name check (`scope_blind_declared_names`).
        if self.bail && !self.eval {
            return;
        }
        // `our &alias ::= &method` in a class gives the method a second name.
        if let Stmt::VarDecl {
            name,
            is_our: true,
            bind: Some(_),
            expr: Expr::CodeVar(method),
            ..
        } = stmt
            && name.starts_with('&')
            && self.methods.contains(&Symbol::intern(method))
        {
            self.declare(method);
        }
        // `my ::T $x` declares the captured type `T`.
        if let Stmt::VarDecl {
            type_constraint: Some(tc),
            ..
        } = stmt
            && let Some(captured) = crate::qualified::type_capture_name(tc)
        {
            self.declare_term(captured, false);
        }
        if let Stmt::VarDecl {
            marks,
            constant,
            is_our,
            ..
        } = stmt
        {
            self.our_var_decl = *is_our;
            self.code_constant = *constant == Some(ConstantSigil::Code);
            self.plain_var_decl = constant.is_none_or(|sigil| {
                !matches!(sigil, ConstantSigil::Term | ConstantSigil::Code)
            })
                && !marks.sigilless_decl
                && marks.term == crate::ast::var_marks::TermMark::No;
        }
        if let Stmt::If {
            binding_var: Some(name),
            ..
        } = stmt
        {
            // `if E -> \x` is lowered to a declaration in the body.
            if !name.starts_with('&') {
                self.variables.insert(bare_name(name).to_string());
            }
        }
        match stmt {
            Stmt::SetLine(n, _) => self.line = *n,
            // An `EVAL` asks the registry for what a module imports, but the
            // package `Test` is there only once the `use` has run.
            Stmt::Use { module, .. } if self.eval && module == "Test" => {
                self.declare_term(module, false);
            }
            Stmt::Use {
                module,
                tags,
                site,
                imports,
                ..
            } if !self.eval => {
                if conditional::imports_no_routines(module) {
                    // Nothing imported.
                } else if module == "experimental" && !tags.iter().any(|tag| tag == "macros") {
                    // `:pack` alone brings in routines.
                    if tags.iter().any(|tag| tag == "pack") {
                        self.declare_routine("pack");
                        self.declare_routine("unpack");
                    }
                } else if module == "Test" && *site == 0 {
                    // mutsu's own: its routines are known without a `use`
                    // (`is_test_function_name`), but for this one.
                    self.declare_routine("exit-ok");
                    self.declare_term("Test", false);
                } else if self.current.is_none() && *site != 0 {
                    // The parse loaded it: the interpreter that did knows
                    // what it imports (#21406).
                    self.loaded_uses.push(LoadedUse {
                        module: module.clone(),
                        tags: tags.clone(),
                        site: *site,
                        imports: imports.clone(),
                    });
                } else {
                    // A `use` below the unit's top level imports into its own
                    // statement list only: the calls there are not judged, the
                    // rest of the unit still is (#13441).
                    match self.current {
                        Some(frame) => self.frames[frame].opaque_imports = true,
                        None => self.bail = true,
                    }
                }
            }
            // The names a module of this unit exports are known (#24122): its
            // routines are declared unit-wide, its terms from here on.
            Stmt::Import { module, tags, .. }
                if unit_exports::exports_are_known(self.unit, module) =>
            {
                let imported = unit_exports::imported_names(self.unit, module, tags);
                for term in &imported.terms {
                    self.declare_term(term, false);
                }
                for routine in &imported.routines {
                    self.declare_routine(routine);
                }
            }
            // `no strict` and `need Test` bring in nothing.
            Stmt::No { module, .. }
                if crate::runtime::begin_prologue::is_known_pragma_name(module)
                    || module.starts_with("MONKEY") => {}
            Stmt::Need { module, .. } if module == "Test" => self.declare_term("Test", false),
            // What `need Foo` merges (its `our` routines) is not known here.
            Stmt::Need { .. } if !self.eval => match self.current {
                Some(frame) => self.frames[frame].opaque_imports = true,
                None => self.bail = true,
            },
            Stmt::No { .. } | Stmt::Import { .. } if !self.eval => self.bail = true,
            Stmt::Import { .. } => {
                // An EVAL import may bind routines unknown to the parser.
                if let Some(frame) = self.current {
                    self.frames[frame].opaque_imports = true;
                }
            }
            // Dynamically-named sub: the declared name is unknowable.
            Stmt::SubDecl {
                name_expr: Some(_), ..
            } => self.bail = true,
            // The routine's own name belongs to the enclosing scope; the
            // walk reports it again inside the body, where it is harmless
            // (a routine can call itself).
            Stmt::SubDecl {
                name, is_export, ..
            } => {
                if *is_export && !self.imports_known() {
                    self.declare_unit_wide_routine(name.as_str());
                } else {
                    self.declare_routine(name.as_str());
                }
                self.walk_routine_body(stmt);
            }
            Stmt::ProtoDecl { name, .. } => {
                // A top-level `proto` stays a plain declaration (not a
                // suggestion candidate), as it always was.
                if self.current.is_some() {
                    self.declare_routine(name.as_str());
                } else {
                    self.declare(name.as_str());
                }
                self.proto_name = Some(name.to_string());
                self.walk_routine_body(stmt);
            }
            // The names it lists are declared in the block around it.
            Stmt::NestedMethodCapture { closure, .. } => self.visit_expr(closure),
            // A method hoisted out of a nested block: the block still has its
            // code, where the names of the block are in scope.
            Stmt::MethodDecl {
                name,
                nested_capture_index: Some(_),
                ..
            } => self.visit_name(name.as_str(), NameKind::Decl),
            // A `my`/`our` method of a type's body is a routine of that body.
            Stmt::MethodDecl {
                name,
                name_expr: None,
                is_my,
                is_our,
                is_export: false,
                ..
            } if *is_my || *is_our => {
                self.declare_routine(name.as_str());
                self.proto_name = Some(name.to_string());
                self.walk_routine_body(stmt);
            }
            // A `my regex` is a routine of its scope as well.
            Stmt::TokenDecl {
                name,
                is_my: true,
                is_export: false,
                ..
            }
            | Stmt::RuleDecl {
                name,
                is_my: true,
                is_export: false,
                ..
            } => {
                self.declare_routine(name.as_str());
                self.proto_name = Some(name.to_string());
                self.walk_routine_body(stmt);
            }
            Stmt::MethodDecl { .. } | Stmt::TokenDecl { .. } | Stmt::RuleDecl { .. } => {
                self.walk_routine_body(stmt)
            }
            Stmt::ClassDecl { name, .. } | Stmt::Package { name, .. } => {
                self.walk_package_decl(stmt, *name)
            }
            Stmt::RoleDecl { .. } => {
                self.at_package_body = true;
                self.with_body_params(|scan| walk_stmt(scan, stmt));
                self.at_package_body = false;
            }
            Stmt::PackageRuntimeBody { name, body, .. } => {
                self.walk_package_runtime_body(stmt, *name, body)
            }
            // Nor is a phaser written without a block (`BEGIN sub foo { 4 }`).
            Stmt::Phaser {
                body, bare: true, ..
            } if crate::ast::prefix_phaser_decls::sole_declaration(body).is_some()
                || matches!(body.as_slice(), [stmt] if crate::ast::decl_tail::declares_a_term(stmt)) =>
            {
                walk_stmts(self, body)
            }
            // A parser desugaring (`sub a {...} given 3`) is no lexical scope.
            Stmt::Phaser {
                kind: crate::ast::PhaserKind::Begin,
                ..
            } if self.current.is_none() => {
                self.in_begin = true;
                walk_stmt(self, stmt);
                self.in_begin = false;
            }
            crate::ast::sequence!(body) => walk_stmts(self, body),
            // Nor is a statement modifier: `my enum E <a b> if 1` and
            // `my \x = 5 if 1` declare their terms for the rest of the
            // enclosing list (#22971).
            Stmt::If {
                cond,
                then_branch,
                else_branch,
                is_statement_modifier: true,
                ..
            } => {
                walk_stmts(self, then_branch);
                walk_stmts(self, else_branch);
                self.visit_expr(cond);
            }
            // The statement is written ahead of its modifier, so a term the
            // modifier declares is not in sight in it (#24356).
            Stmt::While {
                cond: header,
                body,
                label: None,
                is_statement_modifier: true,
                ..
            }
            | Stmt::Given {
                topic: header,
                body,
                is_statement_modifier: true,
                ..
            }
            | Stmt::When {
                cond: header,
                body,
                is_statement_modifier: true,
            } => {
                self.visit_stmts(body);
                self.visit_expr(header);
            }
            Stmt::For {
                iterable,
                param: None,
                params,
                body,
                label: None,
                is_statement_modifier: true,
                ..
            } if params.is_empty() => {
                self.visit_stmts(body);
                self.visit_expr(iterable);
            }
            Stmt::For {
                iterable,
                param,
                param_def,
                params,
                params_def,
                body,
                label,
                ..
            } => {
                // What the loop runs over is written around it.
                self.visit_expr(iterable);
                self.with_body_params(|scan| {
                    for name in param.iter().chain(params) {
                        scan.visit_name(name, NameKind::BlockParam);
                    }
                    for param in param_def.iter().chain(params_def) {
                        scan.visit_param(param);
                    }
                    if let Some(name) = label {
                        scan.visit_name(name, NameKind::Label);
                    }
                    scan.visit_stmts(body);
                });
            }
            Stmt::If {
                cond,
                then_branch,
                else_branch,
                binding_var: Some(name),
                is_statement_modifier: false,
                ..
            } if name.starts_with('&') => {
                self.visit_expr(cond);
                self.with_body_params(|scan| {
                    scan.visit_name(name, NameKind::BlockParam);
                    scan.visit_stmts(then_branch);
                });
                self.visit_stmts(else_branch);
            }
            // `my class A { ... } for 1, 2`: the loop's body declares it again.
            Stmt::NestedTypeShells(shells) => {
                for shell in shells.iter().filter(|shell| shell.packages.is_empty()) {
                    self.declare_lexical_type(&shell.decl);
                    self.lexical_type = None;
                }
            }
            // The keys of an enum are terms from the declaration on.
            Stmt::EnumDecl {
                variants, is_my, ..
            } => {
                // A computed body (`(:30SLA, slip <SLB>)`) holds its keys in the
                // `__DYNAMIC__` entry: the shared helper reads them out.
                for key in crate::parser::enum_value_names(variants) {
                    self.declare_term(&key, !is_my);
                    self.enum_keys.push(key);
                }
                walk_stmt(self, stmt);
                self.enum_keys.clear();
                if !crate::parser::enum_value_names_are_complete(variants) {
                    self.bail = true;
                }
            }
            // A bare lowercase identifier standing alone as a whole statement
            // (`dead;`) is, syntactically, the exact same "no-args routine
            // reference" `record_call` already recognizes for `Stmt::Call` --
            // rakudo's parser resolves an unrecognized bare lowercase term this
            // way and reports the same "Undeclared routine" error for it
            // (verified against `raku`: a `unit class Foo; dead` body dies with
            // "Undeclared routine:\n    dead used at line N"), where mutsu
            // previously fell through the runtime's bareword resolution to a
            // plain Str. `self` is the one common legitimate bare statement
            // this parses to (a method's own bare `self` statement) and is
            // excluded explicitly.
            Stmt::Expr(Expr::BareWord(name)) if name != "self" => self.record_call(name),
            // `also is TRAIT(ARG);` in a `unit module` names a trait.
            Stmt::Expr(Expr::InfixFunc { right, .. })
                if self.unit_package && crate::parser::stmt_also_is(stmt).is_some() =>
            {
                for argument in &right[1..] {
                    self.visit_expr(argument);
                }
            }
            // An explicit-invocant call (`foo($obj: ...)`) is a method call.
            Stmt::Call { args, .. } if args.iter().any(|a| matches!(a, CallArg::Invocant(_))) => {
                for a in args {
                    walk_call_arg(self, a);
                }
            }
            _ => walk_stmt(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        // A lowercase bareword in any expression position (`say bar`,
        // `my $x = bar`) is the same "no-args routine reference" as the
        // statement form above; rakudo rejects it at CHECK time too. A
        // capitalised one is the undeclared-name check's, which does not know
        // where a term or a routine is in scope: the ordered scan judges it
        // here, and the others if a nested scope has such a routine.
        if let Expr::BareWord(name) = expr
            && name != "self"
        {
            // A parameterized type word (`gptr[Str]`, a typed attribute's
            // implicit default over a lowercase `constant gptr = Array`) refers
            // to its base; the arguments are types, not part of the name.
            let base = match name.find('[') {
                Some(open) if name.ends_with(']') => &name[..open],
                _ => name.as_str(),
            };
            let at = self.calls.len();
            self.record_call(base);
            if self.calls.len() > at && name.starts_with(|c: char| c.is_ascii_uppercase()) {
                self.capital_words.insert(at);
            }
        }
        // `-> $x { }`, whose parameter is no `ParamDef`.
        if let Expr::Lambda {
            param,
            param_sigilless,
            ..
        } = expr
        {
            if *param_sigilless {
                self.declare(param);
            } else {
                self.variables.insert(bare_name(param).to_string());
            }
        }
        // `f := 3`: a bare name is a term in scope, or a call.
        if let Expr::AssignExpr {
            name,
            is_bind: true,
            ..
        } = expr
            && let Some(term) = name.strip_prefix('\\')
        {
            self.record_call(term);
        }
        // `say f = 3`, as in `visit_stmt`.
        if let Expr::AssignExpr {
            name,
            is_bind: false,
            ..
        } = expr
            && let Some(term) = name.strip_prefix('\\')
            && term.starts_with(|c: char| c.is_ascii_lowercase())
            && term != "self"
        {
            self.record_call(term);
        }
        // `(&f = 3)`, as in `visit_stmt`.
        if let Expr::AssignExpr {
            name,
            is_bind: false,
            ..
        } = expr
            && let Some(routine) = name.strip_prefix('&')
        {
            self.record_code_var(routine);
        }
        // `OUR::<foo> := ...` declares `foo`, `OUR::{$name} := ...` anything.
        if let Expr::IndexAssign { target, index, .. } = expr
            && matches!(target.as_ref(), Expr::PseudoStash(_))
        {
            match index.as_ref() {
                Expr::Literal(name) | Expr::LiteralSrc(name, _) => {
                    if let LitView::Str(name) = name.view() {
                        self.declare(name);
                    }
                }
                _ if !self.eval => self.bail = true,
                _ => {}
            }
        }
        // `&name` names the routine `name` as a value: rakudo rejects an
        // undeclared one at CHECK time like a call (`say &nosuch` is
        // "Undeclared routine"). Only a plain identifier or an operator:
        // `&?ROUTINE`, `&*dyn` and `&Pkg::name` resolve otherwise.
        if let Expr::CodeVar(name) = expr {
            self.record_code_var(name);
        }
        // The walk reads the pattern of `s/<&name>/x/` as text only.
        if let Expr::Subst {
            tree: Some(tree), ..
        }
        | Expr::NonDestructiveSubst {
            tree: Some(tree), ..
        } = expr
        {
            walk_regex_tree(self, tree);
        }
        // Nor does `try STMT`: `try my \x = 5` declares `x` where it stands.
        if let Expr::Try { body, catch: None } = expr
            && is_prefix_try_body(body)
        {
            walk_stmts(self, body);
            return;
        }
        // A phaser written without a block opens no scope.
        if let Expr::PhaserExpr { body, .. } = expr
            && matches!(body.as_slice(), [Stmt::Expr(_)])
        {
            walk_stmts(self, body);
            return;
        }
        // `$( ... )` is parsed as the `.item` of a desugared block, but is not
        // a lexical scope: a routine declared inside belongs to the enclosing one.
        if let Expr::DoBlock {
            body,
            origin: crate::ast::DoBlockOrigin::Desugar,
            ..
        } = expr
        {
            walk_stmts(self, body);
            return;
        }
        if matches!(expr, Expr::Lambda { .. } | Expr::AnonSubParams { .. }) {
            self.with_body_params(|scan| walk_expr(scan, expr));
            return;
        }
        walk_expr(self, expr);
    }

    fn visit_regex_node(&mut self, node: &'ast RegexNode) {
        // `<value:sym<number>>` names a proto candidate: the parser keeps the
        // `sym<number>` tail as a subscript on the bareword `sym`, which is
        // the adverb's name, not a call to a routine called `sym`.
        if let RegexNode::Subrule {
            name,
            args: Some(args),
            ..
        }
        | RegexNode::SubruleAlias {
            name,
            args: Some(args),
            ..
        } = node
            && args
                .source
                .as_deref()
                .is_some_and(|s| s.starts_with("sym<"))
        {
            self.visit_name(name, NameKind::Regex);
            return;
        }
        // `<&name>` calls the routine `name` as `&name` does.
        if let RegexNode::Callable { name, .. } = node {
            self.record_code_var(name);
        }
        // `:my sub f`, `:my \y` declare for the rest of the pattern and for the
        // scope the regex is written in: the statement opens none of its own.
        if let RegexNode::Extension(RegexExtension::Statement(code)) = node {
            walk_stmts(self, &code.body);
            return;
        }
        walk_regex_node(self, node);
    }

    fn visit_param(&mut self, param: &'ast ParamDef) {
        // A type capture (`::T`, `role R[::T]`, `method m(::T:)`) declares
        // the type name `T` for the rest of its scope.
        if let Some(capture) = param.captured_type_name() {
            self.declare(capture);
        }
        if param.name.starts_with('&') {
            self.declare_code_var(&param.name);
        } else if param.sigilless {
            self.declare(&param.name);
        } else {
            self.variables.insert(bare_name(&param.name).to_string());
        }
        if self.body_code_params.is_empty() {
            walk_param(self, param);
            return;
        }
        // A default or a `where` clause sees the parameters before it.
        let around = self.open_frame();
        walk_param(self, param);
        self.current = around;
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        match kind {
            // The compiler's form of the statement prefix; a call `sink(...)`
            // names `&sink`.
            NameKind::Call if super::is_prefix_call_word(name) => {}
            NameKind::Call | NameKind::UserRoutineCall => self.record_call(name),
            NameKind::SubDecl => self.declare_routine(name),
            // A `proto`'s own name, already declared in the enclosing scope.
            NameKind::Decl if self.proto_name.as_deref() == Some(name) => {
                self.proto_name = None;
                self.declare_routine(name);
            }
            NameKind::Decl if self.enum_keys.iter().any(|k| k == name) => {}
            NameKind::Decl if self.method_name.is_some_and(|m| m.as_str() == name) => {
                self.methods.extend(self.method_name.take());
            }
            NameKind::Decl if self.lexical_type.is_some_and(|ty| ty.as_str() == name) => {
                self.lexical_type = None;
            }
            NameKind::VarDecl => {
                // `constant &x` is named `x`.
                let plain = std::mem::take(&mut self.plain_var_decl);
                // `constant term:<$x>` declares the term `$x`.
                let code_constant = std::mem::take(&mut self.code_constant);
                if name.starts_with('&') || code_constant {
                    self.declare_code_var(name);
                } else if !plain && !is_term_decl(name) {
                    self.declare(name);
                } else if plain {
                    self.variables.insert(bare_name(name).to_string());
                } else {
                    self.declare_term(name, self.our_var_decl);
                }
            }
            // Declarations are collected scope-blind. A callable parameter
            // (`&f`, also a role's `role R[&f]`) is in scope as the routine
            // `f`.
            // The bare name of `f := 3` is judged as a call, `&f` as a routine.
            // An assignment declares nothing.
            NameKind::AssignTarget => {}
            // `visit_param` has told a variable from a term.
            NameKind::Param => {}
            NameKind::BlockParam if name.starts_with('&') => self.declare_code_var(name),
            NameKind::BlockParam => {
                self.block_params.insert(bare_name(name).to_string());
            }
            // A loop's label is a term too, but the parser has made the uses
            // in its scope the label itself: a word left of that name is
            // another scope's (`{ L: for 1 { } }; say L`).
            NameKind::Decl => self.declare(name),
            _ => {}
        }
    }
}
