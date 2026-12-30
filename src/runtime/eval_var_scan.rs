//! The undeclared-variable scan of an `EVAL`'d snippet: a typed AST visitor
//! (ADR-0137) with a stack of lexical scopes.
//!
//! **Declarations** are seen everywhere, in source order. A declaration
//! enters the innermost scope — a `my` initializer already sees the new name
//! (`my $x = $x`), a use *before* an embedded `my` does not
//! (`$foo ~ my $foo`) — and a block, routine, type body or closure opens a
//! scope that ends with it. A condition or loop header (`if my $x = ...`,
//! `loop (my $i = 0; ...)`) declares into the enclosing scope, as in rakudo.
//!
//! **Uses** are judged in every position, as rakudo does. A free variable
//! the snippet does not declare may be a lexical of the *caller's* static
//! scopes, which rakudo's pads hold from their entry even when it is declared
//! later in the source (`{ sub e($s) { EVAL $s }; e('!$y.defined'); my $y }`
//! is fine). The run-time env does not hold such a name yet, so the compiler
//! records, for every chunk that calls `EVAL`, the names its enclosing static
//! scopes declare (`CompiledCode::eval_scopes`, #10511), and the scan
//! accepts those too. A placeholder (`$^b`) declares its bare name in its block
//! from where it is written (`placeholders.rs`).

use super::*;
use crate::ast::ParamDef;
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmt, walk_stmts};
use crate::regex_tree::RegexNode;

mod adverb_names;
mod forward;
mod placeholders;
mod suggest;
mod type_vars;
mod regex_vars;
mod signature;
mod spelling;
pub(super) use forward::first_var_used_before_unit_declares;
use forward::ForwardUses;
use placeholders::PlaceholderScopes;

/// A variable used without a declaration: its sigil, its name and what may have
/// been meant. A placeholder (`^a`) is one whose plain name its block has used
/// already; the last field is then the kind of the block, `block` or `sub`.
pub(super) type Undeclared = (&'static str, String, Vec<String>);

/// The sigil slot of an [`Undeclared`] for the target of `f = 3`, which names
/// no variable and no term.
pub(super) const CALL_BEFORE_ASSIGNMENT: &str = "=";

/// The sigil slot of an [`Undeclared`] for a term that a signature literal
/// binds and nothing declares.
pub(super) const UNBOUND_TERM: &str = "\\";

/// The first variable used without a declaration in scope, as
/// `(sigil, name, suggestions)`, and the line of the statement that uses it.
// Cost: O(n * d), n = size of the snippet's AST, d = depth of the scope
// stack.
pub(super) fn first_undeclared_var(
    interp: &Interpreter,
    stmts: &[Stmt],
) -> Option<(Undeclared, i64)> {
    let mut scan = UndeclaredVars {
        interp,
        placeholders: PlaceholderScopes::of(stmts),
        package_exports: super::eval_package_exports::package_exported_vars(stmts),
        scopes: vec![HashSet::new()],
        defined_params: HashSet::new(),
        spellings: Default::default(),
        declared_types: Vec::new(),
        strict: true,
        judged_stmt: true,
        forward: None,
        bind_mode: false,
        outer_bind: None,
        in_signature_bind: false,
        found: None,
        line: 0,
    };
    walk_stmts(&mut scan, stmts);
    scan.found.map(|found| (found, scan.line))
}

/// The first `:=` of the snippet whose target is a lexical of the scope
/// around the `EVAL` rather than one the snippet declares, as the target's
/// source spelling (`$x`, `@a`, `&h`), or `\t` for a term. Rakudo refuses it while compiling the
/// `EVAL` (`X::Bind`, "Cannot use bind operator with this left-hand side");
/// a bind to a variable the snippet declares itself is fine (#14657).
// Cost: O(n * d), n = size of the snippet's AST, d = depth of the scope
// stack.
pub(super) fn first_outer_bind(interp: &Interpreter, stmts: &[Stmt]) -> Option<String> {
    let mut scan = UndeclaredVars {
        interp,
        placeholders: PlaceholderScopes::default(),
        package_exports: super::eval_package_exports::package_exported_vars(stmts),
        scopes: vec![HashSet::new()],
        defined_params: HashSet::new(),
        spellings: Default::default(),
        declared_types: Vec::new(),
        strict: true,
        judged_stmt: true,
        forward: None,
        bind_mode: true,
        outer_bind: None,
        in_signature_bind: false,
        found: None,
        line: 0,
    };
    walk_stmts(&mut scan, stmts);
    scan.outer_bind
}

/// The name a declaration (variable, parameter, attribute alias) puts in
/// scope, without its slurpy/capture markers: a scalar without its `$` (the
/// form a `$x` use is looked up by), any other container with its sigil, so
/// `my @barf` does not declare `$barf`.
fn declared_var_name(name: &str) -> &str {
    // A `$self` lexical keeps its reserved key (ADR-0061), the form its uses
    // name too.
    if name == crate::env::LEX_SELF {
        return name;
    }
    let name = name.trim_start_matches(['\\', '*', '|', ':']);
    name.strip_prefix('$').unwrap_or(name)
}

/// The variables (`$x`, `@a`) a `require`'s literal import list names.
// Cost: O(a), a = arguments.
fn require_imported_vars(args: &[Expr]) -> impl Iterator<Item = String> + '_ {
    args.iter()
        .flat_map(|arg| match arg {
            Expr::ArrayLiteral(items) => items.as_slice(),
            // `<$x>` with one item is a bare string literal, not a list.
            _ => std::slice::from_ref(arg),
        })
        .filter_map(|item| match item {
            Expr::Literal(value) => match value.view() {
                crate::ast::LitView::Str(s) if s.starts_with(['$', '@', '%']) => {
                    Some(s.to_string())
                }
                _ => None,
            },
            _ => None,
        })
}

/// A variable name the check never judges: the topic and placeholder
/// arrays, special and match variables, twigil forms (dynamic, compile-time,
/// placeholder, attribute, pod), package-qualified and compiler-synthesized
/// names.
fn is_exempt(name: &str) -> bool {
    matches!(name, "_" | "/" | "!" | "self" | "¢")
        || name.starts_with(['*', '?', '^', '~', '.', '!', ':', '='])
        || crate::qualified::is_qualified_str(name)
        || name.starts_with("CALLER")
        || name.starts_with("DYNAMIC")
        || name.starts_with("__")
        || name.chars().next().is_some_and(char::is_numeric)
        // A code attribute or variable in its scalar spelling (`$&!x`).
        || name.starts_with('&')
        // An extended identifier whose adverb value still awaits BEGIN-time
        // evaluation (`$a:foo«$c»`) does not yet spell the name it will look
        // up -- only the compiler knows the `constant` environment that
        // decides it (`compiler::adverb_interp`).
        || crate::adverb_name::needs_interp(name)
}

struct UndeclaredVars<'a> {
    interp: &'a Interpreter,
    /// The snippet's placeholder parameters, by block.
    placeholders: PlaceholderScopes,
    /// The variables each package the snippet declares exports, which an
    /// `import` of it declares.
    package_exports: std::collections::HashMap<String, Vec<String>>,
    /// Lexical scopes, innermost last, of names in `declared_var_name` form.
    scopes: Vec<HashSet<String>>,
    /// The names the parameter definitions of the node being visited declare
    /// (`signature.rs`).
    defined_params: HashSet<String>,
    /// Which scalars are declared with their `$`.
    spellings: spelling::ScalarSpellings,
    /// The classes the snippet has declared so far: they are registered only
    /// when it runs, but a suggestion may name them.
    declared_types: Vec<String>,
    /// `no strict` is in effect: an assignment declares its target and no
    /// use is judged.
    strict: bool,
    /// The narrow compunit mode ([`first_var_used_before_unit_declares`]).
    forward: Option<ForwardUses>,
    /// The outer-bind mode ([`first_outer_bind`]): no use is judged; a `:=`
    /// whose target is a lexical of the scope around the `EVAL`, not one the
    /// snippet declares, is recorded in `outer_bind`.
    bind_mode: bool,
    outer_bind: Option<String>,
    /// Inside the statements a `:(...) := ...` expands to.
    in_signature_bind: bool,
    /// The statement being visited is a statement of a statement list (not
    /// one embedded in an expression): its assignment target is judged.
    judged_stmt: bool,
    found: Option<Undeclared>,
    /// The line of the statement being visited, which stands once `found` does.
    line: i64,
}

impl UndeclaredVars<'_> {
    pub(super) fn declare(&mut self, name: &str) {
        self.spellings.note_other(name);
        self.declare_variable(name);
    }

    /// [`Self::declare`] for a variable declaration, which
    /// `ScalarSpellings::note_declaration` notes.
    fn declare_variable(&mut self, name: &str) {
        let scope = self.scopes.last_mut().expect("the unit scope");
        // A sigiled term (`constant term:<$box>`) is used by its whole name.
        if name.starts_with('$') {
            scope.insert(name.to_string());
        }
        scope.insert(declared_var_name(name).to_string());
        // `my $y:a(1)`: canonicalized by the compiler, after this scan.
        if let Some(key) = adverb_names::marked_key(declared_var_name(name)) {
            scope.insert(key);
        }
    }

    pub(super) fn is_declared(&self, name: &str) -> bool {
        self.scopes.iter().any(|s| s.contains(name))
            || adverb_names::use_keys(name).any(|key| self.scopes.iter().any(|s| s.contains(&key)))
    }

    /// Whether `name` is a file-scope lexical of the running routine's own
    /// compunit, which is not in `env` (an imported `our $x is export` among
    /// them): the two unit-lexical redirects of the by-name read chokepoint
    /// (`get_env_with_main_alias`), without its package-variable fallbacks,
    /// which would make an `our` of an unrelated block look declared.
    // Cost: O(1) hash probes.
    fn unit_lexical_declares(&self, name: &str) -> bool {

        self.interp.unit_scope_lexical(name, None).is_some()
            || (self.interp.any_lexical_package_frame()
                && self.interp.module_imported_lexical(name).is_some())
    }

    /// Whether the run-time env around the `EVAL` binds `name`. A caller
    /// cell `Raku::Compiler.eval` hands its unit only so that a callback the
    /// unit runs writes the cell it captured (#16977) is not a declaration the
    /// unit's own code sees: a unit run without an outer context sees the
    /// setting only.
    // Cost: O(d) hash probes, d = env tiers.
    pub(super) fn env_declares(&self, name: &str) -> bool {
        if let Some(names) = &self.interp.module.eval_context_lexicals
            && crate::env::is_eval_context_lexical(name)
        {
            return names.contains(&crate::symbol::Symbol::intern(name));
        }
        self.interp.env().contains_key(name) && !self.interp.eval.repl_unit_hides(name)
    }

    /// Whether a static scope around the `EVAL` call declares `name`, here or
    /// later in its source (`CompiledCode::eval_scopes`): the run-time
    /// env does not hold a lexical declared after the call yet (#10511).
    // Cost: O(s log n), s = the scopes the call may be in, n = their names.
    pub(super) fn caller_scope_declares(&self, name: &str) -> bool {
        if let Some(names) = &self.interp.module.eval_context_lexicals {
            return names.contains(&crate::symbol::Symbol::intern(name));
        }
        self.eval_scopes().iter().any(|scope| {
            scope
                .names
                .binary_search_by(|known| known.as_str().cmp(name))
                .is_ok()
        })
    }

    /// The names in scope at the `EVAL` call ([`Interpreter::eval_scope_names`]).
    // Cost: O(1).
    fn eval_scopes(&self) -> &[crate::opcode::EvalScope] {
        // The compunit mode runs at CHECK time, outside any `EVAL` call: the
        // running code may still name a chunk of an earlier run.
        if self.forward.is_some() {
            return &[];
        }
        self.interp.eval_scope_names()
    }

    /// Runs `f` with the given judging state, restoring the current one.
    fn judging(&mut self, judged_stmt: bool, f: impl FnOnce(&mut Self)) {
        let saved = self.judged_stmt;
        self.judged_stmt = judged_stmt;
        f(self);
        self.judged_stmt = saved;
    }

    fn in_scope(&mut self, f: impl FnOnce(&mut Self)) {
        // `use strict` / `no strict` hold to the end of their block.
        let strict = self.strict;
        self.scopes.push(HashSet::new());
        self.placeholders.open();
        f(self);
        self.placeholders.close();
        self.scopes.pop();
        self.strict = strict;
    }

    fn check_var(&mut self, expr: &Expr) {
        if self.found.is_some() || !self.strict || self.bind_mode {
            return;
        }
        let found = match expr {
            Expr::Var(name) => self.undeclared_scalar(name),
            Expr::ArrayVar(name) => self.undeclared_container("@", name),
            Expr::HashVar(name) => self.undeclared_container("%", name),
            _ => None,
        };
        if self.forward_ignores(found.as_ref()) {
            self.note_outer_use(expr);
            return;
        }
        if found.is_none() {
            self.note_outer_use(expr);
        }
        self.found = found;
    }

    fn undeclared_scalar(&self, name: &str) -> Option<Undeclared> {
        if let Some(verdict) = self.undeclared_type_var(name) {
            return verdict;
        }
        // A term `x` declares no `$x`.
        if is_exempt(name)
            || (self.is_declared(name) && !self.spellings.is_only_term(name))
            || self.caller_scope_declares(name)
        {
            return None;
        }
        let env = self.interp.env();
        let sigiled = format!("${}", name);
        if self.env_declares(&sigiled) {
            return None;
        }
        // A bare-name environment entry only declares the scalar `$name` if it
        // is an actual variable. A class/sub named `Foo` is stored bare (as a
        // type object), but does NOT declare the scalar `$Foo` -- in Raku
        // `$Foo` is its own (undeclared) symbol.
        // A file-scope lexical of the running routine's own compunit (an
        // imported `our $x is export` among them) is not in `env`: the by-name
        // read chokepoint redirects to the unit's store, and so does this.
        // A sub of the same name does not hide a real variable: `my $Out = [];
        // sub Out { $Out }` declares both, and the bare entry then holds the
        // variable's value, not the sub.
        let bare_holds_variable = env.get(name).is_some_and(|v| {
            !matches!(
                v.deref_container().view(),
                ValueView::Package(_) | ValueView::Routine { .. } | ValueView::Sub(_)
            )
        });
        // A class of the same spelling does not hide it either: the bare entry
        // holds the variable's value, not the type object (`class Out {}` in
        // the caller, `my $Out = []` in a saved REPL context, #17087).
        if (self.env_declares(name) || self.unit_lexical_declares(name))
            && (bare_holds_variable
                || (!self.names_a_type(name) && !self.interp.has_function(name)))
        {
            return None;
        }
        let suggestions = self.variable_suggestions(&sigiled);
        Some(("$", name.to_string(), suggestions))
    }

    /// Whether `name` is the registered name of a type or package.
    // Cost: O(1) expected.
    fn names_a_type(&self, name: &str) -> bool {
        let registry = self.interp.types.registry();
        registry.classes.contains_key(name)
            || registry.roles.contains_key(name)
            || registry.subsets.contains_key(name)
            || registry.enum_types.contains_key(name)
            || registry.package_kinds.contains_key(name)
    }

    fn undeclared_container(&self, sigil: &'static str, name: &str) -> Option<Undeclared> {
        let sigiled = format!("{}{}", sigil, name);
        if is_exempt(name)
            || self.is_declared(name)
            || self.is_declared(&sigiled)
            || self.caller_scope_declares(&sigiled)
        {
            return None;
        }
        // A type or routine `Foo` declares no `@Foo`.
        let bare_is_code_or_type = self.interp.env().get(name).is_some_and(|v| {
            matches!(
                v.deref_container().view(),
                ValueView::Package(_) | ValueView::Routine { .. } | ValueView::Sub(_)
            )
        });
        if self.env_declares(&sigiled)
            || (self.env_declares(name) && !bare_is_code_or_type)
            || self.unit_lexical_declares(&sigiled)
        {
            return None;
        }
        let suggestions = self.variable_suggestions(&sigiled);
        Some((sigil, name.to_string(), suggestions))
    }

    /// Record `name :=` when `name` is a lexical of the scope around the
    /// `EVAL` that the snippet does not declare.
    // Cost: O(d + 1) hash probes, d = depth of the scope stack.
    fn note_outer_bind(&mut self, name: &str, target_is_sigilless: bool) {
        if self.outer_bind.is_some() {
            return;
        }
        if target_is_sigilless || name.starts_with('\\') {
            self.note_outer_term_bind(name.trim_start_matches('\\'));
            return;
        }
        let (sigil, bare) = match name.chars().next() {
            Some(c @ ('@' | '%' | '&')) => (c, &name[1..]),
            _ => ('$', name.trim_start_matches('$')),
        };
        let spelled = if sigil == '$' {
            bare.to_string()
        } else {
            name.to_string()
        };
        if bare.is_empty()
            || (sigil != '&' && is_exempt(bare))
            || self.is_declared(&spelled)
            || self.is_declared(bare)
        {
            return;
        }
        let sigiled = format!("{sigil}{bare}");
        let outer = self.caller_scope_declares(&spelled)
            || self.caller_scope_declares(&sigiled)
            || self.env_declares(&sigiled)
            || self.unit_lexical_declares(&sigiled)
            || (sigil == '$'
                && self.env_declares(bare)
                && !self.interp.types.registry().classes.contains_key(bare)
                && !self.interp.has_function(bare));
        if outer {
            self.outer_bind = Some(sigiled);
        }
    }

    /// `t := 5` where `t` is a constant or a `\t` of the scope around the
    /// `EVAL`: recorded as `\t`.
    // Cost: O(1) probes per scope around the `EVAL`.
    fn note_outer_term_bind(&mut self, bare: &str) {
        if bare.is_empty() || is_exempt(bare) || self.is_declared(bare) {
            return;
        }
        let spelled = format!("\\{bare}");
        if self.caller_scope_declares(&spelled)
            || self.caller_scope_declares(bare)
            || self.env_declares(&spelled)
            || self.unit_lexical_declares(&spelled)
        {
            self.outer_bind = Some(spelled);
        }
    }

    /// The target of `$x = ...` must be declared (assignment does not declare
    /// under `use strict`); under `no strict` it declares a package variable.
    fn assign_target(&mut self, name: &str, target_is_sigilless: bool) {
        if !self.strict {
            self.declare(name);
            return;
        }
        // A sigil-less target naming an in-scope constant is the term, not an
        // undeclared `$name` (#9962), and so is a type-like one (`Nil = 5`);
        // the store itself reports the immutable value.
        if !self.judged_stmt
            || target_is_sigilless
                && (self.interp.term_binding(name).is_some()
                    || name.starts_with(|c: char| c.is_uppercase()))
        {
            return;
        }
        // `my $f; f = 3` forgets the `$`, and so does `my $f; EVAL 'f = 3'`.
        let outer_scalar = || {
            !self.is_declared(name)
                && self.env_declares(name)
                && !self.interp.env_holds_term(name, &HashSet::new())
        };
        if target_is_sigilless && (self.spellings.is_only_sigiled(name) || outer_scalar()) {
            self.found = Some((CALL_BEFORE_ASSIGNMENT, name.to_string(), Vec::new()));
            return;
        }
        // A code variable or code attribute (`&f = ...`, `&!cb = ...`) is not
        // a variable this scan judges.
        if name.starts_with('&') {
            return;
        }
        let lhs = if let Some(base) = name.strip_prefix('@') {
            Expr::ArrayVar(base.to_string())
        } else if let Some(base) = name.strip_prefix('%') {
            Expr::HashVar(base.to_string())
        } else {
            Expr::Var(name.trim_start_matches('$').to_string())
        };
        // `foo .= new` assigns to a type of the unit, `v = 4` to a term.
        if target_is_sigilless
            && (self.spellings.is_term(name)
                || self
                    .forward
                    .as_ref()
                    .is_some_and(|forward| forward.type_names.contains(name)))
        {
            return;
        }
        let judged_before = self.found.is_some();
        self.check_var(&lhs);
        // No term has the name `f` of `f = 3`, so rakudo reads a call of a
        // routine `f`, which looks for its first argument at the `=`.
        if target_is_sigilless
            && !judged_before
            && let Some((sigil, _, suggestions)) = &mut self.found
        {
            *sigil = CALL_BEFORE_ASSIGNMENT;
            suggestions.clear();
        }
    }

    /// The term `name` a signature literal binds (`:(\a) := \(4)`).
    // Cost: O(d), d = depth of the scope stack.
    fn bound_term(&mut self, name: &str) {
        let declared = self.is_declared(name) && !self.spellings.is_only_sigiled(name)
            || self.interp.term_binding(name).is_some();
        if declared || !self.strict || self.bind_mode || self.found.is_some() {
            return;
        }
        let found = Some((UNBOUND_TERM, name.to_string(), Vec::new()));
        if !self.forward_ignores(found.as_ref()) {
            self.found = found;
        }
    }

    /// A routine body's scope: its parameters (declared as the signature is
    /// walked).
    fn routine(&mut self, param_defs: &[ParamDef], stmt: &Stmt) {
        self.in_scope(|v| {
            v.placeholders.enter_routine();
            v.with_signature(param_defs, |v| v.judging(true, |v| walk_stmt(v, stmt)))
        });
    }

    /// A class or role body's scope: its attributes (`has $.x` makes `$!x`
    /// available, the alias form `has $x` also `$x`) and its body lexicals,
    /// which every method of the body sees, wherever they are declared.
    fn type_body(&mut self, body: &[Stmt], stmt: &Stmt) {
        if let Stmt::ClassDecl { name, .. } = stmt {
            self.declared_types.push(name.resolve().to_string());
        }
        self.in_scope(|v| {
            v.declare_type_body_vars(stmt);
            // `has ($a, $b)` arrives as a synthetic block of declarations.
            let mut pending = vec![body];
            while let Some(list) = pending.pop() {
                for s in list {
                    match s {
                        Stmt::HasDecl { name, is_alias, .. } => {
                            let attr = name.resolve();
                            // Rakudo's "did you mean" for a bare `$name` that
                            // refers to an attribute suggests `$!name`.
                            v.declare(&format!("!{}", attr));
                            if *is_alias {
                                v.declare(&attr);
                            }
                        }
                        Stmt::VarDecl { name, .. } => {
                            v.spellings.note_declaration(s);
                            v.declare_variable(name);
                        }
                        crate::ast::sequence!(inner) => pending.push(inner),
                        _ => {}
                    }
                }
            }
            let defs = match stmt {
                Stmt::RoleDecl {
                    type_param_defs, ..
                } => type_param_defs.as_slice(),
                _ => &[],
            };
            v.with_signature(defs, |v| v.judging(true, |v| walk_stmt(v, stmt)));
        });
    }
}

impl<'ast> Visit<'ast> for UndeclaredVars<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found.is_some() {
            return;
        }
        match stmt {
            Stmt::SetLine(line, ..) => self.line = *line,
            Stmt::No { module, .. } if module == "strict" => self.strict = false,
            Stmt::Use { module, .. } if module == "strict" => self.strict = true,
            Stmt::Use { module, tags, .. }
                if !crate::runtime::begin_prologue::is_known_pragma_name(module)
                    && module != "lib"
                    && !module.starts_with("MONKEY") =>
            {
                self.forward_use(module, tags)
            }
            Stmt::Import { module, .. } => {
                if let Some(names) = self.package_exports.get(module).cloned() {
                    for name in &names {
                        self.declare(name);
                    }
                }
            }
            Stmt::EnumDecl { variants, .. } => {
                self.spellings.note_enum(variants);
                walk_stmt(self, stmt);
            }
            // `:($x) := \(4)` binds what the signature bound, also to a
            // variable around the `EVAL`: no `:=` as a program writes it.
            crate::ast::sequence!(stmts)
                if self.bind_mode && crate::ast::signature_bind::is_expansion(stmts) =>
            {
                let outer = std::mem::replace(&mut self.in_signature_bind, true);
                walk_stmts(self, stmts);
                self.in_signature_bind = outer;
            }
            // Only uses after it see the new name (`$foo ~ my $foo` is
            // undeclared); its own initializer already does (`my $x = $x`).
            Stmt::VarDecl { name, .. } => {
                self.spellings.note_declaration(stmt);
                self.declare_variable(name);
                self.judging(false, |v| walk_stmt(v, stmt));
            }
            Stmt::Assign {
                name,
                expr,
                op,
                target_is_sigilless,
                ..
            } => {
                if self.bind_mode
                    && !self.in_signature_bind
                    && matches!(op, crate::ast::AssignOp::Bind)
                {
                    self.note_outer_bind(name, *target_is_sigilless);
                }
                if *target_is_sigilless && matches!(op, crate::ast::AssignOp::Bind) {
                    self.bound_term(name);
                } else {
                    self.assign_target(name, *target_is_sigilless);
                }
                self.judging(false, |v| v.visit_expr(expr));
            }
            // `temp $x`, `let $x = 3`: only a declared variable can be saved.
            Stmt::Let {
                name,
                nested_lvalue,
                ..
            } => {
                if !*nested_lvalue && !name.is_empty() && self.strict {
                    self.judging(true, |v| v.assign_target(name, false));
                }
                self.judging(false, |v| walk_stmt(v, stmt));
            }
            Stmt::Expr(_) | Stmt::Say(_) | Stmt::Print(_) | Stmt::Put(_) | Stmt::Note(_) => {
                self.judging(false, |v| walk_stmt(v, stmt));
            }
            // A condition or loop header declares into the enclosing scope;
            // the bodies are scopes of their own.
            // The binding of a placeholder's plain name the compiler added.
            stmt if crate::ast::placeholder_names::is_plain_name_bind(stmt) => {}
            // A statement modifier opens no scope: `my $x = 1 for ^1; $x`.
            Stmt::If {
                is_statement_modifier: true,
                ..
            }
            | Stmt::While {
                is_statement_modifier: true,
                ..
            }
            | Stmt::For {
                is_statement_modifier: true,
                ..
            }
            | Stmt::Given {
                is_statement_modifier: true,
                ..
            } => self.judging(true, |v| v.modified(stmt)),
            Stmt::If {
                cond,
                then_branch,
                else_branch,
                binding_var,
                ..
            } => self.judging(true, |v| {
                v.visit_expr(cond);
                // What the condition of an `elsif` (a lone `If` in the `else`
                // branch) declares belongs to the scope around the `if`.
                let elsif = binding_var.is_none() && matches!(&else_branch[..], [Stmt::If { .. }]);
                let branches: &[&Vec<Stmt>] = if elsif {
                    &[then_branch]
                } else {
                    &[then_branch, else_branch]
                };
                for branch in branches {
                    v.in_scope(|v| {
                        if let Some(b) = binding_var {
                            v.declare(b);
                        }
                        walk_stmts(v, branch);
                    });
                }
                if elsif {
                    walk_stmts(v, else_branch);
                }
            }),
            Stmt::While { cond, body, .. } => self.judging(true, |v| {
                v.visit_expr(cond);
                v.in_scope(|v| walk_stmts(v, body));
            }),
            Stmt::Loop {
                init,
                cond,
                step,
                body,
                ..
            } => self.judging(true, |v| {
                if let Some(init) = init {
                    walk_stmts(v, std::slice::from_ref(init));
                }
                for e in [cond, step].into_iter().flatten() {
                    v.visit_expr(e);
                }
                v.in_scope(|v| walk_stmts(v, body));
            }),
            // A method hoisted out of a nested block of its package body reads
            // that block's lexicals, which are not in scope at its new place.
            // The block keeps a `NestedMethodCapture` marker with the same
            // signature and body, walked where those lexicals are declared
            // (#15468).
            Stmt::MethodDecl {
                nested_capture_index: Some(_),
                ..
            } => {}
            Stmt::SubDecl { param_defs, .. } | Stmt::MethodDecl { param_defs, .. } => {
                self.routine(param_defs, stmt)
            }
            Stmt::ClassDecl { body, .. } | Stmt::RoleDecl { body, .. } => {
                self.type_body(body, stmt)
            }
            // A statement-form phaser (`BEGIN my $c = ...`) declares into the
            // enclosing scope; its block form (`BEGIN { my $c }`, whose body
            // starts with a `SetLine`) is a scope of its own, below. The
            // parser marks the statement form `bare`, whatever statement it
            // holds (`NEXT (state $b) max= $_`).
            // So does a declaration's lifted trait application: its trait
            // arguments are written in the declaration's scope
            // (`my @c is probe(my $r); say $r`, #22490).
            Stmt::Phaser { body, bare, .. }
                if *bare
                    || matches!(body.as_slice(), [Stmt::VarDecl { .. }])
                    || crate::var_trait_lift::is_trait_body(body) =>
            {
                self.judging(true, |v| walk_stmts(v, body))
            }
            // A block's statements are judged as the snippet's are.
            Stmt::Block(_) => {
                self.in_scope(|v| v.judging(true, |v| walk_stmt(v, stmt)))
            }
            crate::ast::sequence!(_) => self.judging(true, |v| walk_stmt(v, stmt)),
            // Every other statement with a body opens a scope for it (its
            // parameters, reported as names, are declared there).
            // A phaser's body is moved away from where the source wrote it
            // (the mainline's ENTER, BEGIN and `our` declarations go to the
            // unit's head), so in the compunit mode it is no evidence of a
            // use before a declaration.
            Stmt::Phaser { .. } => self.in_scope(|v| {
                v.in_lenient_code(|v| {
                    v.in_moved_code(|v| v.judging(true, |v| walk_stmt(v, stmt)))
                })
            }),
            Stmt::Package { .. } | Stmt::AugmentClass { .. } | Stmt::PackageRuntimeBody { .. } => {
                // A type body's run-time statements are moved to a
                // `PackageRuntimeBody` by the BEGIN prologue.
                self.in_scope(|v| {
                    v.declare_type_body_vars(stmt);
                    v.judging(true, |v| walk_stmt(v, stmt))
                })
            }
            // Its topic declares into the enclosing scope (`given my $x = 2
            // { ... }; $x`), as a condition does.
            Stmt::Given { topic, body, .. } => self.judging(true, |v| {
                v.visit_expr(topic);
                v.in_scope(|v| {
                    walk_stmts(v, body);
                })
            }),
            // Its iterable declares into the enclosing scope (`for my @a =
            // 1, 2 { }; @a`); its parameters are the body's.
            Stmt::For {
                iterable,
                param,
                param_def,
                params,
                params_def,
                body,
                ..
            } => self.judging(true, |v| {
                v.visit_expr(iterable);
                let defs = || param_def.iter().chain(params_def);
                v.in_scope(|v| {
                    v.with_signature(defs(), |v| {
                        for name in param.iter().chain(params) {
                            v.visit_name(name, NameKind::BlockParam);
                        }
                        for p in defs() {
                            v.visit_param(p);
                        }
                    });
                    walk_stmts(v, body);
                })
            }),
            Stmt::Whenever { param_defs, .. }
            | Stmt::TokenDecl { param_defs, .. }
            | Stmt::RuleDecl { param_defs, .. }
            | Stmt::ProtoDecl { param_defs, .. } => self.in_scope(|v| {
                v.with_signature(param_defs, |v| v.judging(true, |v| walk_stmt(v, stmt)))
            }),
            Stmt::When { .. }
            | Stmt::Default(_)
            | Stmt::Catch(_)
            | Stmt::Control(_)
            | Stmt::React { .. } => {
                self.in_scope(|v| v.judging(true, |v| walk_stmt(v, stmt)))
            }
            _ => self.judging(true, |v| walk_stmt(v, stmt)),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found.is_some() {
            return;
        }
        match expr {
            Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_) => {
                self.declare_placeholder(expr);
                self.check_var(expr);
            }
            Expr::AssignExpr {
                name,
                is_bind: true,
                ..
            } if self.bind_mode => {
                self.note_outer_bind(name, false);
                walk_expr(self, expr);
            }
            // `say $w = 2`, `if $w = 2 { }`: the target must be declared, as
            // that of a statement (`assign_target`). A term key (`\t`, or `$t` of
            // `term:<$t>`) and a code variable are not judged there either.
            Expr::AssignExpr { name, .. }
                if self.strict
                    && !name.starts_with(['&', '$', '\\'])
                    && !name.contains("__mutsu") =>
            {
                self.judging(true, |v| v.assign_target(name, false));
                self.judging(false, |v| walk_expr(v, expr));
            }
            // The replacement sees what the pattern declares.
            Expr::Subst {
                tree: Some(tree), ..
            }
            | Expr::NonDestructiveSubst {
                tree: Some(tree), ..
            } => {
                crate::ast_visit::walk_regex_tree(self, tree);
                walk_expr(self, expr);
            }
            // `require M <$x>` declares the variables its import list names.
            Expr::Call { name, args, .. } if *name == crate::sym!("require") => {
                for var in require_imported_vars(args) {
                    self.declare(&var);
                }
                self.judging(false, |v| walk_expr(v, expr));
            }
            // A desugaring's block is no scope: `(my $a, my $b) »=» (1, 2)`
            // declares `$a` and `$b` where it is written.
            Expr::DoBlock {
                origin: crate::ast::DoBlockOrigin::Desugar,
                ..
            } => self.judging(true, |v| walk_expr(v, expr)),
            // A statement prefix over a statement, not a block (`try my $x =
            // ...`, `once my $x`), is a thunk: its declarations go into the
            // enclosing scope, as in rakudo. A block form's body starts with
            // its `SetLine`.
            Expr::Try { body, .. }
            | Expr::Once { body }
            | Expr::Gather(body)
                if !matches!(body.first(), Some(Stmt::SetLine(..))) =>
            {
                self.judging(true, |v| walk_expr(v, expr))
            }
            // So is a phaser without a block (`(BEGIN my @l).push(1)`).
            Expr::PhaserExpr { body, .. } if matches!(body.as_slice(), [Stmt::Expr(_)]) => {
                self.judging(true, |v| walk_expr(v, expr))
            }
            // A supply block's `CLOSE` phaser is registered ahead of the
            // statements its body follows in the source (`supply { my $stop;
            // ...; CLOSE { $stop = True } }`), as the phaser it is.
            Expr::MethodCall { name, .. }
                if name.as_str() == "__mutsu_register_close_phaser" =>
            {
                self.in_lenient_code(|v| v.judging(false, |v| walk_expr(v, expr)))
            }
            // Closures and inline blocks are scopes of their own.
            Expr::AnonSub { .. }
            | Expr::AnonSubParams { .. }
            | Expr::Lambda { .. }
            | Expr::Block(_)
            | Expr::Gather(_)
            | Expr::DoBlock { .. }
            | Expr::Try { .. }
            | Expr::PhaserExpr { .. }
            | Expr::Once { .. } => self.in_scope(|v| {
                v.placeholders.enter(expr);
                let defs = match expr {
                    Expr::AnonSubParams { param_defs, .. } => param_defs.as_slice(),
                    _ => &[],
                };
                v.with_signature(defs, |v| v.judging(true, |v| walk_expr(v, expr)))
            }),
            // An assignment embedded in an expression declares nothing and
            // is judged as the expression it is part of.
            _ => self.judging(false, |v| walk_expr(v, expr)),
        }
    }

    fn visit_param(&mut self, param: &'ast ParamDef) {
        self.spellings.note_param(param);
        crate::ast_visit::walk_param(self, param);
    }

    // A regex's `:my $x` declarations are in scope after the regex too, as in
    // rakudo ("helps scoping the $c variable within the regex and beyond").
    fn visit_regex_node(&mut self, node: &'ast RegexNode) {
        if self.found.is_none() {
            self.regex_node(node);
        }
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        // A placeholder declares its name where it is written.
        let placeholder = name.trim_start_matches(['@', '%', '&']).starts_with([':', '^']);
        let declares = match kind {
            NameKind::Param => true,
            NameKind::BlockParam => !self.defined_params.contains(declared_var_name(name)),
            _ => false,
        };
        if declares && !placeholder {
            // A parameter spelled `$self` is reported by its bare name; its
            // uses name the reserved `$self` key (ADR-0061).
            if name == "self" {
                self.declare(crate::env::LEX_SELF);
            }
            self.declare(name);
        }
    }
}

