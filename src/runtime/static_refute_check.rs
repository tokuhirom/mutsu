//! CHECK-time refutation of statically typed calls (#18874).
//!
//! Rakudo's optimizer rejects, at CHECK time, a call it can prove will never
//! bind: `sub f(Int $x) {}; f("a")` is the compile-time `X::TypeCheck::Argument`
//! "Calling f(Str) will never work with declared signature (Int $x)", and
//! nothing in the unit runs. mutsu reaches the same verdict when the call site
//! executes (`calls_static_refute`); this pass reaches it before the mainline
//! runs, for the calls it can judge exactly.
//!
//! It judges only what it can know without running anything:
//!
//! - the callee is the declaration the call's scope sees, as in rakudo's
//!   optimizer: the plain `sub` of the name in the innermost nested scope
//!   around the call that declared it before the call (a block, a routine
//!   body), or else the unit's own: a plain `sub` declared once at its top
//!   level, or its top-level `multi` candidates (with at most one `proto`).
//!   A nested `multi` around the call adds candidates, so such a call is not
//!   judged; a method of the name is no routine a call reaches. No `&name`
//!   variable or parameter anywhere (it would shadow the routine; a plain
//!   `&name` reference or `.wrap` does not stop rakudo refuting the call). A multi is judged only
//!   when nothing else can add candidates: its name is no core or `Test`
//!   routine, and the unit imports no module. It is refuted when every
//!   candidate is, by the dispatcher's rules: a default, a `:D` smiley and an
//!   optional named parameter do not save a candidate;
//! - every argument is a literal (`Int`, `Num`, `Rat`, `Str`, `Bool`, `Nil`),
//!   a core type object (`Str`; a supertype of the parameter's type, such
//!   as `Cool` for `Int`, may still bind and is not refuted) or a scalar
//!   variable or parameter declared with a core type (`my Str $s`,
//!   `sub g(Str $s)`, at any depth), which stands for its type object when
//!   its name is declared nowhere else in the unit; none is named,
//!   and none is written as a word quote (`<a>`, which rakudo does not judge);
//! - the refutation is an arity mismatch, a required named parameter with no
//!   named argument, or a literal that fails a core nominal type (or the
//!   `Positional` / `Associative` / `Callable` of an `@` / `%` / `&`
//!   parameter). As in rakudo, a parameter with a default, an `is rw` one, a
//!   `:D`/`:U` smiley and a coercion type are left to the run-time binder.
//!   A native type (`int`, `uint8`) is left to it too. A signature with an
//!   optional named parameter is not judged at all, as in rakudo, and neither
//!   is a routine written without a signature (its `@_` / placeholders are
//!   not in its parameter list) or one with a type capture or a sub-signature.
//!
//! A call of a core routine (`chars 1, 2`) is judged by the number of
//! positionals its `proto` takes (#23218), when the unit neither declares nor
//! can import a routine of the name.
//!
//! Every refuted call is reported, as rakudo does: several are one
//! `X::Comp::Group`, each with its own position. The error points at the call (`<HERE>`). Its position is found in the text
//! of the innermost statement that holds the call, by matching the calls to
//! the name in that statement against the name's occurrences there; when the
//! counts differ the position cannot be told, and the call is left to the
//! run-time check as before. Exact or absent.

use std::collections::{HashMap, HashSet};

use crate::ast::{Expr, ParamDef, SrcSpan, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_param, walk_stmt, walk_stmts};
use crate::value::{RuntimeError, Value, ValueView};

use super::Interpreter;

mod args;
mod callees;
mod conditional;
mod eval_unit;
mod report;
pub(crate) use conditional::defer_past_check_phase;
use args::{
    static_arg, static_call_args, static_expr_args, typed_param, typed_var_decl, typed_vars,
};
use callees::callees;
use report::{call_offset, refutation_error, written_with_word_quote};

/// One call whose arguments are all static-shaped (see [`static_arg`]).
struct Site<'ast> {
    name: &'ast str,
    args: Vec<&'ast Expr>,
    /// The innermost statement holding the call.
    span: SrcSpan,
    /// The nested scopes around the call, outermost first (the unit's own
    /// scope is not listed), and the call's place in source order.
    scopes: Vec<u32>,
    order: u32,
}

/// A `sub` declared in a nested scope (a block, a routine body), which
/// shadows a routine of its name for the calls that see it.
struct InnerSub<'ast> {
    name: &'ast str,
    scope: u32,
    order: u32,
    stmt: &'ast Stmt,
}

/// What one walk over the unit collects.
#[derive(Default)]
struct Survey<'ast> {
    /// How often each name is declared, at any depth (a `sub`, a method, a
    /// package or type, a token).
    decls: HashMap<String, usize>,
    /// Names declared as a `&name` variable or parameter, which shadows a
    /// routine of the name where it is in scope. A plain `&name` reference
    /// (taken, passed, `.wrap`ped) does not: rakudo refutes the call all the
    /// same.
    code_vars: HashSet<String>,
    /// Names written as a plain `&name` reference anywhere. A `multi` written
    /// so is not judged: the reference can add candidates
    /// (`&p.add_dispatchee(&other)` at BEGIN time).
    code_refs: HashSet<String>,
    /// Whether the unit imports names from a module (`use`, `need`,
    /// `import`), whose `multi` candidates it cannot see. `Test` exports only
    /// its own functions, which are never judged.
    imports: bool,
    /// Names declared as a type anywhere in the unit.
    type_decls: HashSet<String>,
    /// How often each variable name (without its sigil) is declared, at any
    /// depth: a `my`/`our`/`state`, a parameter, a block or loop parameter.
    var_decls: HashMap<String, usize>,
    /// Every typed scalar declaration or parameter, at any depth, as its
    /// name and type (see `typed_vars`).
    typed: Vec<(&'ast str, &'ast str)>,
    /// Every by-name call whose arguments are all literals, in source order.
    sites: Vec<Site<'ast>>,
    /// The span of the statement the walk is in.
    span: SrcSpan,
    /// The scope the walk is in, innermost last: the unit's own scope is 0,
    /// and every statement list the walk enters is a new one. Statements
    /// are numbered in source order.
    scopes: Vec<u32>,
    next_scope: u32,
    order: u32,
    /// Every `sub` declared in a nested scope.
    inner_subs: Vec<InnerSub<'ast>>,
    /// How often each name is declared as a method, at any depth: a method
    /// is no routine a call by name reaches.
    methods: HashMap<String, usize>,
    /// The flat parameter names of the declaration being walked, which the
    /// walk reports before the same parameters' `ParamDef`s: a parameter
    /// is one declaration, counted once. Cleared at every statement and
    /// expression, so a name is only ever matched within its declaration.
    flat: Vec<String>,
    /// The sink calls of the feeds the walk has entered (`$n ==> f()`):
    /// a feed appends its source to that call's arguments at run time, so
    /// the written argument list proves nothing about its arity (CUID).
    feed_sinks: Vec<*const Expr>,
}

impl<'ast> Visit<'ast> for Survey<'ast> {
    fn visit_stmts(&mut self, body: &'ast [Stmt]) {
        self.flat.clear();
        let outer = self.span;
        let scope = if self.scopes.is_empty() {
            0
        } else {
            self.next_scope += 1;
            self.next_scope
        };
        self.scopes.push(scope);
        walk_stmts(self, body);
        self.scopes.pop();
        self.span = outer;
    }

    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        self.flat.clear();
        self.order += 1;
        match stmt {
            Stmt::SetLine(_, span) if *span != SrcSpan::NONE => self.span = *span,
            Stmt::Call { name, args, .. } => {
                if let Some(args) = static_call_args(args) {
                    self.push_site(name.as_str(), args);
                }
            }
            Stmt::SubDecl { name, .. } => {
                let scope = self.scopes.last().copied().unwrap_or(0);
                if scope != 0 {
                    self.inner_subs.push(InnerSub {
                        name: name.as_str(),
                        scope,
                        order: self.order,
                        stmt,
                    });
                }
            }
            Stmt::MethodDecl { name, .. } => {
                *self.methods.entry(name.to_string()).or_insert(0) += 1;
            }
            _ => {}
        }
        if let Some(typed) = typed_var_decl(stmt) {
            self.typed.push(typed);
        }
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        self.flat.clear();
        if let Expr::Feed { sink, .. } = expr {
            self.feed_sinks.push(sink.as_ref() as *const Expr);
        }
        if let Expr::Call { name, args, .. } = expr
            && !self.feed_sinks.contains(&(expr as *const Expr))
            && let Some(args) = static_expr_args(args)
        {
            self.push_site(name.as_str(), args);
        }
        walk_expr(self, expr);
    }

    fn visit_param(&mut self, param: &'ast ParamDef) {
        self.typed.extend(typed_param(param));
        walk_param(self, param);
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        match kind {
            NameKind::SubDecl | NameKind::Decl => {
                *self.decls.entry(name.to_string()).or_insert(0) += 1;
                if kind == NameKind::Decl {
                    self.type_decls.insert(name.to_string());
                }
            }
            NameKind::Module
                if name != "Test" && !super::undeclared_routines::module_imports_no_names(name) =>
            {
                self.imports = true;
            }
            NameKind::CodeVar => {
                self.code_refs
                    .insert(name.trim_start_matches('&').to_string());
            }
            NameKind::VarDecl | NameKind::Param | NameKind::BlockParam => {
                // A sigilless declaration (`my constant Int = Str`) may rebind
                // a type name, which the binder then judges (#21605).
                if kind == NameKind::VarDecl
                    && name.starts_with(|c: char| c.is_alphabetic() || c == '_')
                {
                    self.type_decls.insert(name.to_string());
                }
                if let Some(code) = name.strip_prefix('&') {
                    self.code_vars.insert(code.to_string());
                }
                let bare = name.trim_start_matches(['$', '@', '%', '&']);
                if kind == NameKind::Param
                    && let Some(at) = self.flat.iter().position(|flat| flat == bare)
                {
                    self.flat.swap_remove(at);
                    return;
                }
                if kind == NameKind::BlockParam {
                    self.flat.push(bare.to_string());
                }
                *self.var_decls.entry(bare.to_string()).or_insert(0) += 1;
            }
            // `has $x` is read as `$x` in the class's methods.
            NameKind::Attribute => {
                let bare = name.trim_start_matches(['$', '@', '%', '&', '.', '!']);
                *self.var_decls.entry(bare.to_string()).or_insert(0) += 1;
            }
            _ => {}
        }
    }
}

/// The signature a judged `sub` was declared with.
#[derive(Clone, Copy)]
struct Declared<'ast> {
    params: &'ast [ParamDef],
    return_type: Option<&'ast str>,
}

/// Which of rakudo's static checks judges a callee: an `only` sub's, a
/// multi's, which tries every candidate as the dispatcher would, or a core
/// routine's.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Rules {
    Only,
    Multi,
    /// A core routine's `proto`, by the number of positionals alone.
    Core,
}

/// The parameter type a positional literal must match, or `None` when the
/// binder, not the signature, decides (`is rw`, a coercion or parametric
/// type, a type the unit declares itself; for an `only` sub also a default
/// and a smiley, which a multi candidate's dispatch still judges: a literal
/// is defined, so `Int:D` is `Int` for it).
// Cost: O(t), t = length of the type name.
fn judged_type<'a>(
    param: &'a ParamDef,
    user_types: &HashSet<String>,
    rules: Rules,
) -> Option<&'a str> {
    if param.traits.iter().any(|t| t == "rw") || (rules == Rules::Only && param.default.is_some()) {
        return None;
    }
    let declared = param.type_constraint.as_deref().map(|ty| match rules {
        Rules::Multi => ty.strip_suffix(":D").unwrap_or(ty),
        Rules::Only | Rules::Core => ty,
    });
    let ty = match (declared, param.name.chars().next()) {
        (Some(ty), _) => ty,
        (None, Some('@')) => "Positional",
        (None, Some('%')) => "Associative",
        (None, Some('&')) => "Callable",
        (None, _) => return None,
    };
    // A native type (`int`, `uint8`) unboxes at run time: rakudo refutes
    // some of its mismatches statically and not others (`int` takes a Rat
    // until the binder truncates it), so the binder decides.
    if ty.contains([':', '(', '[', '{'])
        || crate::native_types::is_native_type_name(ty)
        || user_types.contains(ty)
        || !crate::known_types::is_known_type_constraint(ty)
    {
        return None;
    }
    Some(ty)
}

impl Interpreter {
    /// The CHECK-time refutation of the unit's statically typed calls, as the
    /// compile error rakudo raises for the first one; `Ok` when none can be
    /// told (see the module docs). `source` is the unit's text, which the
    /// statement spans index.
    // Cost: O(n + c * (p + s)), n = size of the unit, c = judged calls,
    // p = parameters of the callee, s = length of the call's statement.
    pub(crate) fn check_static_refutations(
        &mut self,
        stmts: &[Stmt],
        source: &str,
    ) -> Result<(), RuntimeError> {
        let refutations = self.static_refutations(stmts, source)?;
        report::grouped(
            refutations
                .into_iter()
                .filter(|refutation| refutation.conditions.is_empty())
                .map(|refutation| refutation.error)
                .collect(),
        )
    }

    /// Every call the CHECK-time pass refutes, in source order. A call to a
    /// routine with a user trait is conditional on the trait leaving the
    /// signature as written (ADR-18874), which only the unit's BEGIN-time
    /// run can tell: it names the callee.
    // Cost: as `check_static_refutations`.
    pub(crate) fn static_refutations(
        &mut self,
        stmts: &[Stmt],
        source: &str,
    ) -> Result<Vec<crate::unit_diagnostics::Refutation>, RuntimeError> {
        let mut survey = Survey::default();
        survey.visit_stmts(stmts);
        if survey.sites.is_empty() {
            return Ok(Vec::new());
        }
        let callees = {
            let wraps = self.dispatch.wraps.read();
            callees(stmts, &survey, &|site| {
                site != 0
                    && wraps
                        .site_prototypes
                        .get(&site)
                        .is_some_and(|prototype| !prototype.dispatchees.is_empty())
            })
        };
        let typed_vars = typed_vars(&survey);
        let mut errors: Vec<RuntimeError> = Vec::new();
        let mut conditions: Vec<Vec<(String, Vec<crate::ast::ParamDef>)>> = Vec::new();
        for (index, site) in survey.sites.iter().enumerate() {
            if survey.code_vars.contains(site.name) {
                continue;
            }
            let inner;
            let core: callees::Callee<'_>;
            let (rules, candidates, traited) = match survey.inner_callee(site) {
                Some(None) => continue,
                Some(Some(declared)) => {
                    inner = (Rules::Only, vec![declared], vec![false]);
                    (&inner.0, &inner.1, &inner.2)
                }
                None => match callees.get(site.name) {
                    Some((rules, candidates, traited)) => (rules, candidates, traited),
                    None if self.core_routine_refused(&survey, site) => {
                        core = (Rules::Core, Vec::new(), Vec::new());
                        (&core.0, &core.1, &core.2)
                    }
                    None => continue,
                },
            };
            let Some(args) = site
                .args
                .iter()
                .map(|arg| static_arg(arg, &typed_vars))
                .collect::<Option<Vec<Value>>>()
            else {
                continue;
            };
            // A type object the unit redeclares (a class, a sub of the name)
            // is not the core one.
            let redeclared = args.iter().any(|arg| {
                matches!(arg.view(), ValueView::Package(name)
                    if survey.decls.contains_key(name.as_str()))
            });
            if redeclared {
                continue;
            }
            // `Rules::Core` has no candidates here: its arity was judged.
            let refuted = candidates
                .iter()
                .all(|declared| self.refutes(declared.params, &args, &survey.type_decls, *rules));
            if !refuted {
                continue;
            }
            let Some(at) = call_offset(&survey.sites, index, source) else {
                continue;
            };
            if written_with_word_quote(source, at + site.name.len(), site.span) {
                continue;
            }
            errors.push(refutation_error(
                site.name, *rules, candidates, &args, source, at,
            ));
            conditions.push(
                candidates
                    .iter()
                    .zip(traited)
                    .filter(|(_, traited)| **traited)
                    .map(|(declared, _)| (site.name.to_string(), declared.params.to_vec()))
                    .collect(),
            );
        }
        // rakudo's refutation is a compile error: its exception does
        // `X::Comp` (`X::TypeCheck::Argument+{X::Comp}`), whose position names
        // the unit as its `$?FILE` spells it (#19994). The position is stored
        // after the mixin, which initializes the role's own attributes.
        let file = self.env.get("?FILE").cloned();
        for error in &mut errors {
            if let Some(exception) = error.exception.take() {
                let comp = Value::package(crate::sym!("X::Comp"));
                let mixed = self
                    .eval_does_values(*exception.clone(), comp)
                    .unwrap_or_else(|_| *exception.clone());
                report::stamp_comp_position(&exception, &mixed, file.as_ref());
                self.set_comp_role_position(&exception, &mixed, file.as_ref())?;
                error.exception = Some(Box::new(mixed));
            }
        }
        Ok(errors
            .into_iter()
            .zip(conditions)
            .map(|(error, conditions)| crate::unit_diagnostics::Refutation { error, conditions })
            .collect())
    }

    /// Whether no binding of `args` to `params` can ever succeed, by the
    /// rules rakudo's optimizer applies (see the module docs).
    // Cost: O(p + a * t), p = parameters, a = arguments, t = one type match.
    fn refutes(
        &mut self,
        params: &[ParamDef],
        args: &[Value],
        user_types: &HashSet<String>,
        rules: Rules,
    ) -> bool {
        let unjudged = |p: &ParamDef| {
            p.type_capture.is_some()
                || p.target == crate::ast::ParamTarget::TypeCapture
                || p.sub_signature.is_some()
                || p.outer_sub_signature.is_some()
                || p.literal_value.is_some()
                || p.is_invocant
        };
        // A routine written without a signature takes what its body uses
        // (`@_`, `%_`, placeholders), which its parameter list does not show.
        // rakudo's optimizer does not judge a signature with an optional
        // named parameter at all (`sub f($n, :$a) {}; f(1, 2)` is the
        // run-time "Too many positionals passed").
        // A multi candidate's dispatch judges it all the same.
        let optional_named = |p: &ParamDef| rules == Rules::Only && p.named && !p.required;
        if params.is_empty() || params.iter().any(|p| unjudged(p) || optional_named(p)) {
            return false;
        }
        let positional: Vec<&ParamDef> = params
            .iter()
            // `*%h` takes named arguments only (`double_slurpy` is `**@a`).
            .filter(|p| !p.named && !(p.slurpy && p.name.starts_with('%')))
            .collect();
        // `*@a`, `+@a` and `|c` take any number of positionals.
        let takes_many = |p: &ParamDef| p.slurpy || p.onearg;
        let slurpy = positional.iter().any(|p| takes_many(p));
        // rakudo leaves a missing required named argument to the binder when
        // the signature takes any number of positionals (`*@a`, `|c`).
        if !slurpy && params.iter().any(|p| p.named && p.required) {
            return true;
        }
        let fixed: Vec<&ParamDef> = positional
            .iter()
            .copied()
            .filter(|p| !takes_many(p))
            .collect();
        // A type object that is a supertype of its parameter's type (`f(Cool)`
        // for `Int $x`, `f(Mu)`) may still name a value that binds: rakudo then
        // leaves the whole call to the binder (#10944), arity included and
        // whatever the other arguments are.
        let mut mismatched = false;
        for (param, arg) in fixed.iter().zip(args) {
            let Some(ty) = judged_type(param, user_types, rules) else {
                continue;
            };
            if self.type_matches_value(ty, arg) {
                continue;
            }
            if let ValueView::Package(name) = arg.view() {
                let param_type = Value::package(crate::symbol::Symbol::intern(ty));
                if self.type_matches_value(name.as_str(), &param_type) {
                    return false;
                }
            }
            mismatched = true;
        }
        let required = fixed
            .iter()
            .filter(|p| !p.optional_marker && p.default.is_none())
            .count();
        // An `only` sub with a defaulted positional is not judged for too many
        // positionals: rakudo leaves `sub s($a, $b = 1) {}; s(1, 2, 3)` to the
        // binder ("Too many positionals passed"), though it refutes the same
        // call against `($a, $b?)` and a multi candidate with a default.
        let defaulted = rules == Rules::Only && fixed.iter().any(|p| p.default.is_some());
        let too_many = !slurpy && !defaulted && args.len() > fixed.len();
        mismatched || args.len() < required || too_many
    }
}

