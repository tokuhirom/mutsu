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
//!   an interpolated string (a `Str`),
//!   a core type object (`Str`; a supertype of the parameter's type, such
//!   as `Cool` for `Int`, may still bind and is not refuted) or a scalar
//!   variable or parameter declared with a core type (`my Str $s`,
//!   `sub g(Str $s)`, at any depth), which stands for its type object when
//!   its name is declared nowhere else in the unit, or a variable whose sigil
//!   tells its type (`@v` is `Positional`; [`containers`]); none is named,
//!   and none is written as a word quote (`<a>`, which rakudo does not judge);
//! - the refutation is an arity mismatch, a required named parameter with no
//!   named argument, or an argument that fails a parameter's core nominal type
//!   (or the `Positional` / `Associative` / `Callable` of an `@` / `%` / `&`
//!   parameter; a literal parameter's own type). The rules are in [`rules`]. A
//!   routine written without a signature is judged by the placeholders,
//!   `@_` and `%_` its body reads.
//!
//! A call of a core routine (`chars 1, 2`) is judged by the number of
//! positionals its `proto` takes (#23218), when the unit neither declares nor
//! can import a routine of the name.
//!
//! A family with a written `proto` is judged by the proto's signature first
//! ([`proto`], #24135), and a call in an EVAL'd unit by the routine around the
//! unit when the unit declares none ([`outer`]).
//!
//! Every refuted call is reported, as rakudo does: several are one
//! `X::Comp::Group`, each with its own position. The error points at the call (`<HERE>`). Its position is found in the text
//! of the innermost statement that holds the call, by matching the calls to
//! the name in that statement against the name's occurrences there; when the
//! counts differ the position cannot be told, and the call is left to the
//! run-time check as before. Exact or absent.

use std::borrow::Cow;
use std::collections::{HashMap, HashSet};

use crate::ast::{Expr, ParamDef, SrcSpan, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_param, walk_stmt, walk_stmts};
use crate::value::{RuntimeError, Value};

use super::Interpreter;

mod args;
mod callees;
mod conditional;
mod containers;
mod eval_unit;
mod outer;
mod proto;
mod report;
mod rules;

mod subsets;
pub(super) use rules::left_to_the_binder;
pub(crate) use conditional::defer_past_check_phase;
use args::{
    static_arg, static_call_args, static_expr_args, typed_param, typed_var_decl, typed_vars,
};
use callees::{callees, never_a_label, never_binds_array};
use rules::Rules;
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
    package: String,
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
    /// Names written as a plain `&name` reference anywhere.
    code_refs: HashSet<String>,
    /// Whether the unit calls `add_dispatchee`, or a method whose name only
    /// the run tells, or declares a `constant &q`: a `&name` can then add
    /// candidates to a `multi` (`BEGIN &p.add_dispatchee(&other)`,
    /// `constant &q = &p; multi sub q ...`), which is not judged.
    adds_dispatchees: bool,
    /// The sites of the `proto`s a parse-time `BEGIN` added candidates to: the
    /// unit's tree does not show that `BEGIN` any more (#20895).
    extended_protos: HashSet<u64>,
    /// Whether the unit imports names from a module (`use`, `need`,
    /// `import`), whose `multi` candidates it cannot see. `Test` exports only
    /// its own functions, which are never judged.
    imports: bool,
    /// Names declared as a type anywhere in the unit.
    type_decls: HashSet<String>,
    /// The types of the unit, by name, with what each is written to be a kind
    /// of ([`args::written_kinds`]); `None` for one that is augmented or not
    /// judged.
    unit_types: HashMap<&'ast str, Option<Vec<&'ast str>>>,
    /// The roles of the unit with type parameters.
    generic_roles: HashSet<&'ast str>,
    /// The types a package of the unit holds, by their qualified name
    /// (`M::C`), with their own name and declaration. None for repeated paths.
    qualified_types: HashMap<String, Option<(&'ast str, &'ast Stmt)>>,
    /// The packages around the walk, outermost first.
    packages: Vec<&'ast str>,
    /// Whether the unit augments a type.
    augments: bool,
    /// The base type of every `subset` of the unit.
    subsets: HashMap<&'ast str, &'ast str>,
    /// How often each variable name (without its sigil) is declared, at any
    /// depth: a `my`/`our`/`state`, a parameter, a block or loop parameter.
    var_decls: HashMap<String, usize>,
    /// Every typed scalar declaration or parameter, at any depth, as its
    /// name and type (see `typed_vars`).
    typed: Vec<(&'ast str, &'ast str)>,
    /// Every declaration of a name with a sigil other than `$`.
    containers: containers::ContainerDecls,
    /// The roles of the unit.
    roles: HashSet<&'ast str>,
    /// Names of the typed parameters among them.
    typed_params: HashSet<&'ast str>,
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
    /// Every `sub` and `proto` of the unit, at any depth.
    routines: Vec<proto::Routine<'ast>>,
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
        self.note_routine(stmt);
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
                        package: self.packages.join("::"),
                        name: name.as_str(),
                        scope,
                        order: self.order,
                        stmt,
                    });
                }
            }
            Stmt::Use { module, .. } | Stmt::Need { module, .. } | Stmt::Import { module, .. } => {
                self.imports |= module != "Test"
                    && !super::undeclared_routines::module_imports_no_names(module);
            }
            // A `multi` declared on `constant &q = &p` joins the family of `p`.
            Stmt::VarDecl { name, constant: Some(_), .. } if name.starts_with('&') => {
                self.adds_dispatchees = true;
            }
            Stmt::SubsetDecl { name, base, .. } => {
                self.subsets.insert(name.as_str(), base);
            }
            Stmt::ClassDecl { name, .. }
            | Stmt::RoleDecl { name, .. }
            | Stmt::EnumDecl { name, .. }
            | Stmt::Package { name, .. } => {
                self.unit_types
                    .entry(name.as_str())
                    .or_insert_with(|| args::written_kinds(stmt));
                if let Stmt::RoleDecl { type_params, .. } = stmt
                    && !type_params.is_empty()
                {
                    self.generic_roles.insert(name.as_str());
                }
                self.packages.push(name.as_str());
                if self.packages.len() > 1 {
                    self.qualified_types.entry(self.packages.join("::"))
                        .and_modify(|entry| *entry = None)
                        .or_insert(Some((name.as_str(), stmt)));
                }
            }
            Stmt::AugmentClass { name, .. } => {
                self.unit_types.insert(name.as_str(), None);
                self.augments = true;
            }
            Stmt::MethodDecl { name, .. } => {
                *self.methods.entry(name.to_string()).or_insert(0) += 1;
            }
            _ => {}
        }
        if let Stmt::RoleDecl { name, .. } = stmt {
            self.roles.insert(name.as_str());
        }
        self.note_container_decl(stmt);
        if let Some(typed) = typed_var_decl(stmt) {
            self.typed.push(typed);
        }
        walk_stmt(self, stmt);
        if is_type_declaration(stmt) {
            self.packages.pop();
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        self.flat.clear();
        match expr {
            Expr::Feed { sink, .. } => self.feed_sinks.push(sink.as_ref() as *const Expr),
            Expr::DynamicMethodCall { name_expr, .. }
            | Expr::HyperMethodCallDynamic { name_expr, .. } => {
                // `.&foo` calls the routine it names.
                self.adds_dispatchees |= !matches!(name_expr.as_ref(), Expr::CodeVar(_));
            }
            _ => {}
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
        if let Some(typed) = typed_param(param) {
            self.typed.push(typed);
            self.typed_params.insert(typed.0);
        }
        self.note_container_param(param);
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
            NameKind::Method if name == "add_dispatchee" => self.adds_dispatchees = true,
            NameKind::CodeVar => {
                let name = name.trim_start_matches('&');
                // `&^f` / `&:f` declares `&f` in its block.
                if let Some(placeholder) = name.strip_prefix(['^', ':']) {
                    self.code_vars.insert(placeholder.to_string());
                }
                self.code_refs.insert(name.to_string());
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
                    self.note_param_def_of(name);
                    return;
                }
                self.note_container_name(name, kind == NameKind::BlockParam);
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

/// Whether `stmt` declares a class, a role, an enum or a package.
// Cost: O(1).
fn is_type_declaration(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::ClassDecl { .. }
            | Stmt::RoleDecl { .. }
            | Stmt::EnumDecl { .. }
            | Stmt::Package { .. }
    )
}

/// The signature a judged `sub` was declared with.
#[derive(Clone)]
struct Declared<'ast> {
    /// The written parameters, or those a routine's placeholders stand for.
    params: Cow<'ast, [ParamDef]>,
    return_type: Option<&'ast str>,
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
        let refutations = self.static_refutations_in(stmts, source, true)?;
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
        self.static_refutations_in(stmts, source, false)
    }

    /// [`Self::static_refutations`], for a unit that runs inside a program
    /// when `nested`: a call may reach a routine around the unit.
    // Cost: as `check_static_refutations`.
    fn static_refutations_in(
        &mut self,
        stmts: &[Stmt],
        source: &str,
        nested: bool,
    ) -> Result<Vec<crate::unit_diagnostics::Refutation>, RuntimeError> {
        let mut survey = Survey::default();
        survey.visit_stmts(stmts);
        if survey.sites.is_empty() {
            return Ok(Vec::new());
        }
        survey.extended_protos = self
            .dispatch
            .wraps
            .read()
            .site_prototypes
            .iter()
            .filter(|(site, prototype)| **site != 0 && !prototype.dispatchees.is_empty())
            .map(|(site, _)| *site)
            .collect();
        let callees = callees(stmts, &survey);
        let typed_vars = typed_vars(&survey);
        let unit_types = survey.judged_types();
        let mut errors: Vec<RuntimeError> = Vec::new();
        let mut conditions: Vec<Vec<(String, Vec<crate::ast::ParamDef>)>> = Vec::new();
        // What each name reaches outside the unit, resolved once per name.
        let mut outers: Vec<(&str, Option<outer::Outer>)> = Vec::new();
        for (index, site) in survey.sites.iter().enumerate() {
            if survey.code_vars.contains(site.name) {
                continue;
            }
            let Some(args) = site
                .args
                .iter()
                .map(|arg| static_arg(arg, &typed_vars, &survey, !nested))
                .collect::<Option<Vec<Value>>>()
            else {
                continue;
            };
            // A type object the unit redeclares (a class, a sub of the name)
            // is not the core one.
            let Some(lists) = survey.argument_lists(&args) else {
                continue;
            };
            let unit_proto = survey.unit_proto(site);
            let outer = if nested
                && unit_proto.is_none()
                && !survey.imports
                && survey.only_adds_candidates(site.name)
            {
                let known = outers.iter().position(|(name, _)| *name == site.name);
                let at = known.unwrap_or_else(|| {
                    outers.push((site.name, self.outer_callee(site.name)));
                    outers.len() - 1
                });
                outers[at].1.as_ref()
            } else {
                None
            };
            let by_proto: callees::Callee<'_>;
            let inner: callees::Callee<'_>;
            let core: callees::Callee<'_>;
            let (rules, candidates, traited) = match survey.inner_callee(site) {
                _ if let Some(proto) = &unit_proto
                    && lists.iter().all(|args| {
                        self.proto_refutes(&proto.declared.params, args, &unit_types)
                    }) =>
                {
                    by_proto = if proto.only_star {
                        (Rules::Proto, vec![proto.declared.clone()], vec![false])
                    } else {
                        let untraited = vec![false; proto.candidates.len()];
                        (Rules::Multi, proto.candidates.clone(), untraited)
                    };
                    (&by_proto.0, &by_proto.1, &by_proto.2)
                }
                // A proto with a body takes every call its signature does.
                _ if unit_proto.as_ref().is_some_and(|proto| !proto.only_star) => continue,
                _ if let Some(outer) = outer => match outer {
                    // The unit's own candidates join the family, which is
                    // more than either lists.
                    outer::Outer::Judged(outer)
                        if outer.rules != Rules::Multi
                            || !survey.decls.contains_key(site.name) =>
                    {
                        let declared = outer.declared();
                        let untraited = vec![false; declared.len()];
                        by_proto = (outer.rules, declared, untraited);
                        (&by_proto.0, &by_proto.1, &by_proto.2)
                    }
                    _ => continue,
                },
                Some(None) => continue,
                // Candidates around the unit join a nested family.
                Some(Some((Rules::Multi, ..))) if !self.nothing_outside_declares(site.name) => {
                    continue;
                }
                Some(Some(callee)) => {
                    inner = callee;
                    (&inner.0, &inner.1, &inner.2)
                }
                None => match callees.get(site.name) {
                    Some((rules, candidates, traited)) => (rules, candidates, traited),
                    None if self.core_routine_refused(&survey, site) => {
                        core = (Rules::Core, Vec::new(), Vec::new());
                        (&core.0, &core.1, &core.2)
                    }
                    None if self.core_only_refused(&survey, site) => {
                        core = (Rules::CoreOnly, Vec::new(), Vec::new());
                        (&core.0, &core.1, &core.2)
                    }
                    None if self.core_array_routine(&survey, site) => {
                        core = (Rules::CoreArray, Vec::new(), Vec::new());
                        (&core.0, &core.1, &core.2)
                    }
                    None if self.core_loop_control(&survey, site) => {
                        core = (Rules::LoopControl, Vec::new(), Vec::new());
                        (&core.0, &core.1, &core.2)
                    }
                    None => continue,
                },
            };
            let spelled = survey.spell_subsets(*rules, candidates);
            // `Core` and `CoreOnly` have no candidates here: the arity was judged.
            let refuted = match rules {
                Rules::Core | Rules::CoreOnly => true,
                Rules::Proto => candidates
                    .iter()
                    .all(|declared| {
                        lists
                            .iter()
                            .all(|args| self.proto_refutes(&declared.params, args, &unit_types))
                    }),
                Rules::Multi if unit_proto.as_ref().is_some_and(|proto| !proto.only_star) => true,
                Rules::CoreArray => lists
                    .iter()
                    .all(|args| args.first().is_some_and(never_binds_array)),
                Rules::LoopControl => lists
                    .iter()
                    .all(|args| args.first().is_some_and(never_a_label)),
                Rules::Only => spelled
                    .iter()
                    .all(|declared| {
                        lists
                            .iter()
                            .all(|args| self.only_refutes(&declared.params, args, &unit_types))
                    }),
                Rules::Multi => {
                    let params: Vec<_> = spelled.iter().map(|declared| &*declared.params).collect();
                    lists
                        .iter()
                        .all(|args| self.multi_refutes(&params, args, &unit_types))
                }
            };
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
                site.name, *rules, &spelled, &args, source, at,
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
                self.stamp_comp_exception(&exception, &mixed, file.as_ref())?;
                error.exception = Some(Box::new(mixed));
            }
        }
        Ok(errors
            .into_iter()
            .zip(conditions)
            .map(|(error, conditions)| crate::unit_diagnostics::Refutation { error, conditions })
            .collect())
    }
}
