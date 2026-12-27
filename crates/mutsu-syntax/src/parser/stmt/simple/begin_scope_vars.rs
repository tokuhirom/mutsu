//! The variable table a parse-time `BEGIN` nested in a block, a routine or a
//! package body reads (ADR-18342 amendment 1, option A).
//!
//! Each parse scope records the variables its finished statements declare,
//! and the parameters its body binds. A `BEGIN` the loader runs at parse time
//! reaches an enclosing scope's plain `my` variable through a parse-time copy
//! (`UnitAtParse::scope_vars`); what it leaves in the copy is kept here, so a
//! later `BEGIN` starts from it. Its run-time effect is the ran mark's replay:
//! a `BEGIN` of assignments where the `BEGIN` stood, which ADR-0134's lifting
//! makes the variable's static value.
//!
//! A parameter, a variable that is not plain, and anything the table does not
//! know make the `BEGIN` wait for `EVAL`. A table that knows too little only
//! ever does that, never resolves a name to the wrong variable. The same
//! table is kept for the program's parse (amendment 1, question 2), whose
//! nested `BEGIN`s keep their prologue position (ADR-17558 §7.1).

use super::*;
use crate::ast::Literal;

thread_local! {
    /// The parameter names a signature parse just produced, for the body
    /// scope [`super::push_scope`] opens next. Cleared when a statement
    /// finishes, so a signature with no body (`:($x)`) does not reach far.
    static PENDING_PARAMS: std::cell::RefCell<Vec<(String, Option<String>)>> =
        const { std::cell::RefCell::new(Vec::new()) };
}

/// What a scope records for a parse-time `BEGIN` (see the module docs).
#[derive(Clone, Default)]
pub(in crate::parser) struct BeginScopeVars {
    /// The variables the scope's finished statements declare, by the
    /// compiler's name, and how a parse-time `BEGIN` reaches each.
    declared: Vec<(String, DeclReach)>,
    /// The parameters the scope's body binds, by the compiler's name, each
    /// with its declared type.
    params: Vec<(String, Option<String>)>,
    /// What a parse-time `BEGIN` left in a declared variable of this scope.
    values: Vec<(String, Literal)>,
    /// The scope is the body of a package, class or role: its run uses the
    /// static store of its own lexicals, not a fresh frame (ADR-20690).
    pub(super) package_body: bool,
    /// The `sub`s the scope's finished statements declare (not `multi`), by
    /// name, for a `use M &name` that hands one to the module (#20289).
    pub(super) subs: Vec<(String, Stmt)>,
    /// The `token`s, `rule`s and `regex`es the scope's finished statements
    /// declare, by name, with each declaration (`begin_scope_subs`).
    pub(super) tokens: Vec<(String, Stmt)>,
    /// The `multi` candidates and `proto`s of routines the scope's finished
    /// statements declare, by name in source order: the
    /// family a nested `BEGIN` that calls the name installs for its run
    /// (`begin_scope_multis`).
    pub(super) multis: Vec<(String, Stmt)>,
    /// The lexical classes (`my class K`) the scope's finished statements
    /// declare and the parse composed, by name, with the declaration-site
    /// key each registered under (ADR-0047 D1).
    pub(super) types: Vec<(String, String)>,
    /// The values of the `my enum`s the scope's finished statements declare
    /// and the parse made, by name, with their enum's registry key
    /// (`begin_scope_enums`).
    pub(super) enum_values: Vec<(String, String)>,
    /// What a `no strict` (`Some(true)`) or `use strict` (`Some(false)`)
    /// among the scope's finished statements left in effect (`begin_strict`).
    pub(super) strict_off: Option<bool>,
    /// The lexical pragmas among the scope's finished statements that a
    /// `BEGIN` running away from the scope may repeat ahead of its body
    /// (`scope_pragma::repeat_of`), in source order.
    pragmas: Vec<Stmt>,
}

impl BeginScopeVars {
    /// The names of the lexical classes in [`Self::types`], composed or not.
    // Cost: O(1) per name.
    pub(super) fn type_names(&self) -> impl Iterator<Item = &String> {
        self.types.iter().map(|(name, _)| name)
    }
}

/// How a parse-time `BEGIN` reaches a variable a scope declares.
#[derive(Clone)]
enum DeclReach {
    /// A plain `my` variable: it starts from its default.
    Plain,
    /// A `my` variable plain but for its core type (`my Int $x`, `my Str
    /// @a`): it starts from its typed container, as rakudo's `BEGIN` sees it
    /// (ADR-20414). A `:D` one (`my Int:D $x = 3`, the flag) starts from
    /// its nominal type object, and its declaration's run-time initializer
    /// overwrites whatever a `BEGIN` leaves in it.
    Typed(String, bool),
    /// A `my` scalar plain but for an `is default(...)` of a literal (and
    /// a core type): it starts from its static container, which holds the
    /// default (ADR-20414).
    Defaulted(Literal),
    /// A plain `our` variable: its package's stash entry, by the compiler's
    /// name in the package store (`%h` of `GLOBAL`, `@M::a` of `M`), which
    /// the declaration adopts when it runs (ADR-20414 B1).
    Our(String),
    /// A term constant of a literal value (`my constant b = 7`): a `BEGIN`
    /// reads its value, which the declaration fixed at parse time (#20758).
    Constant(Literal),
    /// Anything else: the `BEGIN` waits.
    Blocked,
}

/// How a parse-time `BEGIN` may reach a variable name (see
/// [`scope_vars_snapshot`]).
#[derive(Clone)]
pub enum ScopeVarReach {
    /// A plain `my` variable of an enclosing scope, with what an earlier
    /// parse-time `BEGIN` left in it.
    Plain(Option<Literal>),
    /// A `my` variable plain but for its core type (`my Int $x`, `my Str
    /// @a`), with that type and what an earlier parse-time `BEGIN` left in
    /// it: it starts from its typed container (a Scalar holding the type
    /// object, an `Array[Str]`), which the run builds.
    Typed(String, Option<Literal>),
    /// A parameter of an enclosing routine or block, with its declared
    /// type: at BEGIN time it holds that type object (rakudo: `sub f(Int $p)
    /// { BEGIN say $p.raku }` says `Int`), and what a `BEGIN` writes to it is
    /// not kept (the call binds it).
    Param(Option<String>),
    /// A `my` scalar plain but for an `is default(...)` of a literal (and
    /// a core type), with its static container, which holds the default,
    /// and what an earlier parse-time `BEGIN` left in it.
    Defaulted(Literal, Option<Literal>),
    /// A plain `our` variable of a scope inside the unit's top level, by its
    /// stash entry's name in the package store: the run binds the entry,
    /// and the declaration adopts what it leaves there (ADR-20414 B1).
    Our(String),
    /// A term constant of a literal value a scope inside the unit's top
    /// level declares (`{ my constant b = 7; BEGIN say b }`), with that
    /// value: the run reads it, and leaves nothing for it (#20758).
    Constant(Literal),
    /// A variable that is not plain: the `BEGIN` waits.
    Blocked,
}

/// Note the parameters `params` of a signature just parsed, for the body
/// scope opened next.
// Cost: O(p), p = parameters.
pub(in crate::parser) fn note_signature_params<'a>(
    params: impl Iterator<Item = &'a crate::ast::ParamDef>,
) {
    PENDING_PARAMS.with(|pending| {
        pending.borrow_mut().extend(
            params
                .filter(|pd| !pd.name.is_empty())
                .map(|pd| (pd.name.clone(), pd.type_constraint.clone())),
        );
    });
}

/// Note the variables `stmt`, a declaration the parser just read (`my $x`,
/// `my ($a, @b)`, an `if my $x = ...`), declares in the current scope.
// Cost: O(n), n = size of `stmt` outside its expressions.
pub(in crate::parser) fn note_declaration(stmt: &Stmt) {
    let found = declared_by(stmt);
    SCOPES.with(|scopes| {
        if let Some(scope) = scopes.borrow_mut().last_mut() {
            merge_declared(&mut scope.begin_scope_vars.declared, found);
        }
    });
}

/// The variables `stmt` declares into its own scope, with how a `BEGIN`
/// reaches each. Collected outside the scope stack's borrow: a typed one
/// resolves its type against the open scopes.
// Cost: O(n), n = size of `stmt` outside its expressions.
fn declared_by(stmt: &Stmt) -> Vec<(String, DeclReach)> {
    let mut found = Vec::new();
    crate::ast_visit::Visit::visit_stmt(&mut Declared(&mut found), stmt);
    found
}

/// The stash entry's name in the package store of the plain `our` variable
/// `stmt` declares (`our %h`, `our @a` in `module M`): plain but for its
/// scope ([`super::begin_at_parse::plain_var_decl_name`]), qualified by the
/// package the parser stands in unless that is `GLOBAL`. `None` for any other
/// declaration.
// Cost: O(n), n = length of the name, besides the copy of the declaration.
fn our_stash_key(stmt: &Stmt) -> Option<String> {
    let Stmt::VarDecl {
        name, is_our: true, ..
    } = stmt
    else {
        return None;
    };
    let mut mine = stmt.clone();
    if let Stmt::VarDecl { is_our, .. } = &mut mine {
        *is_our = false;
    }
    super::begin_at_parse::plain_var_decl_name(&mine)?;
    let Some(package) = super::statement_package().filter(|p| p != "GLOBAL") else {
        return Some(name.clone());
    };
    let (sigil, bare) = match name.as_bytes().first() {
        Some(b'@' | b'%') => name.split_at(1),
        _ => ("", name.as_str()),
    };
    Some(format!("{sigil}{package}::{bare}"))
}

/// Add `found` to a scope's `declared`; a redeclaration is a new variable.
/// `$c` and the constant `c` have one entry, which is the variable's: a
/// `BEGIN` stores into it, and finds the constant without one.
// Cost: O(d * f), d = variables declared so far, f = those in `found`.
fn merge_declared(declared: &mut Vec<(String, DeclReach)>, found: Vec<(String, DeclReach)>) {
    for (name, reach) in found {
        let beside_variable = matches!(reach, DeclReach::Constant(_))
            && declared
                .iter()
                .any(|(known, held)| *known == name && !matches!(held, DeclReach::Constant(_)));
        if beside_variable {
            continue;
        }
        declared.retain(|(known, _)| *known != name);
        declared.push((name, reach));
    }
}

/// The pending signature parameters, for a scope being opened.
// Cost: O(p), p = pending parameters.
pub(in crate::parser) fn take_pending_params_for_scope() -> BeginScopeVars {
    BeginScopeVars {
        params: PENDING_PARAMS.with(|pending| pending.borrow().clone()),
        ..BeginScopeVars::default()
    }
}

/// Collects the variables a statement declares into its own scope: a
/// `VarDecl`, and those of a destructuring declaration's scopeless wrapper.
/// The bodies of other statements (`if`, `for`, a block) and expressions (a
/// closure in an initializer) have scopes of their own and are not entered.
struct Declared<'a>(&'a mut Vec<(String, DeclReach)>);

impl<'ast> crate::ast_visit::Visit<'ast> for Declared<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::VarDecl { name, .. } => {
                let reach = if let Some(value) = literal_term_constant(stmt) {
                    DeclReach::Constant(value.clone())
                } else if super::begin_at_parse::plain_var_decl_name(stmt).is_some() {
                    DeclReach::Plain
                } else if let Some((_, ty)) = super::begin_at_parse::typed_var_decl(stmt) {
                    let definite = matches!(
                        stmt,
                        Stmt::VarDecl { type_constraint: Some(declared), .. } if declared.ends_with(":D")
                    );
                    DeclReach::Typed(ty, definite)
                } else if let Some((name, ty, default)) =
                    super::begin_at_parse::defaulted_scalar_decl(stmt)
                {
                    super::begin_at_parse::defaulted_scalar_cell(&name, ty.as_deref(), &default)
                        .map_or(DeclReach::Blocked, DeclReach::Defaulted)
                } else if let Some(key) = our_stash_key(stmt) {
                    DeclReach::Our(key)
                } else {
                    DeclReach::Blocked
                };
                self.0.retain(|(known, _)| known != name);
                self.0.push((name.clone(), reach));
            }
            _ if stmt.scopeless_body().is_some() => crate::ast_visit::walk_stmt(self, stmt),
            _ => {}
        }
    }

    fn visit_expr(&mut self, _expr: &'ast crate::ast::Expr) {}
}

/// The value of the term constant `stmt` declares, when it is a literal and
/// the declaration carries nothing that runs (`my constant b = 7`).
// Cost: O(1).
fn literal_term_constant(stmt: &Stmt) -> Option<Literal> {
    match stmt {
        Stmt::VarDecl {
            constant: Some(crate::ast::ConstantSigil::Term | crate::ast::ConstantSigil::Code),
            expr,
            type_constraint: None,
            is_export: false,
            custom_traits,
            where_constraint: None,
            ..
        } if custom_traits.is_empty() => expr.constant_literal(),
        _ => None,
    }
}

/// Note the variables `stmt`, a finished statement of the current scope,
/// declares, and drop the pending signature parameters.
// Cost: O(n), n = size of `stmt` outside its expressions.
pub(in crate::parser) fn note_scope_statement(stmt: &Stmt) {
    PENDING_PARAMS.with(|pending| pending.borrow_mut().clear());
    super::begin_strict::note_strict_pragma(stmt);
    let found = declared_by(stmt);
    let inner = SCOPES.with(|scopes| {
        let mut scopes = scopes.borrow_mut();
        let inner = scopes.len() > 1;
        if let Some(scope) = scopes.last_mut() {
            merge_declared(&mut scope.begin_scope_vars.declared, found);
            if inner
                && let Stmt::SubDecl {
                    name, multi: false, ..
                } = stmt
            {
                scope
                    .begin_scope_vars
                    .subs
                    .push((name.resolve().to_string(), stmt.clone()));
            }
            if inner {
                super::begin_scope_subs::note_scope_token(&mut scope.begin_scope_vars, stmt);
            }
            if let Some(name) = super::begin_scope_multis::family_member_name(stmt) {
                scope.begin_scope_vars.multis.push((name, stmt.clone()));
            }
        }
        inner
    });
    // An effect the prologue runs, in a scope inside the unit's top level,
    // holds back a later `BEGIN` of the same top-level statement (a `will
    // begin` ahead of a nested `BEGIN`), not only those after the statement
    // (ADR-20166). A statement-form `BEGIN` is not counted: one that ran
    // left its replay here, and one the parser kept noted itself.
    // A lexical pragma a `BEGIN` repeats ahead of its body, at parse time as
    // in the prologue, is not run by the prologue where it stands: it is no
    // effect a later `BEGIN` waits for (#20166).
    if inner && crate::parser::scope_pragma::repeat_of(stmt).is_some() {
        SCOPES.with(|scopes| {
            if let Some(scope) = scopes.borrow_mut().last_mut() {
                scope.begin_scope_vars.pragmas.push(stmt.clone());
            }
        });
        return;
    }
    if inner && super::prologue_effects::has_prologue_effect(stmt, true) {
        super::begin_trace::trace_nested_effect(stmt);
        super::note_unit_prologue_effect();
    }
}

/// How each variable the enclosing scopes declare or bind is reached at the
/// parse position: the innermost declaration of a name wins. A plain one at
/// the unit's top level starts from what `unit_vars` (the unit-level
/// parse-time copies) holds.
// Cost: O(v), v = variables and parameters of the enclosing scopes.
pub(in crate::parser) fn scope_vars_snapshot(
    unit_vars: &[(String, Option<Literal>)],
) -> Vec<(String, ScopeVarReach)> {
    SCOPES.with(|scopes| {
        let scopes = scopes.borrow();
        let mut seen = rustc_hash::FxHashSet::default();
        let mut out = Vec::new();
        for (depth, scope) in scopes.iter().enumerate().rev() {
            let vars = &scope.begin_scope_vars;
            for (name, type_constraint) in &vars.params {
                if seen.insert(name.clone()) {
                    out.push((name.clone(), ScopeVarReach::Param(type_constraint.clone())));
                }
            }
            for (name, decl) in vars.declared.iter().rev() {
                if !seen.insert(name.clone()) {
                    continue;
                }
                let reach = if matches!(decl, DeclReach::Blocked) {
                    ScopeVarReach::Blocked
                } else if let DeclReach::Our(key) = decl {
                    // The unit's own top-level `our` is a unit-pad variable
                    // (`UNIT_OUR_VARS`), not a scope's.
                    if depth == 0 {
                        ScopeVarReach::Blocked
                    } else {
                        ScopeVarReach::Our(key.clone())
                    }
                } else if depth == 0 {
                    let left = unit_vars
                        .iter()
                        .find(|(var, _)| var == name)
                        .and_then(|(_, value)| value.clone());
                    ScopeVarReach::Plain(left)
                } else {
                    let left = vars
                        .values
                        .iter()
                        .find(|(var, _)| var == name)
                        .map(|(_, value)| value.clone());
                    match decl {
                        DeclReach::Constant(value) => ScopeVarReach::Constant(value.clone()),
                        DeclReach::Typed(ty, _) => ScopeVarReach::Typed(ty.clone(), left),
                        DeclReach::Defaulted(cell) => ScopeVarReach::Defaulted(cell.clone(), left),
                        _ => ScopeVarReach::Plain(left),
                    }
                };
                out.push((name.clone(), reach));
            }
        }
        out
    })
}

/// Whether `name`'s innermost declaration in a scope inside the unit's top
/// level is a `:D` scalar (`my Int:D $x = 3`): its declaration's run-time
/// initializer overwrites what a parse-time `BEGIN` leaves in it, so the
/// replay where the `BEGIN` stood binds nothing to it (ADR-20414).
// Cost: O(v), v = variables of the enclosing scopes.
pub(in crate::parser) fn definite_scope_var(name: &str) -> bool {
    SCOPES.with(|scopes| {
        let scopes = scopes.borrow();
        scopes
            .iter()
            .skip(1)
            .rev()
            .find_map(|scope| {
                scope
                    .begin_scope_vars
                    .declared
                    .iter()
                    .rev()
                    .find(|(var, _)| var == name)
                    .map(|(_, reach)| matches!(reach, DeclReach::Typed(_, true)))
            })
            .unwrap_or(false)
    })
}

/// Whether `name`'s innermost declaration in a scope inside the unit's top
/// level is a lexical of a package, class or role body. That body runs once,
/// in the static store of its lexicals, so a parse-time `BEGIN` reaches the
/// variable through a copy, not through a static container the body would
/// then share (ADR-20690).
// Cost: O(v), v = variables of the enclosing scopes.
pub fn package_body_scope_var(name: &str) -> bool {
    SCOPES.with(|scopes| {
        let scopes = scopes.borrow();
        scopes
            .iter()
            .skip(1)
            .rev()
            .find(|scope| {
                scope
                    .begin_scope_vars
                    .declared
                    .iter()
                    .any(|(var, _)| var == name)
            })
            .is_some_and(|scope| scope.begin_scope_vars.package_body)
    })
}

/// Whether `name`'s innermost binding in a scope inside the unit's top level
/// is a `my` variable whose parse-time copy is its static container: a plain
/// one, one plain but for its core type (not `:D`) or a defaulted scalar. A
/// value-form `BEGIN { $x }` hands that container out, as rakudo hands out
/// the static lexpad entry (ADR-20414). A parameter, an `our` variable, a
/// `:D` scalar (whose initializer overwrites its static state) and a
/// variable the table does not model are not.
// Cost: O(v), v = variables and parameters of the enclosing scopes.
pub(in crate::parser) fn scope_static_container_var(name: &str) -> bool {
    SCOPES.with(|scopes| {
        let scopes = scopes.borrow();
        for scope in scopes.iter().skip(1).rev() {
            let vars = &scope.begin_scope_vars;
            if let Some((_, reach)) = vars.declared.iter().rev().find(|(var, _)| var == name) {
                return matches!(
                    reach,
                    DeclReach::Plain | DeclReach::Typed(_, false) | DeclReach::Defaulted(_)
                );
            }
            if vars.params.iter().any(|(var, _)| var == name) {
                return false;
            }
        }
        false
    })
}

/// The names the scopes inside the unit's top level declare or bind (their
/// variables and parameters): a nested `BEGIN` of the program that names one
/// means that scope's variable, not the unit's (ADR-20166).
// Cost: O(v), v = variables and parameters of the enclosing scopes.
pub(in crate::parser) fn inner_scope_names() -> Vec<String> {
    SCOPES.with(|scopes| {
        let scopes = scopes.borrow();
        let mut out = Vec::new();
        for scope in scopes.iter().skip(1) {
            let vars = &scope.begin_scope_vars;
            out.extend(vars.params.iter().map(|(name, _)| name.clone()));
            out.extend(vars.declared.iter().map(|(name, _)| name.clone()));
        }
        out
    })
}

/// The repeatable lexical pragmas of the scopes inside the unit's top level
/// open at the parse position, outermost scope first and each in source
/// order: what a nested `BEGIN` repeats ahead of its body (#20166).
// Cost: O(p), p = pragmas of the open scopes.
pub(in crate::parser) fn inner_scope_pragmas() -> Vec<Stmt> {
    SCOPES.with(|scopes| {
        scopes
            .borrow()
            .iter()
            .skip(1)
            .flat_map(|scope| scope.begin_scope_vars.pragmas.iter().cloned())
            .collect()
    })
}

/// The `&`-sigiled variables and parameters of every open scope (`sub
/// mk(&f)`, `my &g = ...`), as the compiler names them. A type the parse
/// composes inside one of those scopes is compiled apart from it, and its
/// methods must still read such a name (a bare `f(...)` or `&f`) as the
/// enclosing scope's variable, the way a nested routine compiled in place
/// does (`outer_code_var_names`).
// Cost: O(v), v = variables and parameters of the open scopes.
pub(in crate::parser) fn scope_code_var_names() -> Vec<String> {
    SCOPES.with(|scopes| {
        let scopes = scopes.borrow();
        let mut out = Vec::new();
        for scope in scopes.iter() {
            let vars = &scope.begin_scope_vars;
            let names = vars
                .params
                .iter()
                .map(|(name, _)| name)
                .chain(vars.declared.iter().map(|(name, _)| name));
            out.extend(names.filter(|name| name.starts_with('&')).cloned());
        }
        out
    })
}

/// Record what a nested parse-time `BEGIN` left in the variables of the
/// enclosing scopes, in the scope that declares each (the innermost one).
/// Whether a name is the unit's top-level variable is returned, for the
/// unit-level copies to take the value too.
// Cost: O(l * v), l = values left, v = declarations of the enclosing scopes.
pub(in crate::parser) fn note_scope_left_values(
    left: &[(String, Literal)],
) -> Vec<(String, Literal)> {
    let mut top_level = Vec::new();
    SCOPES.with(|scopes| {
        let mut scopes = scopes.borrow_mut();
        for (name, value) in left {
            let Some(depth) = scopes.iter().rposition(|scope| {
                scope
                    .begin_scope_vars
                    .declared
                    .iter()
                    .any(|(var, _)| var == name)
            }) else {
                continue;
            };
            if depth == 0 {
                top_level.push((name.clone(), value.clone()));
                continue;
            }
            let values = &mut scopes[depth].begin_scope_vars.values;
            values.retain(|(var, _)| var != name);
            values.push((name.clone(), value.clone()));
        }
    });
    top_level
}

/// The declaration of `name`, a `sub` a scope inside the unit's top level
/// declared before the parse position, the innermost one; `None` when a
/// nearer scope declares no such `sub` (one of the unit's top level is
/// [`super::install_unit_sub_for`]'s).
// Cost: O(s), s = the `sub`s of the enclosing scopes.
fn scope_sub_decl(name: &str) -> Option<Stmt> {
    SCOPES.with(|scopes| {
        scopes.borrow().iter().skip(1).rev().find_map(|scope| {
            scope
                .begin_scope_vars
                .subs
                .iter()
                .rev()
                .find(|(known, _)| known == name)
                .map(|(_, decl)| decl.clone())
        })
    })
}

/// The value of `&name` handed to a parse-time `use`: a `sub` a block
/// declares, made on its own (#20289), or the unit's own, installed now
/// (ADR-19959 slice 1).
// Cost: the routine's analysis and compile.
pub(in crate::parser) fn code_arg_value(name: &str) -> Option<Literal> {
    match scope_sub_decl(name) {
        Some(decl) => crate::compile_time_loader::scope_sub_value(&decl),
        None => {
            super::install_unit_sub_for(name);
            crate::compile_time_loader::parse_time_routine(name)
        }
    }
}

/// Note `name`, a lexical class the current scope's statement just declared,
/// which the parse composed under the declaration-site key `site_key`
/// (ADR-0047 D1): a parse-time `BEGIN` of this scope reaches it. An empty
/// `site_key` notes one the parse did not compose, which hides an outer
/// composed class of its name.
// Cost: O(1) amortized.
pub(in crate::parser) fn note_composed_lexical_type(name: &str, site_key: String) {
    SCOPES.with(|scopes| {
        if let Some(scope) = scopes.borrow_mut().last_mut() {
            let types = &mut scope.begin_scope_vars.types;
            types.retain(|(known, _)| known != name);
            types.push((name.to_string(), site_key));
        }
    });
}

/// Whether a scope inside the unit's top level binds `name` (a lexical
/// type, routine or term): a type name there does not mean the unit's
/// package of that name.
// Cost: O(n), n = names the open nested scopes bind.
pub(in crate::parser) fn scope_binds_name(name: &str) -> bool {
    SCOPES.with(|scopes| {
        scopes.borrow().iter().skip(1).any(|scope| {
            scope
                .begin_scope_vars
                .types
                .iter()
                .any(|(known, _)| known == name)
                || scope.bound_names().any(|known| known == name)
        })
    })
}

/// Whether the unit's top level noted `name` as a lexical type the parse did
/// not compose (an empty key of [`note_composed_lexical_type`]).
// Cost: O(n), n = lexical types of the unit's top level.
pub(in crate::parser) fn unit_type_uncomposed(name: &str) -> bool {
    SCOPES.with(|scopes| {
        scopes.borrow().first().is_some_and(|scope| {
            scope
                .begin_scope_vars
                .types
                .iter()
                .any(|(known, key)| known == name && key.is_empty())
        })
    })
}

/// The parse-composed lexical classes the open scopes make visible at the
/// parse position, by name, with their declaration-site keys. The innermost
/// scope that binds a name decides: a nearer type of that name the parse
/// did not compose hides an outer composed one.
// Cost: O(n), n = names the open scopes bind.
pub(in crate::parser) fn scope_lexical_types() -> Vec<(String, String)> {
    SCOPES.with(|scopes| {
        let scopes = scopes.borrow();
        let mut seen = rustc_hash::FxHashSet::default();
        let mut out = Vec::new();
        for scope in scopes.iter().rev() {
            for (name, key) in scope.begin_scope_vars.types.iter().rev() {
                // An empty key is a lexical class the parse did not compose.
                if seen.insert(name.clone()) && !key.is_empty() {
                    out.push((name.clone(), key.clone()));
                }
            }
            for name in scope.bound_names() {
                seen.insert(name.clone());
            }
        }
        out
    })
}

/// The variables and parameters each open scope binds, by the compiler's
/// name, outermost first.
// Cost: O(v), v = variables and parameters of the open scopes.
pub(super) fn bound_vars(scopes: &[LexicalScope]) -> Vec<Vec<&String>> {
    scopes
        .iter()
        .map(|scope| {
            let vars = &scope.begin_scope_vars;
            vars.params
                .iter()
                .map(|(name, _)| name)
                .chain(vars.declared.iter().map(|(name, _)| name))
                .collect()
        })
        .collect()
}
