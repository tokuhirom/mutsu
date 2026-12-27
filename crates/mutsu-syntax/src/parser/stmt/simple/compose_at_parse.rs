//! Which package declarations of the program compose when the parser closes
//! them (ADR-19959 §2.1, slice 2; #20243).
//!
//! The unit adopts a package the parse composed (ADR-19959 §2.2): its
//! registration does not run again, its methods take the bodies the unit
//! compiled in place and close over the unit's frame. Nothing else of the
//! declaration runs with the unit but the initializers of its body's `my`
//! variables, whose static halves the compose declared. So a declaration
//! composes at parse time only when its body is purely declarative:
//! attributes, methods, line markers and plain `my` variables, with nothing
//! evaluated at the declaration that could read the unit's lexicals. The
//! compose itself still declines what it cannot resolve at parse time (an
//! unknown parent or role), and such a declaration keeps the unit's run-time
//! registration.

use crate::ast::parsed::ParsedStmt;
use crate::ast::routine_trait::{ParentKind, RoutineTrait};
use crate::ast::{Expr, PackageKind, ParamDef, Stmt};

thread_local! {
    /// The `our` packages the unit has declared so far, by full name (see
    /// [`first_package_declaration`]).
    pub(super) static UNIT_PACKAGE_DECLS: std::cell::RefCell<rustc_hash::FxHashSet<String>> =
        std::cell::RefCell::new(rustc_hash::FxHashSet::default());
    /// The roles the unit's parse composed, by full name, each with the
    /// statements of its body (and of the roles it does) that run when a
    /// class composes it: a class that `does` one composes at parse time
    /// too (#20911). A parametric role keeps its parameters beside them,
    /// which a class binds to its arguments ahead of the body.
    pub(super) static UNIT_COMPOSED_ROLES: std::cell::RefCell<rustc_hash::FxHashMap<String, ComposedFamily>> =
        std::cell::RefCell::new(rustc_hash::FxHashMap::default());
    /// What the parse made of each package declaration, by its `decl_id` (see
    /// [`compose_outcome`]).
    pub(super) static UNIT_COMPOSE_OUTCOMES: std::cell::RefCell<rustc_hash::FxHashMap<u64, ComposeOutcome>> =
        std::cell::RefCell::new(rustc_hash::FxHashMap::default());
    /// Set while [`role_bodies_at_parse`] asks whether a declaration
    /// composes once the bodies of the roles it does run with it.
    static RUNNING_ROLE_BODIES: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// A role candidate the parse composed: its parameters (empty for one that
/// takes none) and the statements that run when a class composes it (see
/// [`UNIT_COMPOSED_ROLES`]).
type ComposedRole = (Vec<ParamDef>, Vec<Stmt>);

/// The candidates of a role name the parse composed, in declaration order:
/// one, or several parametric ones (`role R[$x]` beside `role R[$x, $y]`).
type ComposedFamily = Vec<ComposedRole>;

/// What closing a package declaration did at parse time.
#[derive(Clone)]
pub(in crate::parser) struct ComposeOutcome {
    /// Whether the parse composed the package.
    pub(in crate::parser) composed: bool,
    /// Whether it is purely declarative.
    pub(in crate::parser) declarative: bool,
    /// The replay of the role bodies its compose ran.
    pub(in crate::parser) replay: Vec<Stmt>,
}

/// The identity of a package declaration, `None` for one the parser did not
/// write.
// Cost: O(1).
fn declaration_id(decl: &Stmt) -> Option<u64> {
    match decl {
        Stmt::ClassDecl { decl_id, .. }
        | Stmt::RoleDecl { decl_id, .. }
        | Stmt::Package { decl_id, .. } => Some(*decl_id).filter(|id| *id != 0),
        _ => None,
    }
}

/// What the parse already made of the declaration `decl`: a memoized
/// statement a second parse of its block replays keeps its `decl_id`.
// Cost: O(r), r = the statements of the replay.
pub(in crate::parser) fn compose_outcome(decl: &Stmt) -> Option<ComposeOutcome> {
    let id = declaration_id(decl)?;
    UNIT_COMPOSE_OUTCOMES.with(|outcomes| outcomes.borrow().get(&id).cloned())
}

/// Note what the parse made of the declaration `decl`.
// Cost: O(r), r = the statements of the replay.
pub(in crate::parser) fn note_compose_outcome(
    decl: &Stmt,
    composed: bool,
    declarative: bool,
    replay: &[Stmt],
) {
    if let Some(id) = declaration_id(decl) {
        let outcome = ComposeOutcome {
            composed,
            declarative,
            replay: replay.to_vec(),
        };
        UNIT_COMPOSE_OUTCOMES.with(|outcomes| outcomes.borrow_mut().insert(id, outcome));
    }
}

/// Whether `decl` is a parametric role (`role R[$x]`).
// Cost: O(1).
fn is_parametric_role(decl: &Stmt) -> bool {
    matches!(decl, Stmt::RoleDecl { type_params, type_param_defs, .. }
        if !(type_params.is_empty() && type_param_defs.is_empty()))
}

/// The suffix of a role's name in [`UNIT_PACKAGE_DECLS`] once the unit
/// declared a candidate of it, and once it declared another.
const ROLE_CANDIDATE: &str = "\u{0}candidate";
const ROLE_CANDIDATES: &str = "\u{0}candidates";
/// The suffix once the unit declared a bare (non-parametric) candidate.
const ROLE_PLAIN: &str = "\u{0}plain";
/// The suffix once the unit declared a class stub that does a role or names
/// a parent (`class C is P does R { ... }`): its real declaration registers
/// where it runs, after the stub has handed it those roles and parents
/// (#21790, #21975).
const STUB_DOES: &str = "\u{0}stub-does";

/// Note that the parse composed `decl`, a declaration named `full`, when it
/// is a role (see [`UNIT_COMPOSED_ROLES`]).
// Cost: O(b), b = the statements of the role's body and of the roles it does.
pub(in crate::parser) fn note_composed_role(decl: &Stmt, full: &str) {
    if let Stmt::RoleDecl {
        body,
        type_param_defs,
        ..
    } = decl
    {
        let mut runs: Vec<Stmt> = body
            .iter()
            .filter(|stmt| runs_at_composition(stmt))
            .cloned()
            .collect();
        runs.extend(does_entries(body).iter().flat_map(|(name, args)| {
            composed_role_runs(name, args.as_deref()).unwrap_or_default()
        }));
        let candidate = (type_param_defs.clone(), runs);
        // A later parametric candidate joins the family the parse composed
        // (see [`first_package_declaration`]).
        UNIT_COMPOSED_ROLES.with(|roles| {
            let mut roles = roles.borrow_mut();
            match roles.get_mut(full) {
                Some(family) if is_parametric_role(decl) => family.push(candidate),
                _ => {
                    roles.insert(full.to_string(), vec![candidate]);
                }
            }
        });
    }
}

/// Forget the role `name` the parse composed: a lexical role of the same
/// name declared since hides it.
// Cost: O(|name|).
pub(in crate::parser) fn forget_composed_role(name: &str) {
    UNIT_COMPOSED_ROLES.with(|roles| roles.borrow_mut().remove(name));
}

/// The statements that run when a class composes `name`, a role the class
/// `does`, when it is a role the parse composed, by the name the class's
/// scope resolves it to. A name a scope around the class binds (a `my role
/// R`) is that scope's, not the unit's.
// Cost: O(|name| + n + b), n = names the open nested scopes bind, b = the
// statements returned.
/// For a family of several candidates, the statements of all of them: a
/// caller asks only whether any runs something.
fn composed_role_body(name: &str) -> Option<Vec<Stmt>> {
    composed_role(name).map(|family| family.into_iter().flat_map(|(_, runs)| runs).collect())
}

/// The candidates of `name`, a role the parse composed, as
/// [`composed_role_body`] resolves the name.
// Cost: as [`composed_role_body`].
fn composed_role(name: &str) -> Option<ComposedFamily> {
    if super::begin_scope_vars::scope_binds_name(name) {
        return None;
    }
    let composed = |full: &str| {
        UNIT_COMPOSED_ROLES
            .with(|roles| roles.borrow().get(full).cloned())
            .filter(|_| crate::compile_time_loader::composed_package(full))
    };
    composed(name).or_else(|| {
        crate::parser::statement_package_name()
            .and_then(|package| composed(&format!("{package}::{name}")))
    })
}

/// Whether `name`, a role a class header `does`, is a role the parse
/// composed whose body runs nothing, or (while [`role_bodies_at_parse`]
/// asks) one whose body runs what it may run with the class's compose.
// Cost: see [`composed_role_body`].
fn does_composed_role(name: &str) -> bool {
    composed_role_body(name)
        .is_some_and(|runs| runs.is_empty() || RUNNING_ROLE_BODIES.with(std::cell::Cell::get))
}

/// Whether `does NAME` or `does NAME[ARGS]` (`args`) composes a role the
/// parse composed (see [`does_composed_role`]). A parameterized one's
/// arguments must reach nothing of the unit, so the parse-time compose
/// evaluates them as the unit's would; `name` may carry them as written
/// (`R[1]`). A `trait_mod:<does>` of the program's own may take the role
/// instead: the unit's registration, where it is in place, decides that.
// Cost: O(|name| + a) besides [`does_composed_role`], a = size of `args`.
fn does_composed_role_with(name: &str, args: Option<&[Expr]>) -> bool {
    if super::has_trait_handler(crate::ast::var_does::HANDLER) {
        return false;
    }
    match args {
        None => does_composed_role(name),
        Some(args) => args.iter().all(is_closed) && does_composed_role(role_base_name(name)),
    }
}

/// `name`, a role as a `does` writes it, without its bracketed arguments
/// (`R[1]` -> `R`).
// Cost: O(|name|).
fn role_base_name(name: &str) -> &str {
    name.split_once('[').map_or(name, |(base, _)| base)
}

/// The roles a package body `does`, by name as written: its header's
/// `does` traits and its `also does` (or lowered) declarations.
// Cost: O(b), b = the statements of `body`.
fn does_names(body: &[Stmt]) -> Vec<String> {
    does_entries(body)
        .into_iter()
        .map(|(name, _)| name)
        .collect()
}

/// [`does_names`], each with the arguments of a parameterized `does
/// NAME[ARGS]`.
// Cost: O(b + a), a = the size of the arguments.
fn does_entries(body: &[Stmt]) -> Vec<(String, Option<Vec<Expr>>)> {
    let mut entries = Vec::new();
    for stmt in body {
        match stmt {
            Stmt::Ast(node) => {
                if let ParsedStmt::RoutineTraits(traits) = node.as_ref() {
                    entries.extend(traits.iter().filter_map(|t| match t {
                        RoutineTrait::Parent {
                            kind: ParentKind::Does,
                            name,
                            args,
                        } => Some((role_base_name(name).to_string(), args.clone())),
                        _ => None,
                    }));
                }
            }
            Stmt::DoesDecl { name, args, .. } => {
                entries.push((role_base_name(&name.resolve()).to_string(), args.clone()));
            }
            _ => {}
        }
    }
    entries
}

/// The statements that run when a class composes `name`, a role the parse
/// composed, with `args` (`does R[ARGS]`). A parametric role's body runs
/// in a block that first binds its parameters to the arguments, as the
/// run-time concretization does (#20911 slice 2). `None` when the role is
/// not one the parse composed, or when its parameters take its arguments
/// in a way this binding does not cover (a named, slurpy, defaulted,
/// constrained or non-scalar parameter, or a count that differs).
// Cost: O(b + p), b = the statements returned, p = the parameters.
fn composed_role_runs(name: &str, args: Option<&[Expr]>) -> Option<Vec<Stmt>> {
    let family = composed_role(name)?;
    let (params, runs) = if let [only] = family.as_slice() {
        only.clone()
    } else {
        // A family: the one candidate whose parameters take the arguments.
        // Every candidate must be plain positional scalars, so the count
        // alone selects, as the run-time dispatch would (#20911 slice 3).
        let args = args?;
        if !family
            .iter()
            .all(|(params, _)| params.iter().all(binds_as_scalar))
        {
            return None;
        }
        let mut matching = family
            .into_iter()
            .filter(|(params, _)| params.len() == args.len());
        let chosen = matching.next()?;
        if matching.next().is_some() {
            return None;
        }
        chosen
    };
    if params.is_empty() || runs.is_empty() {
        return Some(runs);
    }
    let args = args?;
    if args.len() != params.len() {
        return None;
    }
    let mut block = Vec::with_capacity(params.len() + runs.len());
    for (param, arg) in params.iter().zip(args) {
        if !binds_as_scalar(param) {
            return None;
        }
        block.push(Stmt::VarDecl {
            name: param.name.clone(),
            anonymous: false,
            expr: arg.clone(),
            type_constraint: param.type_constraint.clone(),
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: Vec::new(),
            custom_traits: Vec::new(),
            has_initializer: true,
            constant: None,
            bind: None,
            marks: Default::default(),
            where_constraint: None,
        });
    }
    block.extend(runs);
    Some(vec![Stmt::Block(block)])
}

/// Whether `param`, a role's type parameter, is a plain positional scalar
/// (`$x`, `Int $x`) that a `my` declaration holding its argument stands for.
// Cost: O(1).
fn binds_as_scalar(param: &ParamDef) -> bool {
    matches!(param.target, crate::ast::ParamTarget::Variable)
        && !param.name.starts_with(['@', '%', '&', '$'])
        && !param.named
        && !param.slurpy
        && !param.double_slurpy
        && !param.onearg
        && !param.sigilless
        && param.default.is_none()
        && param.where_constraint.is_none()
        && param.type_capture.is_none()
        && param.sub_signature.is_none()
        && param.literal_value.is_none()
        && param.traits.is_empty()
}

/// Whether `stmt`, a statement of a role body, runs when a class composes
/// the role rather than when the role is declared: an expression or an
/// assignment, or a plain `my` variable (`role R { @log.push(1) }`), bound
/// or not (`my $w := $z`). The
/// declaration registers the role without running it, so the parse
/// composes such a role; the class that composes it runs it (#20911).
// Cost: O(1).
fn runs_at_composition(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::Expr(_) | Stmt::Assign { .. } => true,
        Stmt::VarDecl { .. } => is_plain_running_my(stmt),
        // A binding declaration (`my $w := $z`), under the same rule.
        Stmt::Ast(node) => match node.as_ref() {
            ParsedStmt::BindDecl(decl) => is_plain_running_my(decl),
            _ => false,
        },
        _ => false,
    }
}

/// Whether `stmt` is a plain `my` variable declaration that runs something
/// (an initializer or a binding): no `our`, `state`, dynamic, exported,
/// constant or trait-carrying one.
// Cost: O(1).
fn is_plain_running_my(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::VarDecl {
            is_our: false,
            is_state: false,
            is_dynamic: false,
            is_export: false,
            constant: None,
            custom_traits,
            ..
        } => custom_traits.is_empty() && !is_declarative(stmt),
        _ => false,
    }
}

/// The statements that run when the parse composes `decl`, a package
/// declaration of the program it just closed, when it composes only once the
/// bodies of the roles it does run with its compose: those bodies, in the
/// order rakudo runs them (#20911). `None` when it does not compose so, or
/// when no role it does has a body that runs (see [`composes_at_parse`]).
// Cost: O(b), b = the size of the declaration's body and the role bodies.
pub(in crate::parser) fn role_bodies_at_parse(decl: &Stmt) -> Option<Vec<Stmt>> {
    let Stmt::ClassDecl { body, .. } = decl else {
        return None;
    };
    let mut runs = Vec::new();
    for (name, args) in does_entries(body) {
        runs.extend(composed_role_runs(&name, args.as_deref())?);
    }
    if runs.is_empty() {
        return None;
    }
    RUNNING_ROLE_BODIES.with(|flag| flag.set(true));
    let composes = composes_at_parse(decl);
    RUNNING_ROLE_BODIES.with(|flag| flag.set(false));
    composes.then_some(runs)
}

/// Whether `decl`, a class the parse did not compose, `does` a role the
/// parse composed whose body runs when a class composes it: its run-time
/// compose runs that body, which a later `BEGIN` must not overtake.
// Cost: see [`role_bodies_at_parse`].
pub(in crate::parser) fn does_running_role(decl: &Stmt) -> bool {
    let Stmt::ClassDecl { body, .. } = decl else {
        return false;
    };
    does_names(body)
        .iter()
        .any(|name| composed_role_body(name).is_some_and(|runs| !runs.is_empty()))
}

/// Note the unit's declaration of `decl`, an `our` package named `full`, and
/// whether it is the first one of that name. rakudo refuses a second one
/// (a redeclaration); mutsu registers each when it runs, so no package the
/// parse composed stands for either, and the earlier one is forgotten. A
/// stub (`class C { ... }`) and a parametric role, which a later declaration
/// of the name completes or joins, are not counted.
// Cost: O(b + |full|), b = the statements of the declaration's body.
pub(in crate::parser) fn first_package_declaration(decl: &Stmt, full: &str) -> bool {
    // A role's later candidate (`role R[$x]` beside `role R[$x, $y]` or a
    // bare `role R`) joins its family. A family of parametric candidates
    // composes candidate by candidate, as the unit's adoption hands each
    // composed class the bodies of the candidate it composed (#20911 slice
    // 3). One with a bare candidate does not: the parse composes only its
    // first candidate, and no class against the family.
    if let Stmt::RoleDecl { body, .. } = decl
        && !is_stub_body(body)
    {
        let first = UNIT_PACKAGE_DECLS
            .with(|decls| decls.borrow_mut().insert(format!("{full}{ROLE_CANDIDATE}")));
        if !is_parametric_role(decl) {
            UNIT_PACKAGE_DECLS
                .with(|decls| decls.borrow_mut().insert(format!("{full}{ROLE_PLAIN}")));
        }
        let plain = || {
            UNIT_PACKAGE_DECLS.with(|decls| decls.borrow().contains(&format!("{full}{ROLE_PLAIN}")))
        };
        let family_composed =
            || UNIT_COMPOSED_ROLES.with(|roles| roles.borrow().contains_key(full));
        if !first && is_parametric_role(decl) && !plain() && family_composed() {
            return true;
        }
        if !first {
            UNIT_PACKAGE_DECLS.with(|decls| {
                decls
                    .borrow_mut()
                    .insert(format!("{full}{ROLE_CANDIDATES}"))
            });
            forget_composed_role(full);
            // A plain role declared again is a redeclaration (below).
            if !is_parametric_role(decl) {
                UNIT_PACKAGE_DECLS.with(|decls| decls.borrow_mut().insert(full.to_string()));
                crate::compile_time_loader::forget_composed_package(full);
            }
            return false;
        }
    }
    if let Stmt::ClassDecl {
        body,
        parents,
        does_parents,
        ..
    } = decl
    {
        let stub_does = format!("{full}{STUB_DOES}");
        if is_stub_body(body) {
            // A grammar stub's default `Grammar` parent is not a trait.
            if !does_parents.is_empty() || parents.iter().any(|p| p != "Grammar") {
                UNIT_PACKAGE_DECLS.with(|decls| decls.borrow_mut().insert(stub_does));
            }
        } else if UNIT_PACKAGE_DECLS.with(|decls| decls.borrow().contains(&stub_does)) {
            UNIT_PACKAGE_DECLS.with(|decls| decls.borrow_mut().insert(full.to_string()));
            return false;
        }
    }
    let counted = match decl {
        Stmt::ClassDecl { body, .. } => !is_stub_body(body),
        Stmt::RoleDecl {
            type_params,
            type_param_defs,
            body,
            ..
        } => type_params.is_empty() && type_param_defs.is_empty() && !is_stub_body(body),
        _ => false,
    };
    if !counted {
        return true;
    }
    let first = UNIT_PACKAGE_DECLS.with(|decls| decls.borrow_mut().insert(full.to_string()));
    if !first {
        forget_composed_role(full);
        crate::compile_time_loader::forget_composed_package(full);
    }
    first
}

/// Whether `decl`, a package, may reach a name of a
/// scope around it that the parse does not resolve as the unit will: a
/// parent or an attribute's type a block's `use` imports when the block runs
/// (ADR-8751), or a constant, sigilless term or operator routine of the scope, which a
/// method the parse compiled would not see.
// TODO: compose these too once a parse-time compose sees the scope's
// constants, terms and operators.
// Cost: O(s + t * n), s = size of the declaration, t = the types it names, n =
// names the open nested scopes bind.
pub(in crate::parser) fn nested_parent_rebound(decl: &Stmt) -> bool {
    if super::in_nested_scope()
        && (super::nested_scope_binds_terms() || super::nested_scope_declares_operator())
    {
        return true;
    }
    if !matches!(decl, Stmt::ClassDecl { .. }) {
        return false;
    }
    if !super::in_nested_scope() {
        // Of the unit's own lexical types, one the parse did not compose is
        // out of the compose's reach: `my class Range is export { }; class C
        // is Range { }` would find the core `Range`.
        return composed_type_names(decl)
            .iter()
            .any(|named| super::begin_scope_vars::unit_type_uncomposed(named));
    }
    // A type that is a lexical class of a scope around it the parse composed
    // resolves as the unit will: the compose binds its name to the class's
    // declaration-site key (`compose_parse_time_package`).
    let composed = super::begin_scope_vars::scope_lexical_types();
    composed_type_names(decl).iter().any(|named| {
        super::begin_scope_vars::scope_binds_name(named)
            && !composed.iter().any(|(name, _)| name == named)
    })
}

/// The names composing the class `decl` resolves in the scope around it: its
/// parents and the names in the types of its attributes (`has Inner @.x`,
/// `has Array[Inner] $.x`, #23427).
// Cost: O(n), n = size of the declaration.
pub fn composed_type_names(decl: &Stmt) -> Vec<String> {
    use crate::ast_visit::{Visit, walk_stmt};
    struct AttributeTypes(Vec<String>);
    impl<'ast> Visit<'ast> for AttributeTypes {
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            if let Stmt::HasDecl {
                type_constraint,
                hash_key_type,
                ..
            } = stmt
            {
                for spelled in type_constraint.iter().chain(hash_key_type) {
                    self.0.extend(
                        spelled
                            .split(['[', ']', '(', ')', '{', '}', ',', ' ', ':'])
                            .filter(|name| !name.is_empty())
                            .map(str::to_string),
                    );
                }
            }
            walk_stmt(self, stmt);
        }
    }
    let Stmt::ClassDecl { parents, .. } = decl else {
        return Vec::new();
    };
    let mut names = AttributeTypes(parents.clone());
    names.visit_stmt(decl);
    names.0
}

/// Whether `stmt` is a plain `our sub` a package's parse-time compose may
/// install (see [`composes_at_parse`]): a single routine with a static name,
/// no trait and no export; whether its body is closed is the compose's check
/// (`Interpreter::package_subs_closed`).
// Cost: O(1).
pub fn is_plain_our_sub(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::SubDecl {
            name_expr: None,
            multi: false,
            is_export: false,
            supersede: false,
            scope: crate::ast::SubScope::Our,
            custom_traits,
            ..
        } if custom_traits.is_empty()
    )
}

/// Whether `body` is a stub's (`{ ... }`).
// Cost: O(b), b = the statements of `body`.
fn is_stub_body(body: &[Stmt]) -> bool {
    body.iter().any(|stmt| {
        matches!(stmt, Stmt::Expr(Expr::Call { name, .. }) if crate::ast::stub::is_marker(name.as_str()))
    })
}

/// Whether `decl`, a top-level package declaration of the program the parser
/// just closed, composes now (see the module docs).
// Cost: O(b), b = the statements of the declaration's body.
pub(in crate::parser) fn composes_at_parse(decl: &Stmt) -> bool {
    // An effect the prologue runs (a `BEGIN` it kept, an `augment`) would run
    // after the compose, which rakudo runs before it.
    if super::begin_at_parse::UNIT_PROLOGUE_EFFECT_SEEN.with(std::cell::Cell::get) {
        return false;
    }
    let body = match decl {
        Stmt::ClassDecl {
            name_expr: None,
            is_lexical,
            is_unit: false,
            is_native: false,
            repr: None,
            custom_traits,
            export_tags: None,
            body,
            ..
        } if custom_traits.is_empty()
            && (!is_lexical || lexical_class_site_key(decl).is_some()) =>
        {
            body
        }
        Stmt::RoleDecl {
            type_params,
            type_param_defs,
            is_export: false,
            is_rw: false,
            is_lexical: false,
            custom_traits,
            body,
            marks,
            ..
        } if custom_traits.is_empty()
            // One of a custom HOW (an `EXPORTHOW` declarator, a superseded
            // `role`) composes now too: rakudo runs its HOW's `compose` as
            // the declaration closes, and the unit's registration then does
            // not run it again (#20911).
            && ((type_params.is_empty() && type_param_defs.is_empty())
                || params_resolve(type_param_defs)) =>
        {
            body
        }
        // A `package` or `module` with an empty body (ADR-20414): composing
        // it only registers its name and stash, which a parse-time `BEGIN`
        // then reaches (`my package tmp {}; BEGIN tmp.WHO<Foo> := 1`).
        // So does one whose body declares only plain `our sub`s, which the
        // compose installs in its stash for the unit to adopt, when each is
        // closed (`package Q { our sub x { 7 } }`; ADR-20414 B1).
        // TODO: nested packages and lexical `sub`s of the body too.
        Stmt::Package {
            kind: PackageKind::Package | PackageKind::Module,
            is_unit: false,
            is_my,
            custom_traits,
            body,
            ..
        } if custom_traits.is_empty() && (!is_my || lexical_class_site_key(decl).is_some()) => {
            return body.iter().all(|stmt| {
                matches!(stmt, Stmt::SetLine(..)) || (!is_my && is_plain_our_sub(stmt))
            });
        }
        _ => return false,
    };
    // A role's body statements that run when a class composes it do not
    // run at its declaration (#20911): a class composing it runs them.
    // So do the bodies of the roles it does: a role that does one composes
    // at parse time as a role with a body does.
    let is_role = matches!(decl, Stmt::RoleDecl { .. });
    let running = RUNNING_ROLE_BODIES.with(|flag| flag.replace(flag.get() || is_role));
    let declares = body
        .iter()
        .all(|stmt| is_declarative(stmt) || (is_role && runs_at_composition(stmt)));
    RUNNING_ROLE_BODIES.with(|flag| flag.set(running));
    declares
        && !(body.iter().any(|stmt| matches!(stmt, Stmt::VarDecl { .. }))
            && holds_init_or_check(body))
}

/// Whether a phaser that runs at init or check time is written anywhere in
/// `body`. Run-time registration runs a method's `INIT` ahead of the body's
/// variable initializers, so it sees their static values; the parse-time
/// compose would run those initializers first.
// TODO: order a parse-composed class's INITs ahead of its body's re-entry,
// then let such a body compose at parse time too.
// Cost: O(n), n = size of `body`.
fn holds_init_or_check(body: &[Stmt]) -> bool {
    use crate::ast::PhaserKind;
    use crate::ast_visit::{Visit, walk_expr, walk_stmt};
    #[derive(Default)]
    struct Finder(bool);
    impl<'ast> Visit<'ast> for Finder {
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            if let Stmt::Phaser {
                kind: PhaserKind::Init | PhaserKind::Check,
                ..
            } = stmt
            {
                self.0 = true;
            } else if !self.0 {
                walk_stmt(self, stmt);
            }
        }
        fn visit_expr(&mut self, expr: &'ast Expr) {
            if let Expr::PhaserExpr {
                kind: PhaserKind::Init | PhaserKind::Check,
                ..
            } = expr
            {
                self.0 = true;
            } else if !self.0 {
                walk_expr(self, expr);
            }
        }
    }
    let mut finder = Finder::default();
    for stmt in body {
        finder.visit_stmt(stmt);
    }
    finder.0
}

/// Whether `decl`, a statement of the program's top level the parser just
/// finished, is an `enum` or a `subset` that composes now, as rakudo makes
/// one when it parses it (ADR-20414): a plain, named, unexported one outside
/// any package, whose values or `where` reach nothing of the unit (`enum E
/// <a b>`, `enum F (x => 1, y => 2)`, `subset Big of Int where * > 2`). The
/// unit's own registration of it registers the same type again, which the
/// closed values make idempotent.
// TODO: compose a `my` one, an exported one, one with a role, a trait or
// computed values, and one in a package or a nested scope.
// Cost: O(v), v = the size of the enum's values.
pub(in crate::parser) fn enum_composes_at_parse(decl: &Stmt) -> bool {
    if super::begin_at_parse::UNIT_PROLOGUE_EFFECT_SEEN.with(std::cell::Cell::get)
        || super::in_nested_scope()
        || super::in_package_body()
        || super::statement_package().is_some()
        || crate::parser::in_fragment_parse()
    {
        return false;
    }
    match decl {
        Stmt::EnumDecl {
            name,
            variants,
            is_export: false,
            is_my: false,
            base_type,
            roles,
            custom_traits,
            ..
        } => {
            !name.resolve().is_empty()
                && !crate::qualified::is_qualified(*name)
                && roles.is_empty()
                && custom_traits.is_empty()
                && base_type.as_deref().is_none_or(type_resolves)
                && variants
                    .iter()
                    .all(|(_, value)| value.as_ref().is_none_or(is_closed))
        }
        // A `subset` whose base type resolves and whose `where` reaches
        // nothing of the unit (`subset Big of Int where * > 2`).
        Stmt::SubsetDecl {
            name,
            base,
            predicate,
            is_export: false,
            is_my: false,
            custom_traits,
            ..
        } => {
            !crate::qualified::is_qualified(*name)
                && custom_traits.is_empty()
                && type_resolves(base)
                && predicate.as_ref().is_none_or(is_closed)
        }
        _ => false,
    }
}

/// The declaration-site key `decl` registers under (ADR-0047 D1) when it is
/// a `my subset` that composes now, at the program's top level or in a block
/// or a routine, as rakudo makes one when it parses it (ADR-20414): named and
/// unqualified, unexported, with no trait, outside any package, whose base
/// type resolves as the unit's will and whose `where` reaches nothing of the
/// unit (`my subset Big of Int where * > 2`). A parse-time `BEGIN` of its
/// scope reaches it by that key; the scope's own registration registers the
/// same subset under it again.
// TODO: a base type that is a lexical type of a scope around it, and a
// `where` block.
// Cost: O(p), p = the size of the subset's `where`.
pub(in crate::parser) fn lexical_subset_site_key(decl: &Stmt) -> Option<String> {
    let Stmt::SubsetDecl {
        name,
        base,
        predicate,
        is_export: false,
        is_my: true,
        custom_traits,
        decl_id,
        ..
    } = decl
    else {
        return None;
    };
    let plain = *decl_id != 0
        && !name.resolve().is_empty()
        && !crate::qualified::is_qualified(*name)
        && custom_traits.is_empty()
        && !super::begin_scope_vars::scope_binds_name(base)
        && type_resolves(base)
        && predicate.as_ref().is_none_or(is_closed);
    let placed = !super::begin_at_parse::UNIT_PROLOGUE_EFFECT_SEEN.with(std::cell::Cell::get)
        && !super::in_package_body()
        && super::statement_package().is_none()
        && !crate::parser::in_fragment_parse();
    (plain && placed).then(|| format!("{}\u{0}{decl_id}", name.resolve()))
}

/// Whether composing `decl`, a top-level package the parse did not compose,
/// runs anything a program observes, which a later `BEGIN` must not overtake.
/// For a role: a custom HOW's compose (an `EXPORTHOW` declarator or a
/// superseded `role`), a trait, or a body statement that runs when a class
/// composes the role (rakudo runs a role body at each specialization, in the
/// class's compose). For a class: a role argument that reaches the unit
/// (`does R[f()]`), which rakudo evaluates in the class's compose. A role of
/// only declarations composes unobserved: a parse-time `BEGIN` that names it
/// is kept for the name anyway (ADR-20414).
// Cost: O(b), b = the size of the declaration's header and body.
pub(in crate::parser) fn compose_observable(decl: &Stmt) -> bool {
    compose_observable_reason(decl).is_some()
}

/// Why a run-time compose of `decl` is observable (see
/// [`compose_observable`]), for `MUTSU_TRACE=begin`; `None` when it is not.
// Cost: as [`compose_observable`].
pub(in crate::parser) fn compose_observable_reason(decl: &Stmt) -> Option<&'static str> {
    match decl {
        Stmt::RoleDecl {
            custom_traits,
            body,
            marks,
            ..
        } => {
            if marks.declarator.is_some() {
                Some("a custom declarator's HOW composes it")
            } else if !custom_traits.is_empty() {
                Some("it carries a trait")
            } else if !body.iter().all(role_body_declares) {
                Some("its body runs a statement")
            } else {
                None
            }
        }
        Stmt::ClassDecl {
            parent_args, body, ..
        } => {
            if parent_args
                .iter()
                .any(|(_, args)| !args.iter().all(is_closed))
            {
                Some("an argument of an `is` or `does` in its header reaches the unit")
            } else if body.iter().any(|stmt| {
                matches!(stmt, Stmt::DoesDecl { args: Some(args), .. }
                    if !args.iter().all(is_closed))
            }) {
                Some("the argument of an `also does` reaches the unit")
            } else if does_running_role(decl) {
                // A role the parse composed whose body runs at the class's
                // compose (#20911).
                Some("it does a role whose body runs at its compose")
            } else {
                None
            }
        }
        _ => None,
    }
}

/// Whether `stmt`, a statement of a role body, only declares: specializing
/// the role runs nothing of it a program observes.
// Cost: O(n), n = size of `stmt`.
fn role_body_declares(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::SetLine(..) => true,
        // A `BEGIN` of the body that ran at parse time leaves its replay
        // (bindings of what it left in the unit's variables, then its
        // value), which the unit runs once, ahead of its mainline, not per
        // specialization.
        Stmt::Phaser {
            kind: crate::ast::PhaserKind::Begin,
            body,
            ..
        } => super::prologue_effects::is_replay(body),
        Stmt::Ast(node) => matches!(
            node.as_ref(),
            ParsedStmt::RoutineTraits(traits) if traits.iter().all(|t| matches!(
                t,
                RoutineTrait::Parent { args: None, .. }
            ))
        ),
        Stmt::MethodDecl { custom_traits, .. } => custom_traits.is_empty(),
        Stmt::SubDecl { custom_traits, .. } => custom_traits
            .iter()
            .all(|(name, _)| crate::compile_time_loader::is_parse_stamp_trait(name)),
        Stmt::HasDecl {
            unknown_traits,
            is_default,
            ..
        } => unknown_traits.is_empty() && is_default.as_ref().is_none_or(is_closed),
        Stmt::DoesDecl { args, .. } => args
            .as_deref()
            .is_none_or(|args| args.iter().all(is_closed)),
        // A term constant whose value the parse computed (ADR-20414):
        // binding the value again at a specialization is unobserved.
        Stmt::VarDecl {
            constant: Some(crate::ast::ConstantSigil::Term),
            expr: Expr::Literal(_) | Expr::Host(_),
            is_export: false,
            custom_traits,
            ..
        } => custom_traits.is_empty(),
        _ => false,
    }
}

/// Whether `stmt`, a statement of a package body, only declares: the unit's
/// adoption leaves nothing of it to run but a `my` variable's initializer.
// Cost: O(n), n = size of `stmt`.
fn is_declarative(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::SetLine(..) => true,
        // The header's `is Parent` as written, which the lowering folds into
        // the declaration, and a `does` of a user role the parse composed
        // whose body runs nothing (#20911): composing it into the class at
        // parse time is unobserved, as the unit's adoption of the role is.
        // Any other `does` keeps the run-time registration: a core role's
        // default methods (`Iterator`'s) come from a prelude the unit
        // declares after the parse (`inject_iterator_role_prelude`).
        Stmt::Ast(node) => match node.as_ref() {
            ParsedStmt::RoutineTraits(traits) => traits.iter().all(|t| match t {
                RoutineTrait::Parent {
                    kind: ParentKind::Is,
                    args: None,
                    ..
                } => true,
                RoutineTrait::Parent {
                    kind: ParentKind::Does,
                    name,
                    args,
                } => does_composed_role_with(name, args.as_deref()),
                _ => false,
            }),
            _ => false,
        },
        // A `does` the lowering already took apart (`role Mid does Base`,
        // `also does R`), under the same rule.
        Stmt::DoesDecl {
            name,
            args,
            from_is: false,
            ..
        } => does_composed_role_with(&name.resolve(), args.as_deref()),
        Stmt::MethodDecl {
            name_expr: None,
            is_our: false,
            is_my: false,
            is_export: false,
            custom_traits,
            param_defs,
            return_type,
            ..
        } => {
            custom_traits.is_empty()
                && params_resolve(param_defs)
                && return_type.as_deref().is_none_or(type_resolves)
        }
        Stmt::HasDecl {
            default,
            handles,
            handles_terms,
            hash_key_type_expr: None,
            where_constraint: None,
            is_default,
            unknown_traits,
            is_our: false,
            is_my: false,
            type_constraint,
            hash_key_type,
            is_type,
            ..
        } => {
            handles_terms.is_empty()
                // A `handles` expression (`handles«"{CONST}"»`) that reads the
                // unit runs where the unit registers the class (#21992).
                && handles.iter().all(|spec| match spec {
                    crate::ast::HandleSpec::Expr(expr) => is_closed(expr),
                    _ => true,
                })
                && type_constraint.as_deref().is_none_or(type_resolves)
                && hash_key_type.as_deref().is_none_or(type_resolves)
                && is_type.as_deref().is_none_or(type_resolves)
                && unknown_traits.is_empty()
                && default.as_ref().is_none_or(is_closed)
                && is_default.as_ref().is_none_or(is_closed)
        }
        // A plain `my` variable of a class body (ADR-19959 §2.2): the compose
        // declares its static half in the package's store, and the unit runs
        // its initializer where the declaration stands, re-entering the body
        // (`static_body_decl` in `runtime::compile_time_sub`). What the static
        // half cannot stand for keeps the run-time registration: a shaped or
        // sigilless declaration, a typed one (a native type has no `Nil`), a
        // trait, a binding.
        // TODO: an initializer that reads the unit's lexicals or routines,
        // which only the unit's run reaches; `is_closed` keeps it out for now.
        Stmt::VarDecl {
            anonymous: false,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            constant: None,
            bind: None,
            where_constraint: None,
            type_constraint: None,
            custom_traits,
            expr,
            marks,
            ..
        } => {
            custom_traits.is_empty()
                && !marks.shaped
                && marks.term == crate::ast::var_marks::TermMark::No
                && is_closed(expr)
        }
        _ => false,
    }
}

/// Whether every parameter of a signature names only types the parse-time
/// compose resolves the way the unit would, and has no default or `where`
/// the binder would evaluate against the parse-time environment.
// Cost: O(p), p = the parameters, nested signatures included.
fn params_resolve(params: &[ParamDef]) -> bool {
    params.iter().all(|param| {
        param.type_constraint.as_deref().is_none_or(type_resolves)
            && param.default.as_ref().is_none_or(is_closed)
            && param.where_constraint.as_deref().is_none_or(is_closed)
            && param.sub_signature.as_deref().is_none_or(params_resolve)
            && param
                .outer_sub_signature
                .as_deref()
                .is_none_or(params_resolve)
            && param
                .code_signature
                .as_ref()
                .is_none_or(|(params, returns)| {
                    params_resolve(params) && returns.as_deref().is_none_or(type_resolves)
                })
    })
}

/// Whether `name`, a type as a declaration writes it, means at parse time
/// what it means in the unit: a core type, or a package the parse already
/// composed. A type the unit declares otherwise (a `constant` alias, a
/// lexical class, a package it registers at run time) is not known yet.
// Cost: O(n), n = the length of `name`.
fn type_resolves(name: &str) -> bool {
    let name = crate::type_smiley::strip_type_smiley(name);
    // A coercion type `Target(Source)`.
    if let Some((target, source)) = name.strip_suffix(')').and_then(|n| n.split_once('(')) {
        return type_resolves(target) && (source.is_empty() || type_resolves(source));
    }
    if name.contains(['[', '{', ' ']) {
        return false;
    }
    crate::known_types::is_known_type_constraint(name)
        || crate::compile_time_loader::composed_package(name)
        || crate::parser::statement_package_name().is_some_and(|package| {
            crate::compile_time_loader::composed_package(&format!("{package}::{name}"))
        })
}

/// Whether `expr`, a default or a parameter's `where` constraint, reaches
/// nothing of the unit: no variable, routine or term, only literals, core
/// types and constants, methods and operators (`where *.not`, `= 0`,
/// `has Bool $.b`'s seeded `Bool`). The parse-time compose then evaluates it
/// the same.
// Cost: O(n), n = size of `expr`.
fn is_closed(expr: &Expr) -> bool {
    use crate::ast_visit::{NameKind, Visit, walk_expr};
    /// Whether a name reaches the unit, and how many bare blocks the walk
    /// is in: a block's `$_` and placeholders are its own parameters
    /// (`where { $_ > 0 }`).
    struct Reach(bool, usize);
    impl<'ast> Visit<'ast> for Reach {
        fn visit_expr(&mut self, expr: &'ast Expr) {
            if self.0 {
                return;
            }
            if let Expr::AnonSub { is_block: true, .. }
            | Expr::AnonSubParams {
                declarator: crate::ast::RoutineDeclarator::Block,
                ..
            } = expr
            {
                self.1 += 1;
                walk_expr(self, expr);
                self.1 -= 1;
            } else {
                walk_expr(self, expr);
            }
        }
        fn visit_name(&mut self, name: &str, kind: NameKind) {
            self.0 |= match kind {
                NameKind::Method | NameKind::Operator => false,
                NameKind::Type => !crate::known_types::is_known_type_constraint(name),
                // A type object (an attribute's seeded default) or a core
                // constant.
                NameKind::Term => {
                    !crate::known_types::is_known_type_constraint(name)
                        && !matches!(name, "True" | "False" | "Nil" | "Inf" | "NaN" | "Empty")
                }
                // So are its placeholders (`{ $^n * 2 }`, `@^a`, `$:k`),
                // which it declares as its parameters.
                NameKind::Param | NameKind::BlockParam => self.1 == 0,
                NameKind::Var => {
                    !(self.1 > 0
                        && (name == "_"
                            || name
                                .trim_start_matches(['@', '%', '&'])
                                .starts_with(['^', ':'])))
                }
                // An array or hash placeholder as the block reads it
                // (`@^a.elems`, named without its sigil).
                NameKind::ArrayVar | NameKind::HashVar => {
                    !(self.1 > 0 && name.starts_with(['^', ':']))
                }
                _ => true,
            };
        }
    }
    let mut reach = Reach(false, 0);
    reach.visit_expr(expr);
    !reach.0
}

/// The declaration-site key `decl`, a lexical class (`my class K`) or
/// package (`my package P`) outside any package, registers under (ADR-0047 D1: `K\0<decl_id>`), which the
/// parse composes it under and the unit's declaration adopts (ADR-20414).
/// `None` for anything else, and for a lexical class in a package body or
/// of a synthesized node (`decl_id` 0), which keeps the run-time
/// registration.
// Cost: O(1).
pub(in crate::parser) fn lexical_class_site_key(decl: &Stmt) -> Option<String> {
    match decl {
        Stmt::ClassDecl {
            name,
            is_lexical: true,
            decl_id,
            name_expr: None,
            marks,
            ..
        } if *decl_id != 0
            && marks.declarator.is_none()
            && super::statement_package().is_none()
            && !crate::qualified::is_qualified(*name) =>
        {
            Some(format!("{}\u{0}{decl_id}", name.resolve()))
        }
        // A `my package` / `my module` is stored the same way (#17477).
        Stmt::Package {
            name,
            is_my: true,
            is_unit: false,
            decl_id,
            ..
        } if *decl_id != 0
            && super::statement_package().is_none()
            && !crate::qualified::is_qualified(*name) =>
        {
            Some(format!("{}\u{0}{decl_id}", name.resolve()))
        }
        _ => None,
    }
}
