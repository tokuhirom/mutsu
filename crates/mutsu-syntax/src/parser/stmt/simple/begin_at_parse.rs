//! A statement-form `BEGIN` of the unit's top level runs when the parser
//! reaches it, as on rakudo (ADR-17558 slice 5), when the loader takes it: no
//! effect the unit's BEGIN-time prologue runs precedes it, and running it ahead
//! of the unit's frame is unobservable (the loader decides that). It then
//! leaves the prologue nothing but the values it left in the unit's variables
//! (§7.17), and a later `use` still loads at parse time. Any other `BEGIN` keeps its prologue position, and a `use` after it
//! loads in the prologue too, so no module runs ahead of it (§7.6).

use super::begin_trace::{trace_kept, trace_prologue_effect};
use crate::ast::{PhaserKind, Stmt};
use crate::compile_time_loader::TraitTarget;

thread_local! {
    /// Whether the unit being parsed has, before the parse position, any effect
    /// its BEGIN-time prologue runs after the parse (`UNIT_BEGIN_SEEN`'s, or
    /// one [`super::prologue_effects::has_prologue_effect`] finds in a finished
    /// top-level statement). A `BEGIN` after one keeps its prologue position
    /// rather than running at parse time ahead of it.
    pub(super) static UNIT_PROLOGUE_EFFECT_SEEN: std::cell::Cell<bool> =
        const { std::cell::Cell::new(false) };
    /// The unit's top-level `use` statements before the parse position that
    /// loaded at parse time, in source order: a parse-time `BEGIN` that calls
    /// a routine one of them imports runs that import first (§7.16).
    pub(super) static UNIT_PARSE_TIME_USES: std::cell::RefCell<Vec<Stmt>> =
        const { std::cell::RefCell::new(Vec::new()) };
    /// The unit's plain top-level `my` variables declared before the parse
    /// position (by the compiler's name), each with the value a parse-time
    /// `BEGIN` left in it (§7.17).
    pub(super) static UNIT_VARS: std::cell::RefCell<UnitVars> =
        const { std::cell::RefCell::new(Vec::new()) };
    /// The unit's top-level `sub` declarations before the parse position, by
    /// name, for parse-time code that needs one installed (ADR-19959 slice 1).
    /// `None` for a name declared twice (a forward stub and its completion),
    /// or already installed: the unit's own registration orders those.
    pub(super) static UNIT_SUB_NAMES: std::cell::RefCell<UnitSubs> =
        const { std::cell::RefCell::new(Vec::new()) };
    /// Every variable the unit's finished top-level statements declare, at
    /// any depth (by the compiler's name): a `Str.AST` unit's `BEGIN` that
    /// names one means the unit's variable, never the caller's of the same
    /// name (ADR-18342 D2). A declaration in a nested block counts too, which
    /// only ever keeps a `BEGIN` in the tree.
    pub(super) static UNIT_DECLARED_VARS: std::cell::RefCell<UnitDeclaredVars> =
        std::cell::RefCell::new(UnitDeclaredVars::default());
    /// Whether the unit's finished top-level statements declare a routine, a
    /// type, a token or any other named symbol (its variables are in
    /// [`UNIT_DECLARED_VARS`]). While it declares nothing, code a parse-time
    /// `BEGIN` reaches by name at run time (an `EVAL`) finds only imports and
    /// core names, as it would in the prologue (ADR-20166).
    pub(super) static UNIT_DECLARED_SYMBOLS: std::cell::Cell<bool> =
        const { std::cell::Cell::new(false) };
    /// Whether the unit's finished top-level statements declare a name the
    /// unit pad does not model at parse time (ADR-20414 A2): a variable that
    /// is not in [`UNIT_VARS`], a routine that is not one plain declaration
    /// in [`UNIT_SUB_NAMES`], or a symbol that is neither a routine nor a
    /// package. A `BEGIN` that reaches names dynamically (an `EVAL`, a
    /// `require`, a symbolic lookup) can then not find them at parse time.
    static UNIT_PAD_UNMODELLED: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    /// The packages the unit's finished top-level statements declare: a
    /// `BEGIN` that reaches names dynamically finds them at parse time once
    /// the parse composed them (ADR-19959 §2.1).
    static UNIT_DECLARED_TYPES: std::cell::RefCell<Vec<String>> =
        const { std::cell::RefCell::new(Vec::new()) };
    /// The packages the unit's finished top-level statements `require` by a
    /// static name: each is a stub package in the unit pad from then on, as
    /// rakudo declares it while it parses the `require` (ADR-20414 A2).
    static UNIT_REQUIRE_STUBS: std::cell::RefCell<Vec<String>> =
        const { std::cell::RefCell::new(Vec::new()) };
    /// The unit's top-level `our` variables in [`UNIT_VARS`]: their pad
    /// container is the `GLOBAL` stash entry, which stays published once a
    /// parse-time `BEGIN` reached it (ADR-20414 B1).
    static UNIT_OUR_VARS: std::cell::RefCell<Vec<String>> =
        const { std::cell::RefCell::new(Vec::new()) };
    /// The unit's top-level term constants of a literal value
    /// (`constant PK = 3`) in [`UNIT_VARS`]: a parse-time `BEGIN` reads the
    /// value, and the unit declares the constant itself (ADR-20414 B1).
    static UNIT_CONSTANTS: std::cell::RefCell<Vec<String>> =
        const { std::cell::RefCell::new(Vec::new()) };
    /// The unit's top-level `token`s, `rule`s and `regex`es, which a regex in
    /// a `BEGIN` may call as a subrule.
    static UNIT_TOKENS: std::cell::RefCell<Vec<String>> =
        const { std::cell::RefCell::new(Vec::new()) };
    /// The statement the parser returns next is the replay a parse-time
    /// `BEGIN` left for the prologue, which is no prologue effect of its own.
    pub(super) static REPLAY_RETURNED: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    /// A `BEGIN` nested in the top-level statement being parsed ran at parse
    /// time, leaving its replay inside the statement (ADR-20166).
    pub(super) static NESTED_REPLAY_RETURNED: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    /// The line of the `BEGIN`-time code [`at_line_of`] runs.
    static BEGIN_LINE: std::cell::Cell<Option<i64>> = const { std::cell::Cell::new(None) };
    /// What the trait whose argument [`for_trait_of`] runs is applied to.
    static TRAIT_TARGET: std::cell::RefCell<Option<TraitTarget>> =
        const { std::cell::RefCell::new(None) };
    /// A `DOC BEGIN` is parsed as a phaser before its `DOC` wrapper is built;
    /// it must not run through the ordinary parse-time loader.
    static DOC_PHASER_PARSE: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    /// The statement-form `BEGIN`s of blocks nested in the unit and parsed
    /// apart from it (regex code blocks) that the unit's parse reached, by
    /// the unit offset of the body, with what became of each and whether it
    /// returned a nested replay ([`run_unit_begin_at`]).
    pub(super) static BLOCK_FRAGMENT_BEGINS: std::cell::RefCell<Vec<(usize, UnitBegin, bool)>> =
        const { std::cell::RefCell::new(Vec::new()) };
}

/// Hands the `BEGIN`-time code written at `input` to the loader by `run`: an
/// exception that leaves it, and what it asks for its line, name that line.
// Cost: O(log l) besides `run`, l = lines of the unit.
pub(in crate::parser) fn at_line_of<T>(input: &str, run: impl FnOnce() -> T) -> T {
    let line = crate::parser::primary::current_line_number(input);
    let outer = BEGIN_LINE.with(|cell| cell.replace(Some(line)));
    let outcome = run();
    BEGIN_LINE.with(|cell| cell.set(outer));
    outcome
}

/// Hands the argument of a trait of `target` to the loader by `run`, which
/// reports what it dies of as rakudo does for a trait.
// Cost: O(1) besides `run`.
pub(in crate::parser) fn for_trait_of<T>(target: TraitTarget, run: impl FnOnce() -> T) -> T {
    let outer = TRAIT_TARGET.with(|cell| cell.replace(Some(target)));
    let outcome = run();
    TRAIT_TARGET.with(|cell| cell.replace(outer));
    outcome
}

// Cost: O(1) besides `parse`.
pub(super) fn with_doc_phaser_parse<T>(parse: impl FnOnce() -> T) -> T {
    let saved = DOC_PHASER_PARSE.with(|flag| flag.replace(true));
    let result = parse();
    DOC_PHASER_PARSE.with(|flag| flag.set(saved));
    result
}

/// See [`UNIT_VARS`].
pub(super) type UnitVars = Vec<(String, Option<crate::ast::Literal>)>;

/// See [`UNIT_DECLARED_VARS`].
pub(super) type UnitDeclaredVars = rustc_hash::FxHashSet<String>;

/// Collects the variables a statement declares (see [`UNIT_DECLARED_VARS`]).
struct DeclaredVars<'a>(&'a mut UnitDeclaredVars);

impl<'ast> crate::ast_visit::Visit<'ast> for DeclaredVars<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::VarDecl { name, .. } = stmt {
            self.0.insert(name.clone());
        }
        crate::ast_visit::walk_stmt(self, stmt);
    }
}

/// Note every variable `stmt`, a finished statement of the unit's top level,
/// declares (see [`UNIT_DECLARED_VARS`]).
// Cost: O(n), n = size of `stmt`.
fn note_unit_declared_vars(stmt: &Stmt) {
    UNIT_DECLARED_VARS.with(|vars| {
        let mut vars = vars.borrow_mut();
        crate::ast_visit::Visit::visit_stmt(&mut DeclaredVars(&mut vars), stmt);
    });
}

/// Whether the unit's top-level statements finished so far declare nothing:
/// no variable at any depth, no routine, type or other named symbol.
// Cost: O(1).
pub(in crate::parser) fn unit_declares_nothing() -> bool {
    !UNIT_DECLARED_SYMBOLS.with(std::cell::Cell::get)
        && UNIT_DECLARED_VARS.with(|vars| vars.borrow().is_empty())
}

/// Whether every name the unit's top-level statements finished so far declare
/// exists at parse time, in the unit pad (ADR-20166 §2.1, ADR-20414 A2): each
/// variable is a pad container, each routine a plain declaration the loader
/// can install, and each package one `composed` says the parse composed.
// Cost: O(t), t = the packages the unit declared, plus a `composed` call each.
pub(in crate::parser) fn unit_pad_models_declarations(composed: &dyn Fn(&str) -> bool) -> bool {
    !UNIT_PAD_UNMODELLED.with(std::cell::Cell::get)
        && UNIT_DECLARED_TYPES.with(|types| types.borrow().iter().all(|ty| composed(ty)))
}

/// The names a `BEGIN` may reach that the unit has declared so far.
#[derive(Clone, Debug, Default)]
pub struct UnitNames {
    /// See [`UNIT_OUR_VARS`].
    ours: Vec<String>,
    /// See [`UNIT_CONSTANTS`].
    constants: Vec<String>,
    /// See [`UNIT_TOKENS`].
    tokens: Vec<String>,
    package_ours: super::begin_package_ours::UnitPackageOurs,
}

impl UnitNames {
    /// Whether `name` (the compiler's name) is a top-level `our` variable of
    /// `GLOBAL` (ADR-20414 B1).
    // Cost: O(o), o = the unit's `our` variables.
    pub fn our_var(&self, name: &str) -> bool {
        self.ours.iter().any(|var| var == name)
    }

    /// Whether `name` is a top-level term constant of a literal value
    /// (ADR-20414 B1).
    // Cost: O(c), c = the unit's such constants.
    pub fn constant(&self, name: &str) -> bool {
        self.constants.iter().any(|constant| constant == name)
    }

    /// Whether `name` is a top-level `token`, `rule` or `regex` of the unit.
    // Cost: O(t), t = the unit's tokens.
    pub fn token(&self, name: &str) -> bool {
        self.tokens.iter().any(|token| token == name)
    }

    /// Whether a package the unit finished at its top level declares `name`
    /// (the compiler's qualified name) as an `our` variable whose static state
    /// is modelled: the first segment of the package's name (ADR-20414 B1).
    // Cost: O(1) expected.
    pub fn package_our_var(&self, name: &str) -> Option<&str> {
        match self.package_ours.get(name) {
            Some((true, first)) => Some(first),
            _ => None,
        }
    }
}

/// See [`crate::parser::unit_names`].
// Cost: O(n), n = the names copied.
pub(in crate::parser) fn unit_names() -> UnitNames {
    UnitNames {
        ours: UNIT_OUR_VARS.with(|ours| ours.borrow().clone()),
        constants: UNIT_CONSTANTS.with(|consts| consts.borrow().clone()),
        tokens: UNIT_TOKENS.with(|tokens| tokens.borrow().clone()),
        package_ours: super::begin_package_ours::unit_package_ours(),
    }
}

/// The stub packages of the unit's statically named top-level `require`s so
/// far (see [`UNIT_REQUIRE_STUBS`]).
// Cost: O(r), r = those packages.
pub(in crate::parser) fn unit_require_stubs() -> Vec<String> {
    UNIT_REQUIRE_STUBS.with(|stubs| stubs.borrow().clone())
}

/// Note what `stmt`, a finished statement of the unit's top level, declares
/// that the unit pad does not model (see [`UNIT_PAD_UNMODELLED`]). Called
/// after [`note_unit_var`] has noted the variables the pad models.
// Cost: O(n), n = size of `stmt` outside its inner scopes.
fn note_unit_pad_declarations(stmt: &Stmt) {
    let mut scope_vars = UnitDeclaredVars::default();
    crate::ast_visit::Visit::visit_stmt(&mut ScopeDeclaredVars(&mut scope_vars), stmt);
    let unmodelled_var = UNIT_VARS.with(|vars| {
        let vars = vars.borrow();
        scope_vars
            .iter()
            .any(|name| !vars.iter().any(|(var, _)| var == name))
    });
    let unmodelled_symbol = match stmt {
        Stmt::SubDecl {
            multi, name_expr, ..
        } => *multi || name_expr.is_some(),
        Stmt::ClassDecl { name, .. }
        | Stmt::RoleDecl { name, .. }
        | Stmt::Package { name, .. }
        | Stmt::EnumDecl { name, .. }
        | Stmt::SubsetDecl { name, .. } => {
            UNIT_DECLARED_TYPES.with(|types| types.borrow_mut().push(name.resolve()));
            false
        }
        Stmt::TokenDecl { name, .. } | Stmt::RuleDecl { name, .. } => {
            UNIT_TOKENS.with(|tokens| tokens.borrow_mut().push(name.resolve()));
            true
        }
        Stmt::ProtoDecl { .. } | Stmt::ProtoToken { .. } => true,
        _ => false,
    };
    let stubs =
        crate::ast_visit::require_targets::static_require_targets(std::slice::from_ref(stmt));
    if !stubs.is_empty() {
        UNIT_REQUIRE_STUBS.with(|known| {
            let mut known = known.borrow_mut();
            for stub in stubs {
                if !known.contains(&stub) {
                    known.push(stub);
                }
            }
        });
    }
    if unmodelled_var || unmodelled_symbol {
        UNIT_PAD_UNMODELLED.with(|flag| flag.set(true));
    }
}

/// Collects the variables a statement declares into the scope it stands in:
/// not those of a block, a routine or a package body in it, nor a closure's.
struct ScopeDeclaredVars<'a>(&'a mut UnitDeclaredVars);

impl<'ast> crate::ast_visit::Visit<'ast> for ScopeDeclaredVars<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::VarDecl { name, .. } => {
                self.0.insert(name.clone());
            }
            Stmt::Block(_)
            | Stmt::If { .. }
            | Stmt::While { .. }
            | Stmt::Loop { .. }
            | Stmt::For { .. }
            | Stmt::Given { .. }
            | Stmt::When { .. }
            | Stmt::Default(_)
            | Stmt::Catch(_)
            | Stmt::Control(_)
            | Stmt::React { .. }
            | Stmt::Whenever { .. }
            | Stmt::Phaser { .. }
            | Stmt::SubDecl { .. }
            | Stmt::MethodDecl { .. }
            | Stmt::TokenDecl { .. }
            | Stmt::RuleDecl { .. }
            | Stmt::ProtoDecl { .. }
            | Stmt::Package { .. }
            | Stmt::ClassDecl { .. }
            | Stmt::RoleDecl { .. }
            | Stmt::AugmentClass { .. } => return,
            _ => {}
        }
        crate::ast_visit::walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast crate::ast::Expr) {
        use crate::ast::Expr;
        if !matches!(
            expr,
            Expr::Block(_)
                | Expr::AnonSub { .. }
                | Expr::AnonSubParams { .. }
                | Expr::Lambda { .. }
                | Expr::WhateverCurry(..)
        ) {
            crate::ast_visit::walk_expr(self, expr);
        }
    }
}

/// The value a parse-time `BEGIN` left in the unit's plain top-level
/// variable `name` (the compiler's name), if the unit pad holds one
/// (`UNIT_VARS`): `BEGIN my $t = &infix:<*>` leaves the routine there, which
/// a later precedence trait names (`is tighter($t)`, #21262).
// Cost: O(v), v = the unit's variables.
pub(in crate::parser) fn unit_var_value_at_parse(name: &str) -> Option<crate::ast::Literal> {
    UNIT_VARS.with(|vars| {
        vars.borrow()
            .iter()
            .rev()
            .find(|(var, _)| var == name)
            .and_then(|(_, value)| value.clone())
    })
}

/// Whether the unit's top-level statements finished so far declare the
/// variable `name` (the compiler's name), at any depth.
// Cost: O(1).
pub(in crate::parser) fn unit_declares_var(name: &str) -> bool {
    UNIT_DECLARED_VARS.with(|vars| vars.borrow().contains(name))
}

/// The name of the plain `my` variable `stmt` declares, if it is one a
/// parse-time `BEGIN` may reach: a scalar, array or hash with no type, trait,
/// shape, `where` or binding (its initializer runs at run time, so a `BEGIN`
/// sees the variable without it, as on rakudo).
// Cost: O(1).
pub(super) fn plain_var_decl_name(stmt: &Stmt) -> Option<&String> {
    let Stmt::VarDecl {
        name,
        anonymous: false,
        type_constraint: None,
        is_state: false,
        is_our: false,
        is_dynamic: false,
        custom_traits,
        constant: None,
        bind: None,
        marks,
        where_constraint: None,
        ..
    } = stmt
    else {
        return None;
    };
    let plain_name = match name.as_bytes() {
        [b'@' | b'%', c, ..] | [c, ..] => c.is_ascii_alphabetic() || *c == b'_',
        [] => false,
    };
    let plain_marks = !(marks.shaped
        || marks.implicit_value_type
        || marks.type_from_trait
        || marks.type_from_of
        || marks.name_colonpairs.is_some()
        || marks.dynamic_argument.is_some()
        || marks.pointy_copy
        || marks.pointy_native_param
        || marks.pointy_param
        || marks.signature_element
        || marks.sigilless_decl
        || marks.begin_static
        || marks.begin_static_definite
        || marks.static_bind_half
        || marks.bound);
    (plain_name && custom_traits.is_empty() && plain_marks).then_some(name)
}

/// The name of the plain code variable `stmt` declares (`my &g`), if it is
/// one: plain but for its `&` sigil ([`plain_var_decl_name`]). An operator's
/// (`my &infix:<op>`) is one too: the colonpairs are part of its canonical
/// name, which the run binds and resolves like any other `&name`.
// Cost: O(1) besides the copy of the declaration.
fn plain_code_var_decl_name(stmt: &Stmt) -> Option<String> {
    let Stmt::VarDecl { name, .. } = stmt else {
        return None;
    };
    let bare = name.strip_prefix('&')?;
    let mut unsigiled = stmt.clone();
    if let Stmt::VarDecl { name, marks, .. } = &mut unsigiled {
        *name = bare.to_string();
        marks.name_colonpairs = None;
        // An element of `my (&g, $x) = …` is declared like `my &g`.
        marks.signature_element = false;
    }
    plain_var_decl_name(&unsigiled)
        .is_some()
        .then(|| name.clone())
}

/// The name of the plain dynamic variable `stmt` declares (`my $*d`,
/// `my @*d`), if it is one: plain but for its `*` twigil
/// ([`plain_var_decl_name`]). The unit pad holds it in its static state, which
/// a parse-time `BEGIN` reaches by name, as rakudo's does (ADR-20414 B1).
// Cost: O(1) besides the copy of the declaration.
pub(super) fn plain_dynamic_var_decl_name(stmt: &Stmt) -> Option<&String> {
    let Stmt::VarDecl {
        name,
        is_dynamic: true,
        ..
    } = stmt
    else {
        return None;
    };
    let bare = match name.as_bytes() {
        [b'@' | b'%', b'*', ..] => format!("{}{}", &name[..1], &name[2..]),
        [b'*', ..] => name[1..].to_string(),
        _ => return None,
    };
    let mut undynamic = stmt.clone();
    if let Stmt::VarDecl {
        name, is_dynamic, ..
    } = &mut undynamic
    {
        *name = bare;
        *is_dynamic = false;
    }
    plain_var_decl_name(&undynamic).is_some().then_some(name)
}

/// The name of the plain `our` variable `stmt` declares in `GLOBAL` (`our $x`
/// at the top level of a unit outside any package), if it is one: plain but
/// for its scope ([`plain_var_decl_name`]). The unit pad holds its stash
/// container in its static state, which the unit's declaration adopts
/// (ADR-20414 B1).
// Cost: O(1) besides the copy of the declaration.
fn plain_our_var_decl_name(stmt: &Stmt) -> Option<&String> {
    let Stmt::VarDecl {
        name, is_our: true, ..
    } = stmt
    else {
        return None;
    };
    if super::statement_package().is_some() {
        return None;
    }
    let mut mine = stmt.clone();
    if let Stmt::VarDecl { is_our, .. } = &mut mine {
        *is_our = false;
    }
    plain_var_decl_name(&mine).is_some().then_some(name)
}

/// Note `stmt`, a finished statement of the unit's top level, if it declares
/// a plain `my` variable a parse-time `BEGIN` may reach
/// ([`plain_var_decl_name`]).
// Cost: O(1).
pub(super) fn note_unit_var(stmt: &Stmt) {
    if let Stmt::VarDecl {
        name,
        constant: Some(crate::ast::ConstantSigil::Term),
        expr,
        type_constraint: None,
        is_export: false,
        custom_traits,
        where_constraint: None,
        ..
    } = stmt
        && let Some(value) = expr.constant_literal()
        && custom_traits.is_empty()
        && super::statement_package().is_none()
    {
        // The pad has one entry for `$c` and `c`, which is the variable's,
        // whichever is declared first.
        let beside_variable = UNIT_VARS
            .with(|vars| vars.borrow().iter().any(|(var, _)| var == name))
            && !UNIT_CONSTANTS.with(|consts| consts.borrow().contains(name));
        if beside_variable {
            return;
        }
        UNIT_CONSTANTS.with(|consts| {
            let mut consts = consts.borrow_mut();
            if !consts.contains(name) {
                consts.push(name.clone());
            }
        });
        UNIT_VARS.with(|vars| {
            let mut vars = vars.borrow_mut();
            vars.retain(|(var, _)| var != name);
            vars.push((name.clone(), Some(value.clone())));
        });
        return;
    }
    // A grouped declaration (`my ($a, @b)`) declares each of its elements;
    // the parser keeps it as a signature declaration.
    if let Stmt::Ast(node) = stmt
        && let crate::ast::parsed::ParsedStmt::SignatureDecl(decl) = node.as_ref()
    {
        let plain_group = !decl.is_state
            && !decl.is_our
            && decl.type_constraint.is_none()
            && decl.group_default.is_none()
            && !decl.has_nested_group
            && decl.init.is_none()
            && decl.vars.iter().all(|var| {
                !var.is_slurpy
                    && !var.is_optional
                    && !var.is_named
                    && var.default.is_none()
                    && var.per_var_type_constraint.is_none()
                    && var.where_constraint.is_none()
                    && !var.sigilless
                    && var.literal_value.is_none()
                    && var.param_trait.is_none()
                    && matches!(var.name.as_bytes(), [b'@' | b'%', c, ..] | [c, ..]
                        if c.is_ascii_alphabetic() || *c == b'_')
            });
        if plain_group {
            UNIT_VARS.with(|vars| {
                let mut vars = vars.borrow_mut();
                for var in &decl.vars {
                    vars.retain(|(known, _)| *known != var.name);
                    vars.push((var.name.clone(), None));
                }
            });
        }
        return;
    }
    let (name, start) = if let Some(name) = plain_var_decl_name(stmt)
        .or_else(|| plain_dynamic_var_decl_name(stmt))
        .or_else(|| plain_our_var_decl_name(stmt))
    {
        (name.clone(), None)
    } else if let Some((name, start)) = typed_scalar_pad_container(stmt) {
        (name, Some(start))
    } else if let Some((name, ty, default)) = defaulted_scalar_decl(stmt) {
        let start = defaulted_scalar_cell(&name, ty.as_deref(), &default);
        (name, start)
    } else {
        return;
    };
    UNIT_OUR_VARS.with(|ours| {
        let mut ours = ours.borrow_mut();
        ours.retain(|var| *var != name);
        if plain_our_var_decl_name(stmt).is_some() {
            ours.push(name.clone());
        }
    });
    // `my $c` after `constant c` takes the pad's one entry for both.
    UNIT_CONSTANTS.with(|consts| consts.borrow_mut().retain(|constant| *constant != name));
    UNIT_VARS.with(|vars| {
        let mut vars = vars.borrow_mut();
        // A redeclaration is a new variable.
        vars.retain(|(var, _)| *var != name);
        vars.push((name, start));
    });
}

/// The name, core type and default of `stmt` when it declares a `my` scalar
/// plain but for an `is default(...)` of a literal and, optionally, a core
/// type (`my $x is default(3)`, `my Int $x is default(0)`). `None` for any
/// other declaration.
// Cost: O(t), t = length of the type name, besides the copy of `stmt`.
pub(super) fn defaulted_scalar_decl(
    stmt: &Stmt,
) -> Option<(String, Option<String>, crate::ast::Literal)> {
    let Stmt::VarDecl { custom_traits, .. } = stmt else {
        return None;
    };
    let [(trait_name, Some(default))] = custom_traits.as_slice() else {
        return None;
    };
    // A value-form `BEGIN` that ran at parse time (`is default(BEGIN f())`)
    // left its value, after the bindings of the unit variables it reached,
    // which re-bind the containers they already hold (ADR-20414).
    let default = match default {
        crate::ast::Expr::PhaserExpr {
            kind: PhaserKind::Begin,
            body,
        } if super::prologue_effects::is_replay(body) => body.last()?.expr_constant_literal()?,
        other => other.constant_literal()?,
    };
    if trait_name != "default" {
        return None;
    }
    let mut bare = stmt.clone();
    if let Stmt::VarDecl { custom_traits, .. } = &mut bare {
        custom_traits.clear();
    }
    let (name, ty) = match plain_var_decl_name(&bare) {
        Some(name) => (name.clone(), None),
        None => {
            let (name, ty) = typed_var_decl(&bare)?;
            (name, Some(ty))
        }
    };
    if name.starts_with(['@', '%']) {
        return None;
    }
    Some((name, ty, default.clone()))
}

/// The static container of a scalar [`defaulted_scalar_decl`] describes: it
/// holds its default, which `Nil` restores, and checks its type. `None` with
/// no host to make it.
// Cost: O(1).
pub fn defaulted_scalar_cell(
    name: &str,
    ty: Option<&str>,
    default: &crate::ast::Literal,
) -> Option<crate::ast::Literal> {
    crate::ast::host_factory::scalar_cell(&crate::ast::host_factory::ScalarCell {
        shown_name: &format!("${name}"),
        constraint: ty,
        value: default.clone(),
        default: Some(default.clone()),
    })
}

/// The unit-pad container of `stmt`, a `my` scalar with a core type and
/// nothing else (`my Channel $c`), in its static state (see
/// `typed_scalar_cell`). `None` for any other declaration.
// Cost: O(1).
fn typed_scalar_pad_container(stmt: &Stmt) -> Option<(String, crate::ast::Literal)> {
    let (name, ty) = typed_var_decl(stmt)?;
    if name.starts_with(['@', '%']) {
        return None;
    }
    let cell = crate::ast::host_factory::typed_scalar_cell(&name, &ty)?;
    Some((name, cell))
}

/// The name and type of `stmt` when it declares a `my` variable plain but
/// for a core type (`my Int $x`, `my Channel $c`, `my Str @a`, `my Int %h`;
/// not a native element type of an array). `None` for any other declaration.
// Cost: O(t), t = length of the type name, besides the copy of `stmt`.
pub(super) fn typed_var_decl(stmt: &Stmt) -> Option<(String, String)> {
    typed_var_decl_of(stmt, false)
}

/// The name and type of `stmt`, the declaration a bare `BEGIN my T $x = EXPR`
/// makes, when it is plain but for its type (see [`typed_var_decl`]): a
/// native element type of an array counts too (`BEGIN my uint8 @a = ...`),
/// since the `BEGIN` declares the array rather than reaching one the run
/// will make (ADR-20414).
// Cost: O(t), t = length of the type name, besides the copy of `stmt`.
pub fn begin_declared_typed_var(stmt: &Stmt) -> Option<(String, String)> {
    typed_var_decl_of(stmt, true)
}

// Cost: O(t), t = length of the type name, besides the copy of `stmt`.
fn typed_var_decl_of(stmt: &Stmt, declaring: bool) -> Option<(String, String)> {
    // A plain code variable (`my &g`) is a `Callable`-typed container, which
    // holds the type object until something is assigned (ADR-20414).
    if let Some(name) = plain_code_var_decl_name(stmt) {
        return Some((name, "Callable".to_string()));
    }
    let Stmt::VarDecl {
        type_constraint: Some(ty),
        ..
    } = stmt
    else {
        return None;
    };
    // The declaration is plain but for its type: check it as an untyped one.
    let mut untyped = stmt.clone();
    if let Stmt::VarDecl {
        type_constraint, ..
    } = &mut untyped
    {
        *type_constraint = None;
    }
    let name = plain_var_decl_name(&untyped)?.clone();
    // A `:D` scalar holds its nominal type object until the run-time
    // assignment, as on rakudo (`my Int:D $x = 3; BEGIN say $x.raku` says
    // `Int`): a `BEGIN` reaching it starts from a cell of the nominal type.
    // A declaring `BEGIN my Int:D $x = EXPR` keeps its whole check in the
    // replay, so it waits.
    let ty = match ty.strip_suffix(":D") {
        Some(nominal) if !declaring && !name.starts_with(['@', '%']) => nominal,
        _ => ty.as_str(),
    };
    let simple_type = !ty.is_empty()
        && ty
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || matches!(c, ':' | '-' | '_'))
        && !ty.contains(":D")
        && !ty.contains(":U")
        && !ty.ends_with(':');
    let native = ty.starts_with(|c: char| c.is_ascii_lowercase());
    let native_array =
        native && name.starts_with('@') && crate::native_types::is_native_array_element_type(ty);
    if !simple_type || (native && name.starts_with(['@', '%']) && !(declaring && native_array)) {
        return None;
    }
    if crate::known_types::is_known_type_constraint(ty) {
        return Some((name, ty.to_string()));
    }
    // A variable typed by a class the parse composed: a lexical one of an
    // open scope, by its declaration-site key (ADR-0047 D1), or a package
    // of the unit no open scope's lexical class of that name hides.
    if ty.contains("::") {
        return None;
    }
    let lexical = super::begin_scope_vars::scope_lexical_types();
    if let Some((_, key)) = lexical.iter().find(|(known, _)| known == ty) {
        return Some((name, key.clone()));
    }
    (!super::begin_scope_vars::scope_binds_name(ty)
        && crate::compile_time_loader::composed_package(ty))
    .then(|| (name, ty.to_string()))
}

/// Note `use_stmt`, a `use` the loader loaded at parse time and that imports
/// into the scope it stands in, if that is the unit's top level.
// Cost: O(n), n = size of `use_stmt`, at the top level; O(1) elsewhere.
pub(in crate::parser) fn note_parse_time_use(use_stmt: &Stmt) {
    if !super::in_nested_scope()
        && !crate::parser::in_fragment_parse()
        && super::statement_package().is_none()
    {
        UNIT_PARSE_TIME_USES.with(|uses| uses.borrow_mut().push(use_stmt.clone()));
    }
}

/// Import `use_stmt`, a `use` the loader loaded at parse time, now when it
/// stands at the unit's top level (ADR-17558 §7.19). A `use` inside a block
/// keeps its run-time import: its import is lexical to a scope that does not
/// exist yet.
// TODO: import a block-scoped `use` at parse time too, once the block's scope
// exists while it is parsed.
// Cost: O(i) unless it imports, i = the names the `use` imports; the import
// then.
pub(in crate::parser) fn import_unit_use(
    use_stmt: &Stmt,
    own_routines: &std::collections::HashSet<String>,
) -> Result<(), crate::ast::parse_failure::ParseFailure> {
    if super::in_nested_scope()
        || crate::parser::in_fragment_parse()
        || super::statement_package().is_some()
    {
        return Ok(());
    }
    // A routine the unit declared before the `use` (a `proto` an imported
    // `multi` extends) is installed by the unit's run, not yet: importing
    // ahead of it would build the family without it. Such a `use` keeps its
    // import in the run, in order after the declaration.
    // TODO: import it at parse time too once the unit's routines are
    // installed when the parser reaches them (ADR-19959 §2.3).
    // `own_routines` are the names the unit declared before the `use`
    // (`scope_own_routine_names`): an operator the `use` itself registered
    // for the parse is no declaration of the unit's.
    if let Stmt::Use { imports, .. } = use_stmt
        && imports.iter().any(|name| own_routines.contains(name))
    {
        return Ok(());
    }
    crate::compile_time_loader::import_use(use_stmt)
}

/// What became of a unit-level `BEGIN` the parser finished.
#[derive(Clone)]
pub(in crate::parser) enum UnitBegin {
    /// It ran now; the parse keeps in its place only these statements, which
    /// the prologue runs at its position: they write the values it left into
    /// the unit's variables (§7.17).
    Ran(Vec<Stmt>),
    /// A module's `BEGIN` with an effect a cache hit would not replay ran
    /// now: the parse keeps these statements as for [`Self::Ran`] (or, for a
    /// top-level `BEGIN my $x = EXPR`, the declaration holding what it left), beside
    /// the body as written, which a compile from the cached tree runs again
    /// (ADR-21056 A2).
    RanReplayUnsafe(Vec<Stmt>),
    /// A bare `BEGIN my $x = EXPR` ran now: the parse keeps this declaration
    /// of `$x`, a bare `BEGIN` holding the value `EXPR` gave, which the
    /// prologue runs at its position (ADR-18342 D5).
    Declared(Box<Stmt>),
    /// It ran now, in a `Str.AST` unit (ADR-18342): the parse keeps the
    /// phaser, marked with the values it left in the unit's variables.
    RanKept(
        Vec<(String, crate::ast::Literal)>,
        Option<crate::ast::Literal>,
    ),
    /// It died: the unit's compile fails at the `BEGIN` with this message
    /// (the loader keeps the error for the parse's caller).
    Failed(String),
    /// It stays in the parsed tree, for the prologue.
    Kept,
}

thread_local! {
    /// The class [`compose_with_role_bodies`] asks the loader to compose.
    static COMPOSE_WITH_ROLE_BODIES: std::cell::RefCell<Option<Stmt>> =
        const { std::cell::RefCell::new(None) };
}

/// Compose `decl`, a class declaration the parser just closed, now, with the
/// bodies of the roles it does (`runs`), which its compose runs (#20911):
/// rakudo runs a role's body when the class composes it, at the class's
/// closing `}`, over the unit's lexicals in their static state. The loader
/// takes it as it takes a `BEGIN` whose body is `runs`: what the bodies
/// reach must be the unit's pad. `Some` with the replay that binds the
/// unit's variables to the containers the compose ran against (none when
/// it reached none), which goes after the declaration; `None` when the loader did not take it, which
/// leaves the compose (and a compile-time effect) to the unit's run.
// Cost: O(n) besides the loader's run, n = size of `runs`.
pub(in crate::parser) fn compose_with_role_bodies(decl: &Stmt, runs: &[Stmt]) -> Option<Vec<Stmt>> {
    // A block parsed apart from the unit may be parsed again (see
    // [`run_unit_begin_at`]): its class composes with the unit's run.
    if crate::parser::in_block_fragment_parse() {
        return None;
    }
    COMPOSE_WITH_ROLE_BODIES.with(|compose| *compose.borrow_mut() = Some(decl.clone()));
    let outcome = run_unit_begin(runs, false);
    COMPOSE_WITH_ROLE_BODIES.with(|compose| compose.borrow_mut().take());
    let replay = match outcome {
        // (The loader keeps both forms only for a statement-form one.)
        UnitBegin::Ran(replay) | UnitBegin::RanReplayUnsafe(replay) => replay,
        UnitBegin::Failed(message) => {
            crate::trace::trace_log!(
                "begin",
                "a class compose with role bodies failed: {message}"
            );
            return None;
        }
        _ => return None,
    };
    // Only the bindings: a value the bodies end with is not the block's.
    let replay: Vec<Stmt> = replay
        .into_iter()
        .filter(|stmt| matches!(stmt, Stmt::Assign { .. }))
        .collect();
    Some(if replay.is_empty() {
        Vec::new()
    } else {
        vec![Stmt::Phaser {
            spans: None,
            kind: PhaserKind::Begin,
            body: replay,
            condition: None,
            end_index: None,
            bare: false,
            scope: 0,
        }]
    })
}

/// Run the `BEGIN` phaser with `body` (`bare`: written without braces) now,
/// if the loader takes it: one at the unit's top level, or (in a `Str.AST`
/// unit) one nested in a block, a routine or a package body.
// Cost: O(n) besides the loader's run, n = size of `body`.
pub(in crate::parser) fn run_unit_begin(body: &[Stmt], bare: bool) -> UnitBegin {
    run_unit_begin_as(body, bare, false, false)
}

/// [`run_unit_begin`] for a statement-form `BEGIN`, whose phaser can keep
/// its body beside its replay (ADR-21056 A2).
// Cost: as [`run_unit_begin`].
fn run_unit_statement_begin(body: &[Stmt], bare: bool) -> UnitBegin {
    run_unit_begin_as(body, bare, false, true)
}

/// [`run_unit_begin`] for a statement-form `BEGIN` whose body starts at unit
/// offset `at`. In a block nested in the unit and parsed apart from it (a
/// regex code block's body), the parser may parse the block again when it
/// backtracks over the expression around it: the `BEGIN` there runs once,
/// and a later parse of it at the same offset takes what the first one gave
/// (#20166). One at an unknown place stays in the prologue.
// Cost: O(b) besides [`run_unit_begin`], b = such BEGINs the unit ran so far.
pub(in crate::parser) fn run_unit_begin_at(
    body: &[Stmt],
    bare: bool,
    at: Option<usize>,
) -> UnitBegin {
    if !crate::parser::in_block_fragment_parse() {
        return run_unit_statement_begin(body, bare);
    }
    let Some(at) = at else {
        trace_kept(body, true, "a nested block at an unknown place");
        super::note_unit_compile_time_effect();
        return UnitBegin::Kept;
    };
    let ran = BLOCK_FRAGMENT_BEGINS.with(|ran| {
        ran.borrow()
            .iter()
            .find(|(offset, ..)| *offset == at)
            .map(|(_, outcome, replay_returned)| (outcome.clone(), *replay_returned))
    });
    if let Some((outcome, replay_returned)) = ran {
        if matches!(outcome, UnitBegin::Kept) {
            super::note_unit_compile_time_effect();
        }
        NESTED_REPLAY_RETURNED.with(|flag| flag.set(flag.get() || replay_returned));
        return outcome;
    }
    let before = NESTED_REPLAY_RETURNED.with(|flag| flag.replace(false));
    let outcome = run_unit_statement_begin(body, bare);
    let replay_returned = NESTED_REPLAY_RETURNED.with(|flag| {
        let set = flag.get();
        flag.set(before || set);
        set
    });
    BLOCK_FRAGMENT_BEGINS.with(|ran| {
        ran.borrow_mut()
            .push((at, outcome.clone(), replay_returned));
    });
    outcome
}

/// Run the `will begin` phasers of `decl`, a declaration of the variable
/// `var_name` (the compiler's name) at the program's top level, now, in
/// order, when the loader takes each: its body with `$_` bound to the
/// variable's unit-pad container (ADR-20414). Each one that ran leaves, in
/// its place, only the bindings of the unit's variables it reached, which the
/// unit's declaration adopts; the first one the loader refuses keeps itself
/// and every later one for the prologue. `Err` carries the message of one
/// that died: the unit's compile fails at it.
// Cost: O(n) besides the loader's runs, n = size of the phasers.
pub(in crate::parser) fn run_unit_will_begins(
    decl: &Stmt,
    var_name: &str,
    phasers: Vec<(PhaserKind, Vec<Stmt>)>,
) -> Result<Vec<(PhaserKind, Vec<Stmt>)>, String> {
    use crate::ast::Expr;
    let plain = plain_var_decl_name(decl).is_some_and(|name| name == var_name);
    if !plain
        || super::statement_package().is_some()
        || crate::parser::in_fragment_parse()
        || !crate::compile_time_loader::installs_at_parse()
        || !phasers.iter().any(|(kind, _)| *kind == PhaserKind::Begin)
    {
        return Ok(phasers);
    }
    // The variable is in the unit pad from here on, or, in a block or a
    // routine of the program, one of its scope's variables, which the
    // phaser reaches through its parse-time copy as a nested `BEGIN` does.
    if super::in_nested_scope() {
        super::begin_scope_vars::note_scope_statement(decl);
    } else {
        note_unit_var(decl);
    }
    let topic = match var_name.as_bytes().first() {
        Some(b'@') => Expr::ArrayVar(var_name[1..].to_string()),
        Some(b'%') => Expr::HashVar(var_name[1..].to_string()),
        _ => Expr::Var(var_name.to_string()),
    };
    let mut kept = false;
    let mut out = Vec::with_capacity(phasers.len());
    for (kind, body) in phasers {
        if kind != PhaserKind::Begin || kept {
            out.push((kind, body));
            continue;
        }
        let given = vec![Stmt::Given {
            topic: topic.clone(),
            body: body.clone(),
            is_statement_modifier: false,
            with_kind: None,
        }];
        // A nested one's run notes a replay for its block's statement, which
        // a phaser of the declaration does not return.
        let nested_returned = NESTED_REPLAY_RETURNED.with(std::cell::Cell::get);
        let outcome = run_unit_begin(&given, false);
        NESTED_REPLAY_RETURNED.with(|flag| flag.set(nested_returned));
        match outcome {
            // (The loader keeps both forms only for a statement-form one.)
            UnitBegin::Ran(mut replay) | UnitBegin::RanReplayUnsafe(mut replay) => {
                REPLAY_RETURNED.with(|flag| flag.set(false));
                // A nested one's replay ends with the value its block gave,
                // which the phaser's caller does not use.
                if matches!(
                    replay.last(),
                    Some(Stmt::Expr(Expr::Literal(_) | Expr::Host(_)))
                ) {
                    replay.pop();
                }
                if !replay.is_empty() {
                    out.push((kind, replay));
                }
            }
            UnitBegin::Failed(message) => return Err(message),
            UnitBegin::Kept | UnitBegin::Declared(_) | UnitBegin::RanKept(..) => {
                kept = true;
                out.push((kind, body));
            }
        }
    }
    Ok(out)
}

/// What became of a value-form `BEGIN` (`my $x = BEGIN f()`) the parser
/// finished at the program's top level.
pub(in crate::parser) enum UnitBeginValue {
    /// It ran now: the parse puts this expression in its place, the value it
    /// gave, after the bindings of the unit's variables it reached
    /// (ADR-20414).
    Ran(crate::ast::Expr),
    /// It died: the unit's compile fails at the `BEGIN` with this message.
    Failed(String),
    /// It stays in the parsed tree, for the prologue.
    Kept,
}

/// Run the value-form `BEGIN` with `body` (`bare`: written without braces)
/// now, if it stands in the program or a module and the loader takes it, as
/// rakudo runs it when its parser reaches it (ADR-20414). Its value is a
/// compile-time constant in the expression's place.
// Cost: O(n) besides the loader's run, n = size of `body`.
pub(in crate::parser) fn run_unit_begin_value(body: &[Stmt], bare: bool) -> UnitBeginValue {
    use crate::ast::Expr;
    // Only the program's and a module's own parse run one now (ADR-21056
    // M1); a body that ends with one of the unit's variables hands out its
    // container (ADR-19885), and a bare
    // declaration declares into the unit, which the statement form handles.
    // The unit-pad container of such a variable is that container, which the
    // unit adopts; one the pad does not hold keeps the `BEGIN` in the
    // prologue.
    let tail_var = match body
        .iter()
        .rev()
        .find(|stmt| !matches!(stmt, Stmt::SetLine(..)))
    {
        Some(Stmt::Expr(Expr::Var(name))) => Some(name.clone()),
        Some(Stmt::Expr(Expr::ArrayVar(name))) => Some(format!("@{name}")),
        Some(Stmt::Expr(Expr::HashVar(name))) => Some(format!("%{name}")),
        _ => None,
    };
    let nested = super::in_nested_scope() || super::statement_package().is_some();
    // A nested one that ends with a variable of a scope around it hands out
    // that variable's parse-time copy, its static container, as rakudo hands
    // out the static lexpad entry (`sub f { my $x; BEGIN { $x } }` gives a
    // `Scalar` that every call of `f` shares). Any other variable a nested
    // one ends with is not modelled.
    let scope_container = nested
        && tail_var
            .as_ref()
            .is_some_and(|name| super::begin_scope_vars::scope_static_container_var(name));
    // A `unit module` / `unit package` body is the unit's top level: its own
    // top-level variables are in `UNIT_VARS` (`note_unit_var`), whose pad
    // container the replay binds, as for a unit without `unit` (#21466).
    // Only a scope or a package block around the `BEGIN` makes a variable
    // one the pad does not model.
    let var_nested = super::in_nested_scope()
        || (super::statement_package().is_some() && !super::in_unit_module_body());
    let hands_out_var = !scope_container
        && tail_var.as_ref().is_some_and(|name| {
            var_nested || !UNIT_VARS.with(|vars| vars.borrow().iter().any(|(var, _)| var == name))
        });
    let declares = bare && crate::ast::prefix_phaser_decls::sole_declaration(body).is_some();
    if !crate::compile_time_loader::runs_value_begins_at_parse() || hands_out_var || declares {
        trace_kept(body, nested, "a BEGIN value the loader does not run");
        super::note_unit_compile_time_effect();
        return UnitBeginValue::Kept;
    }
    match run_unit_begin_as(body, bare, true, false) {
        UnitBegin::Ran(replay) => {
            UnitBeginValue::Ran(value_replay(replay, tail_var.as_deref(), scope_container))
        }
        // A module's that a cache hit would not replay keeps its body as
        // written beside the replay (ADR-21056 A2), in the expression's
        // place.
        UnitBegin::RanReplayUnsafe(replay) => {
            let replay = match value_replay(replay, tail_var.as_deref(), scope_container) {
                Expr::PhaserExpr { body, .. } => body,
                value => vec![Stmt::Expr(value)],
            };
            UnitBeginValue::Ran(Expr::PhaserExpr {
                kind: PhaserKind::Begin,
                body: vec![Stmt::BeginRanAtParse {
                    body: body.to_vec(),
                    replay: Some(replay),
                }],
            })
        }
        UnitBegin::Failed(message) => UnitBeginValue::Failed(message),
        UnitBegin::Kept => UnitBeginValue::Kept,
        // Neither is produced for a value: it declares nothing, and only the
        // program's parse runs one.
        UnitBegin::Declared(_) | UnitBegin::RanKept(..) => {
            unreachable!("a value-form BEGIN neither declares nor runs in a Str.AST unit")
        }
    }
}

/// The expression a value-position `BEGIN` that ran at parse time leaves in
/// its place: its value, or, after bindings of the variables it reached, a
/// `BEGIN` of those bindings and the value (`replay` is what the run left).
/// `tail_var` is the variable its body ends with, whose container is the
/// value; `scope_container`, whether that is a scope variable's copy.
// Cost: O(r), r = statements of `replay`.
fn value_replay(
    mut replay: Vec<Stmt>,
    tail_var: Option<&str>,
    scope_container: bool,
) -> crate::ast::Expr {
    use crate::ast::Expr;
    // The unit variable it ends with: its pad container, which the
    // replay binds, is the value.
    if let Some(name) = tail_var
        && let Some(container) = replay.iter().find_map(|stmt| match stmt {
            Stmt::Assign {
                name: bound,
                expr,
                op: crate::ast::AssignOp::Bind,
                ..
            } if bound == name => expr.constant_literal(),
            _ => None,
        })
    {
        if matches!(
            replay.last(),
            Some(Stmt::Expr(Expr::Literal(_) | Expr::Host(_)))
        ) {
            replay.pop();
        }
        // A scope variable's copy is the value itself: the site is
        // where the scope runs, whose own variable is a fresh clone
        // of that static container, not the container.
        if scope_container {
            replay.push(Stmt::Expr(container.into_expr()));
            return Expr::PhaserExpr {
                kind: PhaserKind::Begin,
                body: replay,
            };
        }
        // After the bindings the variable is that container, which
        // the replay hands out as a BEGIN ending with it does
        // (ADR-19885).
        let tail = match name.as_bytes().first() {
            Some(b'@') => Expr::ArrayVar(name[1..].to_string()),
            Some(b'%') => Expr::HashVar(name[1..].to_string()),
            _ => Expr::Var(name.to_string()),
        };
        replay.push(Stmt::Expr(tail));
        return Expr::PhaserExpr {
            kind: PhaserKind::Begin,
            body: replay,
        };
    }
    let value = match replay.last() {
        Some(Stmt::Expr(Expr::Literal(_) | Expr::Host(_))) => match replay.pop() {
            Some(Stmt::Expr(value)) => value,
            _ => unreachable!("matched a literal statement"),
        },
        _ => Expr::Literal(crate::ast::Literal::NIL),
    };
    // A routine it gives is the object it made, which the RakuAST
    // conversion carries as it is.
    if let Some(value) = value.constant_literal() {
        crate::rakuast::model_hooks::note_begin_left(&value);
    }
    if replay.is_empty() {
        return value;
    }
    // The bindings run where it stood, then hand out the value: a
    // `BEGIN` of bindings and a literal, which is no prologue effect
    // (`prologue_effects::is_replay`).
    replay.push(Stmt::Expr(value));
    Expr::PhaserExpr {
        kind: PhaserKind::Begin,
        body: replay,
    }
}

// Cost: O(n) besides the loader's run, n = size of `body`.
fn run_unit_begin_as(body: &[Stmt], bare: bool, as_value: bool, both_forms: bool) -> UnitBegin {
    if DOC_PHASER_PARSE.with(std::cell::Cell::get) {
        return UnitBegin::Kept;
    }
    // The parse that rebuilds the unit's tree for `$*CU` from its source
    // (`slang_replay::replayed_compunit`) runs nothing: the unit's own parse
    // already ran or kept each `BEGIN`, and the tree holds it as written.
    if crate::slang_replay::replaying() {
        return UnitBegin::Kept;
    }
    // A `BEGIN` in a block, a routine or a package body is a candidate too:
    // the loader runs one only in a `Str.AST` unit (ADR-18342 slice 4).
    let nested = super::in_nested_scope() || super::statement_package().is_some();
    // A fragment is the unit's only when it is a block nested in it, whose
    // statement-form `BEGIN`s run once ([`run_unit_begin_at`]).
    let candidate = !UNIT_PROLOGUE_EFFECT_SEEN.with(std::cell::Cell::get)
        && (!crate::parser::in_fragment_parse()
            || (crate::parser::in_block_fragment_parse() && !as_value));
    if !candidate {
        trace_kept(body, nested, "a prologue effect precedes it");
        super::note_unit_compile_time_effect();
        return UnitBegin::Kept;
    }
    // `BEGIN sub foo { ... }` declares a routine of the scope around it.
    if bare
        && matches!(
            crate::ast::prefix_phaser_decls::sole_declaration(body),
            Some(Stmt::SubDecl { .. })
        )
    {
        trace_kept(body, nested, "it declares a routine");
        super::note_unit_compile_time_effect();
        return UnitBegin::Kept;
    }
    // It runs before the unit is finished, so its `use trace` hooks get their
    // numbers now; the parsed tree keeps its offsets for the unit's own
    // numbering in case the loader leaves it.
    let mut begin = Stmt::Phaser {
        spans: None,
        kind: PhaserKind::Begin,
        body: body.to_vec(),
        condition: None,
        end_index: None,
        bare,
        scope: 0,
    };
    crate::parser::stmt::trace::number_statements_so_far(&mut begin);
    let uses = UNIT_PARSE_TIME_USES.with(|uses| uses.borrow().clone());
    let vars = UNIT_VARS.with(|vars| vars.borrow().clone());
    let scope_vars = if nested {
        super::begin_scope_vars::scope_vars_snapshot(&vars)
    } else {
        Vec::new()
    };
    // The unit's top-level routines a parse-time install can take: one the
    // `BEGIN` calls is installed ahead of it (ADR-20166 slice 4), a nested
    // one's too, unless a scope around it binds the name (ADR-20414).
    let subs: Vec<(crate::symbol::Symbol, Stmt)> = UNIT_SUB_NAMES.with(|subs| {
        subs.borrow()
            .iter()
            .filter_map(|(name, decl)| decl.as_ref().map(|decl| (*name, (**decl).clone())))
            .collect()
    });
    let (inner_names, inner_symbols, scope_subs, scope_tokens) = if nested {
        (
            super::begin_scope_vars::inner_scope_names(),
            super::inner_scope_symbols(),
            super::begin_scope_subs::scope_subs_snapshot(),
            super::begin_scope_subs::scope_tokens(),
        )
    } else {
        (Vec::new(), Vec::new(), Vec::new(), Vec::new())
    };
    let scope_multis = super::begin_scope_multis::scope_multis_snapshot();
    let scope_operators = super::begin_scope_multis::scope_operator_names();
    let scope_protos = super::begin_scope_multis::scope_proto_sites();
    let scope_pragmas = if nested {
        super::begin_scope_vars::inner_scope_pragmas()
    } else {
        Vec::new()
    };
    let lexical_types = super::begin_scope_vars::scope_lexical_types();
    let lexical_enum_values = super::begin_scope_enums::scope_lexical_enum_values();
    let compose = COMPOSE_WITH_ROLE_BODIES.with(|compose| compose.borrow_mut().take());
    let unit = crate::compile_time_loader::UnitAtParse {
        // Code the run parses itself has lines of its own.
        line: BEGIN_LINE.with(std::cell::Cell::take),
        uses: &uses,
        vars: &vars,
        nested,
        wants_value: as_value,
        both_forms,
        scope_vars: &scope_vars,
        subs: &subs,
        inner_names: &inner_names,
        inner_symbols: &inner_symbols,
        scope_tokens: &scope_tokens,
        scope_pragmas: &scope_pragmas,
        scope_subs: &scope_subs,
        scope_multis: &scope_multis,
        scope_protos: &scope_protos,
        scope_operators: &scope_operators,
        lexical_types: &lexical_types,
        lexical_enum_values: &lexical_enum_values,
        no_strict: super::begin_strict::no_strict_in_effect(),
        compose: compose.as_ref(),
        // Code the run parses itself is no argument of the trait.
        trait_target: TRAIT_TARGET.with(std::cell::RefCell::take),
    };
    match crate::compile_time_loader::run_begin(&begin, &unit) {
        crate::compile_time_loader::BeginOutcome::Ran(left, value, replay_unsafe) => {
            // A nested one wrote into copies of the variables of the scopes
            // around it, which a later `BEGIN` there starts from; the rest
            // are the unit's.
            // A nested `BEGIN my $x = EXPR` declares `$x` in its own scope:
            // that variable is neither an enclosing scope's nor the unit's.
            let declared = if nested && bare {
                super::begin_declares::declared_names(body)
            } else {
                Vec::new()
            };
            let mut unit_reached = Vec::new();
            if nested {
                let (inner, unit_left): (Vec<_>, Vec<_>) = left
                    .iter()
                    .filter(|(name, _)| !declared.contains(name))
                    .cloned()
                    .partition(|(name, _)| inner_names.iter().any(|inner| inner == name));
                super::begin_scope_vars::note_scope_left_values(&inner);
                note_left_values(&unit_left);
                unit_reached = unit_left;
                // A scope variable it reached is bound to its static pad
                // container ahead of the declaration too: a closure the
                // declaration holds captured it, and a later entry of the
                // scope starts from it (ADR-20690 option A). A `:D` one is
                // not (its initializer overwrites it).
                unit_reached.extend(
                    inner
                        .into_iter()
                        .filter(|(name, _)| !super::begin_scope_vars::definite_scope_var(name)),
                );
            } else {
                note_left_values(&left);
            }
            // `BEGIN my $x = EXPR` declares `$x` in the unit: the prologue
            // declares it with the value `EXPR` gave (ADR-18342 D5).
            // A scalar it declares with no initializer holds its default,
            // which the run left nowhere (`BEGIN my $x`): `Any`, or a typed
            // one's type object (`BEGIN my Int $x`).
            let mut left = left;
            if bare
                && let [
                    decl @ Stmt::VarDecl {
                        name,
                        has_initializer: false,
                        ..
                    },
                ] = body
                && !name.starts_with(['@', '%', '&'])
                && !left.iter().any(|(var, _)| var == name)
            {
                let ty =
                    begin_declared_typed_var(decl).map_or_else(|| "Any".to_string(), |(_, ty)| ty);
                left.push((
                    name.clone(),
                    crate::ast::Literal::package(crate::symbol::Symbol::intern(&ty)),
                ));
            }
            if !as_value
                && nested
                && !declared.is_empty()
                && super::begin_declares::note_scope_declared_var(body, &left)
            {
                NESTED_REPLAY_RETURNED.with(|flag| flag.set(true));
                let replay = super::begin_declares::declared_replay(&begin, &left, &unit_reached);
                // A module's that a cache hit would not replay keeps its
                // declaration as written beside this one (ADR-21056 A2).
                if replay_unsafe && let Stmt::Phaser { body, .. } = replay {
                    return UnitBegin::RanReplayUnsafe(body);
                }
                return UnitBegin::Declared(Box::new(replay));
            }
            if !as_value && !nested && super::begin_declares::note_declared_var(body, bare, &left) {
                REPLAY_RETURNED.with(|flag| flag.set(true));
                let declared = super::begin_declares::declared_var_names(body);
                let reached: Vec<_> = left
                    .iter()
                    .filter(|(name, _)| !declared.contains(name))
                    .cloned()
                    .collect();
                let mut replay = super::begin_declares::declared_replay(&begin, &left, &reached);
                // A native variable is zero again after the `BEGIN`, whose own
                // value (an `EVAL`'s that ends in it) is what it stored.
                if bare
                    && let [
                        Stmt::VarDecl {
                            type_constraint: Some(ty),
                            expr: stored @ crate::ast::Expr::Literal(_),
                            ..
                        },
                    ] = body
                    && crate::native_types::is_native_type_name(ty)
                    && let Stmt::Phaser { body, .. } = &mut replay
                {
                    body.push(Stmt::Expr(stored.clone()));
                }
                // A module's that a cache hit would not replay keeps its
                // declaration as written beside this one (ADR-21056 A2).
                if replay_unsafe && let Stmt::Phaser { body, .. } = replay {
                    return UnitBegin::RanReplayUnsafe(body);
                }
                return UnitBegin::Declared(Box::new(replay));
            }
            // The unit adopts its pad (ADR-20166 §2.2): each variable the
            // `BEGIN` reached is bound to the container it ran against, so
            // a closure it made over the variable sees the program's writes.
            // A `:D` scalar of a scope around it is not: its declaration's
            // initializer overwrites what the run left in it.
            let mut replay: Vec<Stmt> = left
                .iter()
                .filter(|(name, _)| {
                    !(nested
                        && inner_names.iter().any(|inner| inner == name)
                        && super::begin_scope_vars::definite_scope_var(name))
                })
                .map(|(name, value)| Stmt::Assign {
                    name: name.clone(),
                    expr: value.clone().into_expr(),
                    op: crate::ast::AssignOp::Bind,
                    target_is_sigilless: false,
                })
                .collect();
            // A nested one that ends its block is the block's value.
            if let Some(value) = value {
                replay.push(Stmt::Expr(value.into_expr()));
            }
            if (!replay.is_empty() || replay_unsafe) && !as_value {
                if nested {
                    NESTED_REPLAY_RETURNED.with(|flag| flag.set(true));
                } else if replay_unsafe || !Stmt::is_begin_bind_replay(&replay) {
                    // (One of bindings alone says it is a replay itself.)
                    REPLAY_RETURNED.with(|flag| flag.set(true));
                }
            }
            if replay_unsafe {
                return UnitBegin::RanReplayUnsafe(replay);
            }
            UnitBegin::Ran(replay)
        }
        crate::compile_time_loader::BeginOutcome::RanKept(mut left, value) => {
            // What it wrote to a parameter is not kept: the call binds it.
            left.retain(|(name, _)| {
                !scope_vars.iter().any(|(var, reach)| {
                    var == name && matches!(reach, super::begin_scope_vars::ScopeVarReach::Param(_))
                })
            });
            // A nested one wrote into the variables of the scopes around it;
            // those of the unit's top level are also its unit-level copies.
            if nested {
                note_left_values(&super::begin_scope_vars::note_scope_left_values(&left));
            } else {
                note_left_values(&left);
            }
            super::begin_declares::note_declared_var(body, bare, &left);
            // A `:D` scalar of a scope around it keeps no value: its
            // declaration's initializer overwrites what the run left in it,
            // which a later `BEGIN` of the scope still sees (noted above).
            if nested {
                left.retain(|(name, _)| {
                    !(inner_names.iter().any(|inner| inner == name)
                        && super::begin_scope_vars::definite_scope_var(name))
                });
            }
            UnitBegin::RanKept(left, value)
        }
        crate::compile_time_loader::BeginOutcome::Failed(error) => {
            let message = error.message.to_string();
            crate::compile_time_loader::note_failure(error);
            UnitBegin::Failed(message)
        }
        crate::compile_time_loader::BeginOutcome::NotTaken => {
            trace_kept(body, nested, "the loader did not take it");
            super::note_unit_compile_time_effect();
            UnitBegin::Kept
        }
    }
}

/// The unit's top-level `sub` declarations, by name (see [`UNIT_SUB_NAMES`]).
pub(in crate::parser) type UnitSubs = Vec<(crate::symbol::Symbol, Option<Box<Stmt>>)>;

/// Note `stmt`, a finished statement of the unit's top level, when it is a
/// plain `sub` declaration outside any package: parse-time code may need it
/// installed later ([`install_unit_sub_for`]).
// Cost: O(s) for such a declaration, s = the unit's subs so far, plus the copy
// of the declaration; O(1) otherwise.
pub(in crate::parser) fn note_unit_sub(stmt: &Stmt) {
    let Stmt::SubDecl {
        name,
        multi: false,
        name_expr: None,
        ..
    } = stmt
    else {
        return;
    };
    if crate::parser::in_fragment_parse() || super::statement_package().is_some() {
        return;
    }
    let spans_of = |decl: &Stmt| match decl {
        Stmt::SubDecl {
            spans: Some(spans), ..
        } => Some((spans.name.from, spans.name.to)),
        _ => None,
    };
    UNIT_SUB_NAMES.with(|subs| {
        let mut subs = subs.borrow_mut();
        match subs.iter_mut().find(|(known, _)| known == name) {
            // The same declaration again (the statement list is parsed again
            // after a backtrack): keep it.
            Some((_, Some(decl)))
                if spans_of(decl).is_some() && spans_of(decl) == spans_of(stmt) => {}
            // A second declaration (a forward stub and its completion) is not
            // one the loader installs (ADR-20414 A2).
            Some((_, decl)) => {
                if decl.take().is_some() {
                    UNIT_PAD_UNMODELLED.with(|flag| flag.set(true));
                }
            }
            None => subs.push((*name, Some(Box::new(stmt.clone())))),
        }
    });
}

/// Install the unit's top-level `sub` `name` now, for parse-time code that
/// needs it (`use M &name`), when the loader can install it ahead of the
/// unit's frame (ADR-19959 slice 1). Whether `&name` now names it.
// Cost: O(s), s = the unit's subs so far, plus the loader's install.
pub(in crate::parser) fn install_unit_sub_for(name: &str) -> bool {
    let decl = UNIT_SUB_NAMES.with(|subs| {
        let mut subs = subs.borrow_mut();
        subs.iter_mut()
            .find(|(known, _)| known.resolve() == name)
            .and_then(|(_, decl)| decl.take())
    });
    decl.is_some_and(|decl| crate::compile_time_loader::install_sub(&decl))
}

/// The value a parse-time `BEGIN` left in the unit's top-level variable
/// `name` (the compiler's name), when one did (ADR-18342 D5): what a
/// compile-time construct after it reads, such as `class ::($name)`.
// Cost: O(v), v = the unit's variables.
pub fn begin_time_value(name: &str) -> Option<crate::ast::Literal> {
    UNIT_VARS.with(|vars| {
        vars.borrow()
            .iter()
            .rev()
            .find(|(var, _)| var == name)
            .and_then(|(_, value)| value.as_ref().map(crate::ast::Literal::deref_container))
    })
}

/// Record what a parse-time `BEGIN` left in the unit's variables, so a later
/// one starts from it (§7.17).
// Cost: O(v * l), v = the unit's variables, l = the values left.
fn note_left_values(left: &[(String, crate::ast::Literal)]) {
    for (_, value) in left {
        crate::rakuast::model_hooks::note_begin_left(value);
    }
    UNIT_VARS.with(|vars| {
        for (var, value) in vars.borrow_mut().iter_mut() {
            if let Some((_, left)) = left.iter().find(|(name, _)| name == var) {
                *value = Some(left.clone());
            }
        }
    });
}

/// Note the prologue effects of `stmt`, a finished statement of the unit's top
/// level (see [`UNIT_PROLOGUE_EFFECT_SEEN`]).
// Cost: O(n), n = size of `stmt`, until the first effect; O(1) after it.
pub(in crate::parser) fn note_unit_prologue_effects_of(stmt: &Stmt) {
    note_unit_var(stmt);
    note_unit_declared_vars(stmt);
    note_unit_pad_declarations(stmt);
    super::begin_package_ours::note_unit_package_ours(stmt);
    if matches!(
        stmt,
        Stmt::SubDecl { .. }
            | Stmt::ProtoDecl { .. }
            | Stmt::TokenDecl { .. }
            | Stmt::RuleDecl { .. }
            | Stmt::Package { .. }
            | Stmt::EnumDecl { .. }
            | Stmt::ClassDecl { .. }
            | Stmt::RoleDecl { .. }
            | Stmt::SubsetDecl { .. }
    ) {
        UNIT_DECLARED_SYMBOLS.with(|declared| declared.set(true));
    }
    // The replay of a parse-time `BEGIN` (a `BEGIN` of plain assignments)
    // is not one. A `BEGIN` of bindings alone says so itself (see
    // `prologue_effects`), and leaves the flag to the declaration a declaring
    // one's replay holds after it (`begin_declares::declared_replay`).
    let bind_replay = matches!(
        stmt,
        Stmt::Phaser { kind: PhaserKind::Begin, body, .. } if Stmt::is_begin_bind_replay(body)
    );
    if !bind_replay
        && REPLAY_RETURNED.with(|flag| flag.replace(false))
        && matches!(
            stmt,
            Stmt::Phaser {
                kind: PhaserKind::Begin,
                ..
            }
        )
    {
        return;
    }
    let skip_begins = NESTED_REPLAY_RETURNED.with(|flag| flag.replace(false));
    if !UNIT_PROLOGUE_EFFECT_SEEN.with(std::cell::Cell::get)
        && super::prologue_effects::has_prologue_effect(stmt, skip_begins)
    {
        UNIT_PROLOGUE_EFFECT_SEEN.with(|seen| seen.set(true));
        trace_prologue_effect(stmt);
    }
}

/// Note the user traits of a type whose body starts here: they run in the
/// prologue, ahead of the body, so no `BEGIN` of the body may run now (#23411).
/// A lowercase parent that names no type is a trait.
// Cost: O(t + p), t = `custom`, p = `parents`.
pub(in crate::parser) fn note_type_traits<'a>(
    custom: &[(String, Option<crate::ast::Expr>)],
    mut parents: impl Iterator<Item = &'a String>,
) {
    let user = |name: &str| {
        name.starts_with(|c: char| c.is_lowercase())
            && !matches!(
                name,
                "array_type"
                    | "ctype"
                    | "export"
                    | "hidden"
                    | "implementation-detail"
                    | "nativesize"
                    | "repr"
                    | "rw"
                    | "unsigned"
            )
            && !super::is_user_declared_type(name)
    };
    if custom.iter().any(|(name, _)| user(name)) || parents.any(|parent| user(parent)) {
        UNIT_PROLOGUE_EFFECT_SEEN.with(|seen| seen.set(true));
    }
}

/// Both "effect seen" flags of the unit (`UNIT_BEGIN_SEEN` and
/// [`UNIT_PROLOGUE_EFFECT_SEEN`]), cleared, to save around a nested parse that
/// resets them ([`restore_unit_effects_seen`]).
// Cost: O(1).
pub(in crate::parser) fn take_unit_effects_seen() -> (bool, bool) {
    (
        super::UNIT_BEGIN_SEEN.with(|seen| seen.replace(false)),
        UNIT_PROLOGUE_EFFECT_SEEN.with(|seen| seen.replace(false)),
    )
}

/// Put back what [`take_unit_effects_seen`] returned.
// Cost: O(1).
pub(in crate::parser) fn restore_unit_effects_seen((begin, prologue): (bool, bool)) {
    super::UNIT_BEGIN_SEEN.with(|seen| seen.set(begin));
    UNIT_PROLOGUE_EFFECT_SEEN.with(|seen| seen.set(prologue));
}

/// The unit's parse-time `use`s so far ([`UNIT_PARSE_TIME_USES`]), cleared,
/// to save around a nested parse that resets them
/// ([`restore_parse_time_uses`]).
// Cost: O(1).
pub(in crate::parser) fn take_parse_time_uses() -> ParseTimeUnitState {
    (
        UNIT_PARSE_TIME_USES.with(|uses| std::mem::take(&mut *uses.borrow_mut())),
        UNIT_VARS.with(|vars| std::mem::take(&mut *vars.borrow_mut())),
        UNIT_SUB_NAMES.with(|names| std::mem::take(&mut *names.borrow_mut())),
        UNIT_DECLARED_VARS.with(|vars| std::mem::take(&mut *vars.borrow_mut())),
        UNIT_DECLARED_SYMBOLS.with(|declared| declared.replace(false)),
        UNIT_PAD_UNMODELLED.with(|flag| flag.replace(false)),
        UNIT_DECLARED_TYPES.with(|types| std::mem::take(&mut *types.borrow_mut())),
        UNIT_REQUIRE_STUBS.with(|stubs| std::mem::take(&mut *stubs.borrow_mut())),
        UNIT_OUR_VARS.with(|ours| std::mem::take(&mut *ours.borrow_mut())),
        UNIT_CONSTANTS.with(|consts| std::mem::take(&mut *consts.borrow_mut())),
        UNIT_TOKENS.with(|tokens| std::mem::take(&mut *tokens.borrow_mut())),
        super::begin_package_ours::take_unit_package_ours(),
    )
}

/// What the unit has declared and imported so far, for
/// [`crate::parser::unit_state::suspend`]: the same state
/// [`take_parse_time_uses`] saves.
// Cost: O(1).
pub(super) fn suspend_unit_declarations(unit: &mut crate::parser::unit_state::SuspendedUnit) {
    unit.take(&UNIT_PARSE_TIME_USES, Vec::new());
    unit.take(&UNIT_VARS, Vec::new());
    unit.take(&UNIT_SUB_NAMES, Vec::new());
    unit.take(&UNIT_DECLARED_VARS, Default::default());
    unit.take_cell(&UNIT_DECLARED_SYMBOLS, false);
    unit.take_cell(&UNIT_PAD_UNMODELLED, false);
    unit.take(&UNIT_DECLARED_TYPES, Vec::new());
    unit.take(&UNIT_REQUIRE_STUBS, Vec::new());
    unit.take(&UNIT_OUR_VARS, Vec::new());
    unit.take(&UNIT_CONSTANTS, Vec::new());
    unit.take(&UNIT_TOKENS, Vec::new());
    unit.take_cell(&DOC_PHASER_PARSE, false);
    super::begin_package_ours::suspend_unit_state(unit);
}

/// What [`take_parse_time_uses`] saves.
pub(in crate::parser) type ParseTimeUnitState = (
    Vec<Stmt>,
    UnitVars,
    UnitSubs,
    UnitDeclaredVars,
    bool,
    bool,
    Vec<String>,
    Vec<String>,
    Vec<String>,
    Vec<String>,
    Vec<String>,
    super::begin_package_ours::UnitPackageOurs,
);

/// Put back what [`take_parse_time_uses`] returned.
// Cost: O(1).
pub(in crate::parser) fn restore_parse_time_uses(
    (
        uses,
        vars,
        sub_names,
        declared,
        declared_symbols,
        unmodelled,
        types,
        stubs,
        ours,
        consts,
        tokens,
        package_ours,
    ): ParseTimeUnitState,
) {
    super::begin_package_ours::restore_unit_package_ours(package_ours);
    UNIT_CONSTANTS.with(|saved| *saved.borrow_mut() = consts);
    UNIT_TOKENS.with(|saved| *saved.borrow_mut() = tokens);
    UNIT_OUR_VARS.with(|saved| *saved.borrow_mut() = ours);
    UNIT_REQUIRE_STUBS.with(|saved| *saved.borrow_mut() = stubs);
    UNIT_PAD_UNMODELLED.with(|saved| saved.set(unmodelled));
    UNIT_DECLARED_TYPES.with(|saved| *saved.borrow_mut() = types);
    UNIT_DECLARED_SYMBOLS.with(|saved| saved.set(declared_symbols));
    UNIT_PARSE_TIME_USES.with(|saved| *saved.borrow_mut() = uses);
    UNIT_VARS.with(|saved| *saved.borrow_mut() = vars);
    UNIT_SUB_NAMES.with(|saved| *saved.borrow_mut() = sub_names);
    UNIT_DECLARED_VARS.with(|saved| *saved.borrow_mut() = declared);
}

/// Put back `saved`, the unit's parse-time state before a block nested in it
/// was parsed apart from it, keeping what the block's `BEGIN`s left in the
/// unit's variables it already had (#20166).
// Cost: O(v^2), v = the unit's variables.
pub(in crate::parser) fn restore_unit_state_keeping_begin_values(mut saved: ParseTimeUnitState) {
    let now = UNIT_VARS.with(|vars| vars.borrow().clone());
    for (name, value) in saved.1.iter_mut() {
        if let Some((_, left)) = now.iter().find(|(var, _)| var == name) {
            *value = left.clone();
        }
    }
    restore_parse_time_uses(saved);
}

/// The unit's parse-time `use` statements so far ([`UNIT_PARSE_TIME_USES`]).
// Cost: O(u), u = those statements.
pub(in crate::parser) fn unit_parse_time_uses() -> Vec<Stmt> {
    UNIT_PARSE_TIME_USES.with(|uses| uses.borrow().clone())
}
