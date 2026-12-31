use super::*;

/// Note `use fatal` (`on`) or `no fatal` for the rest of the current scope.
// Cost: O(1).
pub fn set_fatal_pragma(on: bool) {
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            current.fatal_pragma = on;
        }
    });
}

/// Whether `use fatal` is in effect where the parse stands.
// Cost: O(1).
pub fn fatal_pragma() -> bool {
    SCOPES.with(|s| s.borrow().last().is_some_and(|scope| scope.fatal_pragma))
}

pub fn set_attributes_pragma(smiley: &str) {
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            current.attributes_pragma = smiley.to_string();
        }
    });
}

pub fn current_attributes_pragma() -> String {
    SCOPES.with(|s| {
        s.borrow()
            .last()
            .map(|scope| scope.attributes_pragma.clone())
            .unwrap_or_default()
    })
}

/// Note the smiley of `use variables :D/:U/:_` for the rest of the scope.
// Cost: O(1).
pub fn set_variables_pragma(smiley: &str) {
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            current.variables_pragma = smiley.to_string();
        }
    });
}

/// The smiley `use variables` gives an unsmileyed type here, or "".
// Cost: O(1).
pub fn current_variables_pragma() -> String {
    SCOPES.with(|s| {
        s.borrow()
            .last()
            .map(|scope| scope.variables_pragma.clone())
            .unwrap_or_default()
    })
}

/// Note `use nqp` (or `no nqp`) for the rest of the scope.
// Cost: O(1).
pub fn set_nqp_pragma(on: bool) {
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            current.nqp_pragma = on;
        }
    });
}

/// Whether `use nqp` is in effect.
// Cost: O(1).
pub fn nqp_pragma() -> bool {
    SCOPES.with(|s| s.borrow().last().is_some_and(|scope| scope.nqp_pragma))
}

/// Whether `use MODULE` allows `augment`.
// Cost: O(1).
pub fn allows_augment(module: &str) -> bool {
    matches!(module, "MONKEY-TYPING" | "MONKEY")
}

/// Note `use MONKEY-TYPING` (or `no MONKEY-TYPING`) for the rest of the scope.
// Cost: O(1).
pub fn set_monkey_typing_pragma(on: bool) {
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            current.monkey_typing_pragma = on;
        }
    });
}

/// Whether `use MONKEY-TYPING` is in effect.
// Cost: O(1).
pub fn monkey_typing_pragma() -> bool {
    SCOPES.with(|s| {
        s.borrow()
            .last()
            .is_some_and(|scope| scope.monkey_typing_pragma)
    })
}

/// Note `use isms` (or `no isms`) for Perl 5 words for the rest of the scope.
// Cost: O(1).
pub fn set_perl5_isms(on: bool) {
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            current.perl5_isms = on;
        }
    });
}

/// Whether `use isms` allows Perl 5's calls without arguments.
// Cost: O(1).
pub fn perl5_isms() -> bool {
    SCOPES.with(|s| s.borrow().last().is_some_and(|scope| scope.perl5_isms))
}

/// Register the type a routine's signature captures (`::T`) in its body.
// Cost: O(1).
pub fn register_type_capture(name: &str) {
    register_user_type_verbatim(name);
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            current.type_captures.push(name.to_string());
        }
    });
}

/// Whether `name` is a type capture of a routine around the parse position.
// Cost: O(d + c), d = nested scopes, c = their captures.
pub fn is_routine_type_capture(name: &str) -> bool {
    SCOPES.with(|s| {
        s.borrow()
            .iter()
            .any(|scope| scope.type_captures.iter().any(|n| n == name))
    })
}

/// Set operator sub names to pre-register after scope reset (for EVAL).
pub fn set_eval_operator_preseed(names: Vec<String>) {
    EVAL_OPERATOR_PRESEED.with(|preseed| {
        *preseed.borrow_mut() = names;
    });
}

/// What the operators declared around an `EVAL` declare about their grouping.
#[derive(Clone, Default)]
pub struct CallerOperators {
    /// The associativity of an infix, by its name (`infix:<xy>`).
    pub assoc: HashMap<String, String>,
    /// The `Routine.prec` hash of an operator declared with a precedence trait.
    pub prec: Vec<(String, crate::op_prec::OpPrec)>,
}

impl CallerOperators {
    pub(super) fn is_empty(&self) -> bool {
        self.assoc.is_empty() && self.prec.is_empty()
    }

    /// Record the operators in the current scope.
    // Cost: O(a + p * n), a = associativities, p = precedences, n = built-in
    // operator count.
    pub(super) fn register(&self) {
        for (name, assoc) in &self.assoc {
            super::register_user_infix_assoc(name, assoc);
        }
        for (name, prec) in &self.prec {
            if let (Some(level), _) = super::module_exports::parser_precedence(Some(prec)) {
                super::register_op_precedence(name, level);
            }
            super::registry::register_op_prec(name, prec.clone());
        }
    }
}

pub fn set_eval_caller_operators(operators: CallerOperators) {
    EVAL_CALLER_OPERATORS.with(|preseed| {
        *preseed.borrow_mut() = operators;
    });
}

pub fn set_eval_user_sub_preseed(names: Vec<String>) {
    EVAL_USER_SUB_PRESEED.with(|preseed| {
        *preseed.borrow_mut() = names;
    });
}

/// Set type names (classes, roles, enums, subsets, grammars) to re-register
/// after a scope reset, so an EVAL'd snippet sees the calling unit's types as
/// declared. Without this the nested parse believes every user type is
/// undeclared, which the `when`-matcher gobbled-block check reads as an error.
pub fn set_eval_user_type_preseed(names: Option<std::sync::Arc<super::CallerTypes>>) {
    EVAL_USER_TYPE_PRESEED.with(|preseed| {
        *preseed.borrow_mut() = names;
    });
}

/// Whether `name` spells one of the setting's math constants, which the parser
/// reads as numbers where no declaration of the name is known.
// Cost: O(1).
pub fn names_math_constant(name: &str) -> bool {
    MATH_CONSTANTS.contains(&name)
}

/// The names of [`names_math_constant`].
pub const MATH_CONSTANTS: [&str; 6] = ["pi", "\u{3c0}", "tau", "\u{3c4}", "e", "\u{1D452}"];

/// Set sigilless *value* term names (`constant Foo = 1`, `my \\x`) to
/// re-register after a scope reset. The type preseed above covers class/role/
/// enum/subset names; this is its constant-term twin, and without it an EVAL'd
/// snippet reads every outer constant as an undeclared bareword.
pub fn set_eval_user_value_term_preseed(names: Vec<String>) {
    EVAL_USER_VALUE_TERM_PRESEED.with(|preseed| {
        *preseed.borrow_mut() = names;
    });
}

/// Check if a name was declared as a user sub in any enclosing scope.
pub fn is_user_declared_sub(name: &str) -> bool {
    SCOPES.with(|s| {
        let scopes = s.borrow();
        scopes
            .iter()
            .rev()
            .any(|scope| scope.user_subs.contains(name))
    })
}

/// Whether the program has a trait handler `name` (`trait_mod:<does>`) of its
/// own in scope here, declared or imported.
// Cost: O(s), s = open scopes.
pub fn has_trait_handler(name: &str) -> bool {
    is_user_declared_sub(name) || super::is_imported_function(name)
}

/// Whether an enclosing scope declares a user sub with an extended name on
/// `base` (`a:x<3>` on `a`).
// Cost: O(u), u = user subs in scope.
pub fn is_extended_user_sub_base(base: &str) -> bool {
    SCOPES.with(|s| {
        s.borrow().iter().rev().any(|scope| {
            scope
                .user_subs
                .iter()
                .any(|name| name.strip_prefix(base).is_some_and(|r| r.starts_with(':')))
        })
    })
}

/// Whether the open parser scopes declare the lexical `name`, as a slang
/// action's `$*R.resolve-lexical` asks at parse time (ADR-21813 §2.2): a
/// routine `&name`, a sigilless term or a variable. With `current_only`, only
/// the innermost scope is asked.
// Cost: O(s), s = open scopes (or O(1) with `current_only`).
pub fn parse_scope_declares(name: &str, current_only: bool) -> bool {
    SCOPES.with(|s| {
        let scopes = s.borrow();
        let declares = |scope: &LexicalScope| match name.strip_prefix('&') {
            Some(routine) => {
                scope.user_subs.contains(routine)
                    || scope.imported_functions.contains(routine)
                    || matches!(
                        scope.term_symbols.get(routine),
                        Some(TermBinding::Callable(_))
                    )
            }
            None if name.starts_with(['$', '@', '%']) => scope.declared_vars.contains_key(name),
            None => scope.term_symbols.contains_key(name),
        };
        if current_only {
            scopes.last().is_some_and(declares)
        } else {
            scopes.iter().rev().any(declares)
        }
    })
}

/// The `infix:<…>` routines the open parser scopes declare, innermost last:
/// the operators the code around a declaration composed at parse time
/// applies (#20165).
// Cost: O(s + k), s = open scopes, k = operator routines they declare.
pub fn visible_user_infix_subs() -> Vec<String> {
    SCOPES.with(|s| {
        s.borrow()
            .iter()
            .flat_map(|scope| scope.infix_operator_subs.iter().cloned())
            .collect()
    })
}

/// Strip the `GLOBAL` pseudo-package from the head of a declared package name.
/// `package GLOBAL::X::Foo` installs `X::Foo`; `GLOBAL` is not part of the
/// composed name.
fn strip_global_prefix(name: &str) -> &str {
    name.strip_prefix("GLOBAL::").unwrap_or(name)
}

/// Push `name` as the enclosing package path while a package-like declarator's
/// body is parsed. The returned guard pops it again, including on the error
/// paths out of the body parser.
#[must_use]
pub fn push_package_path(name: &str, body: PackageBody) -> PackagePathGuard {
    PACKAGE_PATH.with(|p| {
        p.borrow_mut().push(PackageLevel {
            name: strip_global_prefix(name).to_string(),
            body,
        });
    });
    PACKAGE_BODY_NEXT.with(|next| next.set(true));
    PackagePathGuard
}

thread_local! {
    /// A package-like declarator's path was just pushed: the next scope
    /// [`super::push_scope`] opens is its body.
    static PACKAGE_BODY_NEXT: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Whether the scope being opened is the body of the package-like
/// declarator whose path was pushed last, clearing the mark.
// Cost: O(1).
pub(in crate::parser) fn take_package_body_next() -> bool {
    PACKAGE_BODY_NEXT.with(|next| next.replace(false))
}

thread_local! {
    /// The depths of the package path at which the bodies of the types that
    /// push no name (`class { }`, `augment class C { }`) being parsed opened.
    static UNNAMED_BODIES: std::cell::RefCell<Vec<usize>> =
        const { std::cell::RefCell::new(Vec::new()) };
}

/// Held while the parser reads the body of a package-like declarator, which is
/// noted when the declarator pushed no name: only types go without.
// Cost: O(1).
pub(in crate::parser) fn enter_unnamed_package_body() -> Option<UnnamedBodyGuard> {
    if PACKAGE_BODY_NEXT.with(std::cell::Cell::get) {
        return None;
    }
    let depth = PACKAGE_PATH.with(|path| path.borrow().len());
    UNNAMED_BODIES.with(|bodies| bodies.borrow_mut().push(depth));
    Some(UnnamedBodyGuard(()))
}

/// Whether the innermost package around the parse position is such a body.
// Cost: O(1).
pub(in crate::parser) fn in_unnamed_package_body() -> bool {
    let depth = PACKAGE_PATH.with(|path| path.borrow().len());
    UNNAMED_BODIES.with(|bodies| bodies.borrow().last().is_some_and(|at| *at >= depth))
}

pub(in crate::parser) struct UnnamedBodyGuard(());

impl Drop for UnnamedBodyGuard {
    fn drop(&mut self) {
        UNNAMED_BODIES.with(|bodies| {
            bodies.borrow_mut().pop();
        });
    }
}

pub struct PackagePathGuard;

impl Drop for PackagePathGuard {
    fn drop(&mut self) {
        PACKAGE_PATH.with(|p| {
            p.borrow_mut().pop();
        });
        PACKAGE_BODY_NEXT.with(|next| next.set(false));
    }
}

/// Clear the package path. Called from `reset_user_subs` so a parse aborted
/// mid-body cannot leak a stale prefix into the next parse.
pub fn reset_package_path() {
    PACKAGE_PATH.with(|p| p.borrow_mut().clear());
    UNIT_PACKAGE.with(|p| p.borrow_mut().take());
    UNIT_PACKAGE_BODY.with(|body| *body.borrow_mut() = None);
    PACKAGE_DECLARED.with(|d| *d.borrow_mut() = false);
}

/// What [`reset_package_path`] clears of the unit's own `unit` declaration: its
/// name, its kind, and whether the unit has declared a package.
pub(in crate::parser) struct UnitPackage {
    name: Option<String>,
    body: Option<PackageBody>,
    declared: bool,
}

/// The unit's `unit` declaration, for a parse nested in the unit's to put back.
// Cost: O(|name|).
pub(in crate::parser) fn snapshot_unit_package() -> UnitPackage {
    UnitPackage {
        name: UNIT_PACKAGE.with(|p| p.borrow().clone()),
        body: UNIT_PACKAGE_BODY.with(|body| *body.borrow()),
        declared: package_declared(),
    }
}

/// Put back what [`snapshot_unit_package`] took.
// Cost: O(1).
pub(in crate::parser) fn restore_unit_package(unit: UnitPackage) {
    UNIT_PACKAGE.with(|p| *p.borrow_mut() = unit.name);
    UNIT_PACKAGE_BODY.with(|body| *body.borrow_mut() = unit.body);
    PACKAGE_DECLARED.with(|d| *d.borrow_mut() = unit.declared);
}

/// Note that the unit being parsed has declared a package-like type when
/// `stmt` declares one (a block-form `class`, `role`, `grammar`, `module` or
/// `package`, at any depth): a later `unit` declarator is then
/// `X::UnitScope::TooLate`, as on rakudo (#18588). An `enum`, a `subset` or a
/// routine does not count.
// Cost: O(1).
pub(in crate::parser) fn note_package_declared(stmt: &Stmt) {
    let stmt = match stmt {
        Stmt::Ast(node) => match node.inner_stmt() {
            Some(inner) => inner,
            None => return,
        },
        other => other,
    };
    let declares = match stmt {
        Stmt::ClassDecl { .. } | Stmt::RoleDecl { .. } => true,
        Stmt::Package { is_unit, .. } => !is_unit,
        _ => false,
    };
    if declares {
        PACKAGE_DECLARED.with(|d| *d.borrow_mut() = true);
    }
}

/// [`note_package_declared`] for a declaration that is a term, such as
/// `my $c = class { }`.
// Cost: O(1).
pub(in crate::parser) fn note_anonymous_package() {
    PACKAGE_DECLARED.with(|d| *d.borrow_mut() = true);
}

/// Whether the unit being parsed has declared a package-like type yet.
// Cost: O(1).
pub(in crate::parser) fn package_declared() -> bool {
    PACKAGE_DECLARED.with(|d| *d.borrow())
}

/// Note the package a `unit module` / `unit class` / `unit grammar`
/// declaration of the unit being parsed names: the rest of the unit is its
/// body, though no package block encloses it.
// Cost: O(|name|).
pub(in crate::parser) fn note_unit_package(name: &str, body: PackageBody) {
    UNIT_PACKAGE.with(|p| *p.borrow_mut() = Some(strip_global_prefix(name).to_string()));
    UNIT_PACKAGE_BODY.with(|current| *current.borrow_mut() = Some(body));
    note_unit_declared();
}

/// Note that the unit has its one `unit` declaration: a later one is too late.
// Cost: O(1).
pub(in crate::parser) fn note_unit_declared() {
    PACKAGE_DECLARED.with(|d| *d.borrow_mut() = true);
}

/// Note that the rest of the unit is the body of its `unit role`.
// Cost: O(1).
pub(in crate::parser) fn note_unit_role() {
    UNIT_PACKAGE_BODY.with(|current| *current.borrow_mut() = Some(PackageBody::Role));
    note_unit_declared();
}

/// Whether the parse position is in the body of the unit's `unit module` /
/// `unit package` declaration and not inside a package block: the unit's own
/// top level, whose variables live in the unit pad (#21466).
// Cost: O(1).
pub(in crate::parser) fn in_unit_module_body() -> bool {
    !in_package_body()
        && UNIT_PACKAGE.with(|p| p.borrow().is_some())
        && UNIT_PACKAGE_BODY.with(|body| body.borrow().is_some_and(|body| !body.is_type()))
}

/// The package a statement at the parse position stands in: the enclosing
/// package blocks, else the unit's `unit` declaration, else `None`.
// Cost: O(d), d = enclosing package depth.
pub(in crate::parser) fn statement_package() -> Option<String> {
    current_package_prefix().or_else(|| UNIT_PACKAGE.with(|p| p.borrow().clone()))
}

/// Whether the parse position is inside a package block's body (the
/// enclosing package declarators, not a `unit` declaration).
// Cost: O(1).
pub(in crate::parser) fn in_package_body() -> bool {
    PACKAGE_PATH.with(|p| !p.borrow().is_empty())
}

/// The `::`-joined path of the package-like declarators currently being parsed,
/// or `None` at the top level.
fn current_package_prefix() -> Option<String> {
    PACKAGE_PATH.with(|p| {
        let path = p.borrow();
        if path.is_empty() {
            None
        } else {
            Some(level_names(&path).join("::"))
        }
    })
}

/// Register a type name exactly as given, without composing it with the
/// enclosing package path. Used for names that are already fully composed
/// (e.g. those harvested from a `use`d module).
pub fn register_user_type_verbatim(name: &str) {
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        let current = scopes
            .last_mut()
            .expect("scope stack should never be empty");
        current.user_types.insert(name.to_string());
    });
}

/// Register a type name harvested from a `use`d module.
///
/// Registered in **both** the current and the outermost scope, for the same
/// reason as an imported enum value or `constant`
/// ([`register_user_enum_value`], [`register_imported_value_term`]): an
/// imported type must stay visible for the rest of the importing file, not
/// only until whatever scope happened to be innermost when the `use` was
/// parsed is popped. Registering it innermost-only meant `when SomeImportedType
/// { … }` was diagnosed as an undeclared bareword gobbling its block — the
/// parse error that kept `Template::Jinja2` from loading.
pub fn register_imported_type(name: &str) {
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        scopes
            .first_mut()
            .expect("scope stack should never be empty")
            .user_types
            .insert(name.to_string());
        scopes
            .last_mut()
            .expect("scope stack should never be empty")
            .user_types
            .insert(name.to_string());
    });
}

/// Note that a `use` of `module` with `tags` stands in the current scope.
// Cost: O(n), n = the names of the module.
pub(super) fn note_used_types(module: &str, tags: Option<&[String]>) {
    let installed = super::installed_by(module, Some(tags.unwrap_or_default()));
    let types = installed.into_iter().map(|installed| installed.name);
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            let types = types.filter(|name| !name.starts_with(['$', '@', '%', '&']));
            current.used_types.extend(types);
        }
    });
}

/// Whether the current scope, which is in no package, declares its type `name`
/// beside one of that name that a `use` imports into a scope around it. The
/// run time finds an `our` type of `GLOBAL` and an import by the same bare
/// name, so such a declaration gets a storage name of its own, as a `my` one.
/// It is then no member of `GLOBAL::`, which the import keeps from being named
/// without the qualifier anyway.
// Cost: O(s), s = open scopes.
pub fn hides_used_type(name: &str) -> bool {
    if name.contains("::") || current_package_prefix().is_some() {
        return false;
    }
    SCOPES.with(|s| match s.borrow().as_slice() {
        [outer @ .., current] => {
            !current.used_types.contains(name)
                && outer.iter().any(|scope| scope.used_types.contains(name))
        }
        [] => false,
    })
}

/// Whether a `use` at the unit's own level imports the type `name`.
// Cost: O(1) expected.
pub fn unit_uses_type(name: &str) -> bool {
    SCOPES.with(|s| {
        let scopes = s.borrow();
        scopes
            .first()
            .is_some_and(|unit| unit.used_types.contains(name))
    })
}

/// Register an enum type name harvested from a `use`d module. Keep the
/// spelling verbatim: module scans already compose nested declarations before
/// replaying them into the importing scope.
pub fn register_imported_enum_type(name: &str) {
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        scopes
            .first_mut()
            .expect("scope stack should never be empty")
            .user_enum_types
            .insert(name.to_string());
        scopes
            .last_mut()
            .expect("scope stack should never be empty")
            .user_enum_types
            .insert(name.to_string());
    });
}

/// [`register_user_type`] for a type that takes no type argument: any but a
/// role.
// Cost: O(n), n = bytes of the name.
pub fn register_unparametric_type(name: &str) {
    register_user_type(name);
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            current.unparametric_types.insert(name.to_string());
        }
    });
}

/// Whether the type `name` is known to take no type argument.
// Cost: O(s), s = the open scopes.
pub fn takes_no_type_argument(name: &str) -> bool {
    crate::known_types::is_non_parametric_builtin_type_name(name)
        || SCOPES.with(|s| {
            s.borrow()
                .iter()
                .any(|scope| scope.unparametric_types.contains(name))
        })
}

/// Register a user-declared type name (class, role, grammar, enum).
pub fn register_user_type(name: &str) {
    register_user_type_verbatim(name);
    // A plain (non-`my`) declaration is installed non-lexically in Raku: it
    // stays bareword-visible even after the bare `{ ... }` block it was
    // written in exits (roast/S04-exception-handlers/catch.t: `class Naughty
    // is Exception {}` inside one block, matched by `when Naughty { }` in a
    // later, separate block). `register_user_type` does not currently
    // distinguish `my`/non-`my` at all — every call site (class/role/grammar/
    // subset declarations, `my`-scoped included) reaches this function
    // identically — so promoting the bare name to the outermost scope here,
    // unconditionally, matches the existing behaviour for the *composed*
    // spelling below and is the same trade-off: a `my`-scoped type keeps
    // parsing as "known" after its block exits too (this registry is a
    // parse-time disambiguation heuristic only — used to decide whether an
    // ambiguous bareword is "probably a type", e.g. before a `when`'s block
    // or in `S`-vs-`S///` disambiguation — not the actual runtime class
    // registry, which has its own correct lexical-scoping mechanism via
    // `register_lexical_class`/`pop_lexical_class_scope`), which is a much
    // rarer and lower-consequence miss than the false positive this fixes.
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        let outermost = scopes
            .first_mut()
            .expect("scope stack should never be empty");
        outermost.user_types.insert(name.to_string());
        // `class Q::R { }` declares a package `Q`, which hides the quote.
        if let Some((head, _)) = name.split_once("::")
            && crate::parser::quote_shadow::names_quote_language(head)
        {
            outermost.user_types.insert(head.to_string());
        }
    });
    // A declaration nested inside `package`/`module`/`class`/`role` is installed
    // under its composed name, and stays visible after the enclosing body ends.
    // Register that spelling in the outermost scope so it outlives the body's
    // lexical scope, matching where Raku installs the package-scoped name.
    if let Some(prefix) = current_package_prefix() {
        let composed = format!("{}::{}", prefix, name);
        SCOPES.with(|s| {
            let mut scopes = s.borrow_mut();
            let outermost = scopes
                .first_mut()
                .expect("scope stack should never be empty");
            outermost.user_types.insert(composed);
        });
    }
}

/// Register a locally declared enum type in the same scopes as its ordinary
/// user-type spelling. The separate set lets parse-time disambiguation tell an
/// enum member from a package-qualified routine without consulting runtime
/// state.
pub fn register_user_enum_type(name: &str) {
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        scopes
            .last_mut()
            .expect("scope stack should never be empty")
            .user_enum_types
            .insert(name.to_string());
        scopes
            .first_mut()
            .expect("scope stack should never be empty")
            .user_enum_types
            .insert(name.to_string());
    });
    if let Some(prefix) = current_package_prefix() {
        let composed = format!("{}::{}", prefix, name);
        SCOPES.with(|s| {
            s.borrow_mut()
                .first_mut()
                .expect("scope stack should never be empty")
                .user_enum_types
                .insert(composed);
        });
    }
}

/// Register the name of one value of a user-declared enum.
///
/// Registered in the **outermost** scope, like the composed spelling of a
/// package-nested type: an `enum` declared inside a class or module body
/// installs its values as package-scoped symbols that outlive the body, and a
/// `use`d module's exported enum values must be visible for the rest of the
/// importing file.
pub fn register_user_enum_value(name: &str) {
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        let outermost = scopes
            .first_mut()
            .expect("scope stack should never be empty");
        outermost.user_enum_values.insert(name.to_string());
    });
}

/// Register the name of one enum value a `use`d module makes visible: a
/// [`register_user_enum_value`] that also remembers the value was imported.
pub fn register_imported_enum_value(name: &str) {
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        let outermost = scopes
            .first_mut()
            .expect("scope stack should never be empty");
        outermost.user_enum_values.insert(name.to_string());
        outermost.imported_enum_values.insert(name.to_string());
    });
}

/// Register a sigilless value term (`constant FOO = ...`, `my \foo = ...`) a
/// `use`d module declares. Value imports belong to the importing lexical
/// scope; the module scanner records possible re-exports separately.
pub fn register_imported_value_term(name: &str) {
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        let scope = scopes
            .last_mut()
            .expect("scope stack should never be empty");
        scope.imported_value_terms.insert(name.to_string());
    });
}

/// Mark an imported sigilless value term as holding a type object (`my
/// constant CArray is export = NativeCall::Types::CArray`): a bareword naming
/// it renders as a type in RakuAST. It stays a value term for the parser.
pub fn register_imported_type_constant(name: &str) {
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        let scope = scopes
            .last_mut()
            .expect("scope stack should never be empty");
        scope.imported_type_constants.insert(name.to_string());
    });
}

/// The imported value terms that hold a type object, see
/// [`register_imported_type_constant`].
pub fn imported_type_constant_names() -> Vec<String> {
    SCOPES.with(|s| {
        s.borrow()
            .iter()
            .flat_map(|scope| scope.imported_type_constants.iter().cloned())
            .collect()
    })
}

/// Record that this compunit has `use`d a module whose export set is computed
/// by a run-time `sub EXPORT` hook, so the CORE term keywords may be lexically
/// shadowed by whatever that hook installs (#9047).
///
/// Registered in the **outermost** scope for the same reason as an imported
/// enum value or `constant`: a `use` taints the rest of the importing file, not
/// only whichever scope happened to be innermost when it was parsed.
pub fn note_import_export_hook() {
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        scopes
            .first_mut()
            .expect("scope stack should never be empty")
            .imports_export_hook_module = true;
    });
}

/// Whether the CORE term keywords (`True`, `False`, `Nil`, `Empty`, `Any`) can
/// be lexically shadowed in the code currently being parsed — see
/// [`note_import_export_hook`]. False for every compunit that imports nothing
/// through a `sub EXPORT` hook, which is the overwhelming majority: there the
/// keywords keep folding to plain `Expr::Literal` constants.
pub fn term_keywords_shadowable() -> bool {
    SCOPES.with(|s| {
        s.borrow()
            .iter()
            .any(|scope| scope.imports_export_hook_module)
    })
}

/// Return sigilless value terms imported by the current parse. EVAL starts a
/// fresh parser scope, so its preseed must carry these names across the scope
/// reset just as it carries locally declared constant markers.
pub fn imported_value_term_names() -> Vec<String> {
    SCOPES.with(|s| {
        let mut names: Vec<String> = s
            .borrow()
            .iter()
            .flat_map(|scope| scope.imported_value_terms.iter().cloned())
            .collect();
        names.sort_unstable();
        names.dedup();
        names
    })
}

/// Whether `name` names a sigilless value term imported from a scanned module.
/// Such a name is a complete nullary term, so it can never be the routine call
/// that the `when`-matcher gobbled-block check is looking for.
pub fn is_imported_value_term(name: &str) -> bool {
    SCOPES.with(|s| {
        let scopes = s.borrow();
        scopes
            .iter()
            .rev()
            .any(|scope| scope.imported_value_terms.contains(name))
    })
}

/// Whether `name` is a value of a user-declared enum — the user-declared twin of
/// [`builtin_enum_consts::is_variant`](crate::builtin_enum_consts::is_variant).
///
/// An enum value takes no arguments, so a bare occurrence of it is a *complete*
/// term. That is what lets it stand unparenthesized in a ternary's then-branch
/// (`$t ~~ Blob ?? MYSQL_TYPE_BLOB !! MYSQL_TYPE_STRING`, from
/// `DBDish::mysql`), where a bareword is otherwise assumed to be a listop head
/// that gobbled the `!!`.
pub fn is_user_declared_enum_value(name: &str) -> bool {
    SCOPES.with(|s| {
        let scopes = s.borrow();
        scopes
            .iter()
            .rev()
            .any(|scope| scope.user_enum_values.contains(name))
    })
}

/// Check if a name was declared as a user type (class, role, grammar, enum)
/// in any enclosing scope.
pub fn is_user_declared_type(name: &str) -> bool {
    SCOPES.with(|s| {
        let scopes = s.borrow();
        scopes.iter().rev().any(|scope| scope.has_user_type(name))
    })
}

/// Whether a type `name::...` is known, which makes `name` a package.
// Cost: O(t), t = the known types.
pub fn has_type_in_package(name: &str) -> bool {
    SCOPES.with(|s| {
        let scopes = s.borrow();
        scopes.iter().any(|scope| {
            scope.user_type_names().any(|known| {
                known
                    .strip_prefix(name)
                    // The caller's `my enum E` is `E\0<id>`.
                    .is_some_and(|member| member.starts_with("::") || member.starts_with('\0'))
            })
        })
    })
}

/// Whether the text being parsed is that of an `EVAL`.
// Cost: O(s), s = the open scopes.
pub fn parses_eval() -> bool {
    SCOPES.with(|s| s.borrow().iter().any(|scope| scope.caller_types.is_some()))
}

/// Whether `name` is a user-declared enum type, including one imported from a
/// scanned module.
pub fn is_user_declared_enum_type(name: &str) -> bool {
    SCOPES.with(|s| {
        let scopes = s.borrow();
        scopes
            .iter()
            .rev()
            .any(|scope| scope.user_enum_types.contains(name))
    })
}

/// Snapshot parser names needed when a module AST is compiled from the
/// precompilation cache instead of being parsed in this process.
pub fn cached_type_names() -> (Vec<String>, Vec<String>, Vec<String>) {
    SCOPES.with(|s| {
        let scopes = s.borrow();
        let mut types: Vec<String> = scopes
            .iter()
            .flat_map(|scope| scope.user_type_names().cloned())
            .collect();
        let mut enum_types: Vec<String> = scopes
            .iter()
            .flat_map(|scope| scope.user_enum_types.iter().cloned())
            .collect();
        let mut enum_values: Vec<String> = scopes
            .iter()
            .flat_map(|scope| scope.user_enum_values.iter().cloned())
            .collect();
        types.sort_unstable();
        types.dedup();
        enum_types.sort_unstable();
        enum_types.dedup();
        enum_values.sort_unstable();
        enum_values.dedup();
        (types, enum_types, enum_values)
    })
}
