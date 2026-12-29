//! Compile-time refusal of an `is` trait no `trait_mod:<is>` takes (#23881).
//!
//! Rakudo applies a trait where its declaration is written, so
//! `sub f() is foo { }` stops the compilation, reached or not. A trait's
//! handler is a routine, which any import may bring, so a unit that imports
//! from more than `Test` is not judged here: its traits are refused, if at all,
//! when the declaration is registered.

use super::undeclared_routines::module_imports_no_names;
use super::*;
use crate::ast::ParamDef;
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_param, walk_stmt, walk_stmts};

/// The `is` traits rakudo's setting takes on any routine, and `deep`, which
/// roast's S13 applies to an operator.
const ROUTINE_TRAITS: &[&str] = &[
    "rw",
    "raw",
    "default",
    "DEPRECATED",
    "inlinable",
    "onlystar",
    "export",
    "leading_docs",
    "trailing_docs",
    "revision-gated",
    "implementation-detail",
    "hidden-from-backtrace",
    "hidden-from-USAGE",
    "pure",
    "nodal",
    "equiv",
    "tighter",
    "looser",
    "assoc",
    "prec",
    "cached",
    "deep",
];

/// The `is` traits rakudo's setting takes on an enum or a subset, or refuses
/// for another reason than being unknown.
const ENUM_AND_SUBSET_TRAITS: &[&str] = &[
    "rw",
    "hidden",
    "export",
    "DEPRECATED",
    "implementation-detail",
];

/// The `is` traits rakudo's setting takes on a class, grammar, role, module or
/// package, or refuses for another reason than being unknown.
const PACKAGE_TRAITS: &[&str] = &[
    "rw",
    "hidden",
    "export",
    "DEPRECATED",
    "implementation-detail",
    "repr",
    "ctype",
    "unsigned",
    "nativesize",
    "array_type",
    "leading_docs",
    "trailing_docs",
];

/// The `is` traits NativeCall takes on a routine.
const NATIVE_TRAITS: &[&str] = &["native", "symbol", "nativeconv", "encoded", "mangled"];

/// Whether the `is NAME` of a routine is one for a user `trait_mod:<is>`.
// Cost: O(1).
pub(crate) fn is_user_routine_trait(name: &str) -> bool {
    !name.starts_with("__")
        && !name.starts_with("DEPRECATED")
        && name != "test-assertion"
        && !ROUTINE_TRAITS.contains(&name)
}

/// rakudo's error for the trait `kind NAME` of `declaring` ("sub",
/// "an attribute").
// Cost: O(n), n = the length of the names.
pub(crate) fn unknown_trait_error(kind: &str, name: &str, declaring: &str) -> RuntimeError {
    RuntimeError::from_compile_error(crate::ast::compile_error::CompileError::unknown_trait(
        kind, name, declaring,
    ))
}

/// What the unit says about which `trait_mod:<is>` candidates its declarations
/// can reach.
#[derive(Default)]
struct Handlers {
    /// A handler may come from where the walk cannot see, or takes any trait.
    open: bool,
    uses_test: bool,
    /// A candidate asks for no trait by name: a trait may be its positional
    /// argument.
    positional: bool,
    /// The trait names the unit's own candidates take, wherever declared.
    taken: HashSet<String>,
}

impl Handlers {
    /// Note the traits a candidate with the parameters `params` takes.
    // Cost: O(p), p = parameters, nested aliases included.
    fn add(&mut self, params: &[ParamDef]) {
        self.positional |= !params.iter().any(|param| param.named && param.required);
        self.add_names(params);
    }

    /// Note the names `params` binds, those of nested aliases too.
    // Cost: O(p), p = parameters, nested aliases included.
    fn add_names(&mut self, params: &[ParamDef]) {
        for param in params {
            if param.slurpy || param.double_slurpy {
                self.open = true;
            }
            if param.named {
                let name = param.name.trim_start_matches(['$', '@', '%', '&']);
                self.taken.insert(name.to_string());
                if let Some(aliases) = &param.sub_signature {
                    self.add_names(aliases);
                }
            }
        }
    }
}

impl<'ast> Visit<'ast> for Handlers {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.open {
            return;
        }
        match stmt {
            Stmt::Use { module, .. } if module == "Test" => self.uses_test = true,
            Stmt::Use { module, .. } if module_imports_no_names(module) => {}
            Stmt::Use { .. }
            | Stmt::Need { .. }
            | Stmt::Import { .. }
            | Stmt::SubDecl {
                name_expr: Some(_), ..
            } => self.open = true,
            Stmt::SubDecl {
                name, param_defs, ..
            } if name.resolve() == "trait_mod:<is>" => self.add(param_defs),
            _ => {}
        }
        walk_stmt(self, stmt);
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        match kind {
            // Calls that import or compile more code.
            NameKind::Call | NameKind::UserRoutineCall
                if matches!(name, "require" | "EVAL" | "EVALFILE") =>
            {
                self.open = true;
            }
            // A handler bound or stored under its name.
            NameKind::VarDecl | NameKind::AssignTarget | NameKind::CodeVar | NameKind::Param
                if name.contains("trait_mod:<is>") =>
            {
                self.open = true;
            }
            _ => {}
        }
    }
}

/// The `is` traits the unit's own handlers take, or `None` when a handler may
/// come from where the walk cannot see.
// Cost: O(n), n = size of the unit's AST.
pub(super) fn unit_is_traits(stmts: &[Stmt]) -> Option<HashSet<String>> {
    let mut handlers = Handlers::default();
    walk_stmts(&mut handlers, stmts);
    (!handlers.open).then_some(handlers.taken)
}

/// Finds the first declaration with an unknown trait, or with a parent named
/// twice.
///
/// Rakudo looks a trait's handler up where the declaration is written, so only
/// the candidates declared ahead of it count: `declared` grows as the walk
/// passes them.
struct UnknownTraits<'a> {
    interp: &'a Interpreter,
    handlers: Handlers,
    declared: Handlers,
    /// For the code of an `EVAL`: the handlers the code around it can reach,
    /// gathered when a trait is not one of the unit's.
    outer: Option<std::cell::OnceCell<Handlers>>,
    /// The `trait_mod:<will>` candidates declared ahead.
    will_declared: Handlers,
    /// The types the unit declares.
    own_types: HashSet<String>,
    line: i64,
    found: Option<RuntimeError>,
}

/// The metaclass of a type declaration.
#[derive(Clone, Copy)]
enum TypeHow {
    Class,
    Grammar,
    Role,
    Module,
    Package,
    Enum,
    Subset,
}

impl TypeHow {
    // Cost: O(1).
    fn name(self) -> &'static str {
        match self {
            TypeHow::Class => "Metamodel::ClassHOW",
            TypeHow::Grammar => "Metamodel::GrammarHOW",
            TypeHow::Role => "Metamodel::ParametricRoleHOW",
            TypeHow::Module => "Metamodel::ModuleHOW",
            TypeHow::Package => "Metamodel::PackageHOW",
            TypeHow::Enum => "Metamodel::EnumHOW",
            TypeHow::Subset => "Metamodel::SubsetHOW",
        }
    }
}

impl UnknownTraits<'_> {
    fn report(&mut self, mut error: RuntimeError) {
        if self.found.is_none() {
            error.set_code(Some(crate::value::RuntimeErrorCode::ParseGeneric));
            if self.line > 0 {
                error.set_line(Some(self.line as usize));
            }
            self.found = Some(error);
        }
    }

    /// Whether nothing takes the trait `name`. A type's name is left to the
    /// run time.
    // Cost: O(1), plus a few registry probes for a capitalized name.
    fn is_unknown(&self, name: &str) -> bool {
        let name = crate::ast::unescape_user_trait(name);
        !self.declared.taken.contains(name)
            && !name.starts_with("__")
            && !name.contains(' ')
            && !name.starts_with("DEPRECATED:")
            && !crate::qualified::is_qualified_str(name)
            && !self.own_types.contains(name)
            && !((self.outer.is_some() || name.starts_with(char::is_uppercase))
                && self.interp.may_name_declaration_type(name))
            && !self.outer_takes(name)
    }

    /// Whether a handler of the code around an `EVAL` may take the trait.
    // Cost: O(1), once O(f) to gather them, f = registered routines.
    fn outer_takes(&self, name: &str) -> bool {
        let Some(outer) = &self.outer else {
            return false;
        };
        let outer = outer.get_or_init(|| self.interp.reachable_is_handlers());
        // NativeCall's own traits are applied without a handler; the code
        // around the `EVAL` has them when it has NativeCall's types.
        let native =
            || NATIVE_TRAITS.contains(&name) && self.interp.may_name_declaration_type("CArray");
        outer.open || outer.taken.contains(name) || native()
    }

    /// Whether a `trait_mod:<will>` of the program may take `will NAME`.
    // Cost: O(1), plus O(f) in an `EVAL`, f = registered routines.
    fn takes_will(&self, name: &str) -> bool {
        let takes = |handlers: &Handlers| handlers.open || handlers.taken.contains(name);
        takes(&self.will_declared)
            || self.outer.is_some()
                && takes(&self.interp.reachable_handlers(crate::sym!("trait_mod:<will>")))
    }

    /// An unknown trait of a type is taken for a parent.
    // Cost: O(t), t = the type's traits.
    fn check_type(&mut self, name: Symbol, traits: &[(String, Option<Expr>)], core: &[&str]) {
        for (parent, _) in traits {
            if !core.contains(&parent.as_str())
                && !crate::ast::will_complain::is_entry(parent)
                && self.is_unknown(parent)
            {
                self.report(self.interp.types.unknown_parent_error(&name.resolve(), parent));
            }
        }
    }

    /// Refuses a trait rakudo's setting knows and the metaobject `how` of the
    /// type `name` has no method for (`module M is rw`). `built_in` are the
    /// names of the traits it takes.
    // Cost: O(t), t = the type's traits; O(f) once in an `EVAL`, f =
    // registered routines.
    fn check_unsupported(
        &mut self,
        name: Symbol,
        traits: &[(String, Option<Expr>)],
        how: TypeHow,
    ) {
        for (written, _) in traits {
            let written = written.as_str();
            if self.may_take(written) {
                continue;
            }
            let packagelike = !matches!(how, TypeHow::Class | TypeHow::Grammar | TypeHow::Role);
            let method = match written {
                // An enum's values may be marked.
                "rw" if matches!(how, TypeHow::Enum) => continue,
                "rw" | "hidden" | "ctype" | "unsigned" | "nativesize"
                    if packagelike || !matches!(written, "rw" | "hidden") =>
                {
                    format!("set_{written}")
                }
                "repr" => {
                    let kind = match how {
                        TypeHow::Module => "module",
                        TypeHow::Package => "package",
                        _ => continue,
                    };
                    self.report(RuntimeError::new(format!(
                        "'{kind}' does not support custom representations"
                    )));
                    continue;
                }
                _ if packagelike
                    && written.starts_with(char::is_uppercase)
                    && written != "DEPRECATED"
                    && (self.own_types.contains(written)
                        || self.interp.may_name_declaration_type(written)) =>
                {
                    "add_parent".to_string()
                }
                _ => continue,
            };
            self.report(match how {
                TypeHow::Enum if method == "add_parent" => {
                    RuntimeError::new(format!("Base type has already been set for {name}"))
                }
                _ => RuntimeError::meta_method_not_found(&method, how.name()),
            });
        }
    }

    /// Whether a handler of the program may take the trait `name`, one the
    /// setting knows too.
    // Cost: as `outer_takes`.
    fn may_take(&self, name: &str) -> bool {
        let takes = |handlers: &Handlers| handlers.positional || handlers.taken.contains(name);
        takes(&self.declared)
            || self.outer.as_ref().is_some_and(|outer| {
                let outer = outer.get_or_init(|| self.interp.reachable_is_handlers());
                outer.open || takes(outer)
            })
    }

    fn check_routine<'n>(&mut self, traits: impl IntoIterator<Item = &'n String>, declaring: &str) {
        for name in traits {
            let core = ROUTINE_TRAITS.contains(&name.as_str())
                || (name == "test-assertion" && self.handlers.uses_test);
            if !core && self.is_unknown(name) {
                self.report(unknown_trait_error("is", name, declaring));
            }
        }
    }
}

impl<'ast> Visit<'ast> for UnknownTraits<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found.is_some() {
            return;
        }
        if let Stmt::SubDecl {
            name, param_defs, ..
        } = stmt
            && name.resolve() == "trait_mod:<is>"
        {
            self.declared.add(param_defs);
        }
        if let Stmt::SubDecl {
            name, param_defs, ..
        } = stmt
            && name.resolve() == "trait_mod:<will>"
        {
            self.will_declared.add(param_defs);
        }
        match stmt {
            Stmt::SetLine(n, _) => self.line = *n,
            Stmt::SubDecl { custom_traits, .. } => {
                use crate::ast::method_sub_form::declarator_of_mark;
                let declaring = match custom_traits
                    .iter()
                    .find_map(|(name, _)| declarator_of_mark(name))
                {
                    Some(crate::ast::RoutineDeclarator::Submethod) => "submethod",
                    Some(_) => "method",
                    None => "sub",
                };
                let written = custom_traits
                    .iter()
                    .map(|(name, _)| name)
                    .filter(|name| declarator_of_mark(name).is_none());
                self.check_routine(written, declaring);
            }
            Stmt::TokenDecl { custom_traits, .. } | Stmt::RuleDecl { custom_traits, .. } => {
                self.check_routine(custom_traits.iter().map(|(name, _)| name), "regex");
            }
            Stmt::MethodDecl {
                custom_traits,
                is_submethod,
                ..
            } => {
                let declaring = if *is_submethod { "submethod" } else { "method" };
                self.check_routine(custom_traits.iter().map(|(name, _)| name), declaring);
            }
            Stmt::HasDecl {
                unknown_traits, sigil, ..
            } => {
                for (kind, name, _) in unknown_traits {
                    // `box_target` is read by the class's composition, and
                    // `has $.b is buf8` names a type.
                    let buffer = *sigil == '$' && crate::known_types::buf_type_alias(name).is_some();
                    if kind == "is"
                        && !buffer
                        && !matches!(name.as_str(), "box_target" | "leading_docs")
                        && self.is_unknown(name) {
                        self.report(unknown_trait_error("is", name, "an attribute"));
                    }
                    if kind == "will"
                        && name != crate::ast::will_complain::COMPLAIN
                        && !self.takes_will(name)
                    {
                        self.report(unknown_trait_error("will", name, "an attribute"));
                    }
                }
            }
            Stmt::ProtoDecl {
                custom_traits,
                is_method,
                ..
            } => {
                let declaring = if *is_method { "method" } else { "sub" };
                self.check_routine(custom_traits, declaring);
            }
            Stmt::VarDecl { custom_traits, .. } => {
                for (name, _) in custom_traits {
                    if let Some(phase) = crate::ast::routine_trait::will_phase(name) {
                        if phase != crate::ast::will_complain::COMPLAIN && !self.takes_will(phase) {
                            self.report(unknown_trait_error("will", phase, " variable"));
                        }
                    } else if !crate::parser::is_supported_variable_trait(name) && self.is_unknown(name) {
                        self.report(unknown_trait_error("is", name, " variable"));
                    }
                }
            }
            Stmt::EnumDecl {
                name, custom_traits, ..
            }
            | Stmt::SubsetDecl {
                name, custom_traits, ..
            } => {
                let how = match stmt {
                    Stmt::EnumDecl { .. } => TypeHow::Enum,
                    _ => TypeHow::Subset,
                };
                self.check_unsupported(*name, custom_traits, how);
                self.check_type(*name, custom_traits, ENUM_AND_SUBSET_TRAITS);
            }
            Stmt::RoleDecl {
                name, custom_traits, ..
            } => {
                self.check_unsupported(*name, custom_traits, TypeHow::Role);
                self.check_type(*name, custom_traits, PACKAGE_TRAITS);
            }
            Stmt::Package {
                name,
                custom_traits,
                kind,
                ..
            } => {
                let how = match kind {
                    crate::ast::PackageKind::Module => TypeHow::Module,
                    crate::ast::PackageKind::Package => TypeHow::Package,
                    crate::ast::PackageKind::Grammar => TypeHow::Grammar,
                };
                self.check_unsupported(*name, custom_traits, how);
                self.check_type(*name, custom_traits, PACKAGE_TRAITS);
            }
            Stmt::ClassDecl {
                name,
                parents,
                does_parents,
                custom_traits,
                is_native,
                is_grammar,
                ..
            } => {
                if !is_native {
                    let how = match is_grammar {
                        true => TypeHow::Grammar,
                        false => TypeHow::Class,
                    };
                    self.check_unsupported(*name, custom_traits, how);
                }
                self.check_type(*name, custom_traits, PACKAGE_TRAITS);
                let mut seen = HashSet::new();
                for parent in parents {
                    // A trait whose handler comes later names a parent here.
                    if self.handlers.taken.contains(parent)
                        && !self.declared.taken.contains(parent)
                        && !does_parents.contains(parent)
                        && !self.own_types.contains(parent)
                        && !self.interp.may_name_declaration_type(parent)
                    {
                        self.report(self.interp.types.unknown_parent_error(&name.resolve(), parent));
                    }
                    // A role may be composed again, and a trait applied again.
                    let is_type = self.own_types.contains(parent)
                        || self.interp.may_name_declaration_type(parent);
                    if !seen.insert(parent) && is_type && !does_parents.contains(parent) {
                        self.report(super::registration_class_parents::repeated_parent_error(
                            &name.resolve(),
                            parent,
                        ));
                    }
                }
            }
            _ => {}
        }
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found.is_some() {
            return;
        }
        if let Expr::AnonSubParams {
            custom_traits,
            declarator,
            ..
        } = expr
        {
            let declaring = match declarator {
                crate::ast::RoutineDeclarator::Method => "method",
                crate::ast::RoutineDeclarator::Submethod => "submethod",
                _ => "sub",
            };
            self.check_routine(custom_traits.as_slice().iter().map(|(name, _)| name), declaring);
        }
        walk_expr(self, expr);
    }

    fn visit_param(&mut self, param: &'ast ParamDef) {
        for name in &param.traits {
            if let Some(phase) = crate::ast::routine_trait::will_phase(name) {
                if phase != crate::ast::will_complain::COMPLAIN && !self.takes_will(phase) {
                    self.report(unknown_trait_error("will", phase, "a parameter"));
                }
                continue;
            }
            // `encoded` is NativeCall's.
            let core = crate::parser::is_builtin_param_trait(name) && name != "encoded";
            if !core && self.is_unknown(name) {
                self.report(unknown_trait_error("is", name, "a parameter"));
            }
        }
        walk_param(self, param);
    }
}

impl Interpreter {
    /// Refuses a mainline with a trait nothing takes, at its declaration.
    // Cost: O(n), n = size of the unit's AST.
    pub(crate) fn check_mainline_unknown_traits(&self, stmts: &[Stmt]) -> Result<(), RuntimeError> {
        self.check_unknown_traits(stmts, false)
    }

    /// The same for the code of an `EVAL`, which reaches the handlers of the
    /// code around it too (#24578).
    // Cost: O(n), n = size of the unit's AST; O(f) more, f = registered
    // routines, when a trait is not one of the unit's or of the setting.
    pub(super) fn check_eval_unknown_traits(&self, stmts: &[Stmt]) -> Result<(), RuntimeError> {
        self.check_unknown_traits(stmts, true)
    }

    /// The `trait_mod:<is>` handlers registered now, by the traits they take.
    /// One the registry does not hold (an import bound in a block, or by a
    /// `sub EXPORT`) may take any.
    // Cost: O(f), f = registered routines.
    fn reachable_is_handlers(&self) -> Handlers {
        self.reachable_handlers(crate::sym!("trait_mod:<is>"))
    }

    /// The candidates of the trait handler `family` registered or imported now.
    // Cost: O(f), f = registered routines.
    fn reachable_handlers(&self, family: Symbol) -> Handlers {
        let mut handlers = Handlers {
            open: self.imported_trait_dispatcher(family.as_str()).is_some()
                || self.lexical_trait_dispatcher(family).is_some(),
            ..Default::default()
        };
        for (key, def) in self.types.routines().functions.iter_materialized() {
            if dispatch_resolve::function_key_base_sym(*key) == family {
                handlers.add(&def.param_defs);
            }
        }
        handlers
    }

    /// Whether a `trait_mod:<does>` is registered or imported now.
    // Cost: O(f), f = registered routines.
    pub(super) fn reaches_does_handler(&self) -> bool {
        let family = crate::sym!("trait_mod:<does>");
        self.imported_trait_dispatcher(family.as_str()).is_some()
            || self.lexical_trait_dispatcher(family).is_some()
            || self
                .types
                .routines()
                .functions
                .iter_materialized()
                .any(|(key, _)| dispatch_resolve::function_key_base_sym(*key) == family)
    }

    /// The `is` traits a declaration in the code of an `EVAL` may name, or
    /// `None` when they are not all known.
    // Cost: O(n + f), n = size of the unit's AST, f = registered routines.
    pub(super) fn eval_is_traits(&self, stmts: &[Stmt]) -> Option<HashSet<String>> {
        let mut taken = unit_is_traits(stmts)?;
        let outer = self.reachable_is_handlers();
        taken.extend(outer.taken);
        (!outer.open).then_some(taken)
    }

    // Cost: as its two callers.
    fn check_unknown_traits(&self, stmts: &[Stmt], in_eval: bool) -> Result<(), RuntimeError> {
        let mut handlers = Handlers::default();
        walk_stmts(&mut handlers, stmts);
        if handlers.open {
            return Ok(());
        }
        let mut checker = UnknownTraits {
            interp: self,
            handlers,
            declared: Handlers::default(),
            outer: in_eval.then(Default::default),
            will_declared: Handlers::default(),
            own_types: crate::runtime::eval_check::unit_declared_types(stmts).types,
            line: 0,
            found: None,
        };
        walk_stmts(&mut checker, stmts);
        checker.found.map_or(Ok(()), Err)
    }
}
