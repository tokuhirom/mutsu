//! The type-name scans behind the compile-time type checks of a unit
//! (`eval_check.rs`): which types it declares, which `use lib` paths it adds,
//! and the checks over parameter types, type arguments, `trusts` targets and
//! inheritance from a type capture. Every walk is the typed AST visitor
//! (ADR-0137).
//!
//! A type capture (`::T`) is in scope for the body of whatever declares it —
//! a routine, method or block signature, or a role's type parameters — so
//! the scans that judge a type name keep a stack of the captures in scope.

use super::*;
use crate::ast::{ParamDef, Stmt};
use crate::value::HostValueExt;
use crate::ast_visit::{Visit, walk_expr, walk_param, walk_signature_decl, walk_stmt, walk_stmts};

/// The signatures a statement introduces for its own body.
fn stmt_signatures(stmt: &Stmt) -> Vec<&[ParamDef]> {
    match stmt {
        Stmt::SubDecl {
            param_defs,
            signature_alternates,
            ..
        } => std::iter::once(param_defs.as_slice())
            .chain(signature_alternates.iter().map(|(_, defs)| defs.as_slice()))
            .collect(),
        Stmt::MethodDecl { param_defs, .. }
        | Stmt::TokenDecl { param_defs, .. }
        | Stmt::RuleDecl { param_defs, .. }
        | Stmt::ProtoDecl { param_defs, .. }
        | Stmt::Whenever { param_defs, .. } => vec![param_defs.as_slice()],
        Stmt::RoleDecl {
            type_param_defs, ..
        } => vec![type_param_defs.as_slice()],
        Stmt::For {
            param_def,
            params_def,
            ..
        } => param_def
            .as_ref()
            .as_ref()
            .map(std::slice::from_ref)
            .into_iter()
            .chain(std::iter::once(params_def.as_slice()))
            .collect(),
        _ => Vec::new(),
    }
}

/// The type captures (`::T`) a list of signatures declares, those of nested
/// signatures (`@a (::T $x)`) and the sigilless parameters (`\T`) included: such
/// a parameter may hold a type.
fn signature_captures<'a>(sigs: impl IntoIterator<Item = &'a [ParamDef]>) -> Vec<String> {
    let mut names = Vec::new();
    for pd in sigs.into_iter().flatten() {
        if let Some(name) = pd.captured_type_name()
            && !name.is_empty()
            && !crate::qualified::is_qualified_str(name)
        {
            names.push(name.to_string());
        }
        if pd.sigilless {
            names.push(pd.name.clone());
        }
        for nested in [&pd.sub_signature, &pd.outer_sub_signature]
            .into_iter()
            .flatten()
        {
            names.extend(signature_captures([nested.as_slice()]));
        }
    }
    names
}

/// The type captures in scope at the current node.
#[derive(Default)]
pub(super) struct Captures {
    names: Vec<String>,
}

impl Captures {
    // Cost: O(k), k = captures in scope.
    pub(super) fn contains(&self, name: &str) -> bool {
        self.names.iter().any(|n| n == name)
    }

    /// Runs `f` with `added` pushed onto the captures in scope.
    fn scoped<V>(
        v: &mut V,
        captures: impl Fn(&mut V) -> &mut Captures,
        added: Vec<String>,
        f: impl FnOnce(&mut V),
    ) {
        let mark = captures(v).names.len();
        captures(v).names.extend(added);
        f(v);
        captures(v).names.truncate(mark);
    }
}

/// Every type, package and class name a unit declares, anywhere in it.
#[derive(Default)]
pub(super) struct DeclaredTypes {
    /// Type-like names (class, role, grammar, enum and its keys, subset,
    /// constants).
    pub(super) types: HashSet<String>,
    /// `module`/`package` names: not type-like.
    pub(super) packages: HashSet<String>,
    /// Plain classes: type-like but not parametric.
    pub(super) classes: HashSet<String>,
    /// A `use`d module computes its import set in a `sub EXPORT` hook, so the
    /// names the unit imports are not known before it runs (#11062).
    pub(super) imports_through_export_hook: bool,
}

/// Record a declared type/package name under every spelling it is reachable by.
///
/// `class GLOBAL::Foo` declares `Foo` in the global namespace (class/role
/// registration strips the prefix), so a later `sub f(Foo $x)` must not be
/// rejected as an invalid typename. The prefixed spelling is kept too — a
/// parameter may legitimately be written `GLOBAL::Foo`.
fn insert_declared_name(out: &mut HashSet<String>, name: &str) {
    if let Some(stripped) = name.strip_prefix("GLOBAL::") {
        out.insert(stripped.to_string());
    }
    out.insert(name.to_string());
}

/// Adds the type names a `use`d module provides to the set, and returns whether
/// the module computes its import set in a `sub EXPORT` hook. Its arguments
/// are the module, the `use`'s import tags (`None` for a `need`, which imports
/// nothing) and the set.
pub(super) type HarvestFn<'a> = dyn Fn(&str, Option<&[String]>, &mut HashSet<String>) -> bool + 'a;

/// Collects [`DeclaredTypes`], and — given an interpreter — the types each
/// `use`d module's source declares (`harvest`). Declarations are collected
/// scope-blind: a type declared anywhere only ever widens what the checks
/// accept.
pub(super) struct TypeDecls<'a> {
    pub(super) harvest: Option<&'a HarvestFn<'a>>,
    pub(super) out: DeclaredTypes,
}

impl<'ast> Visit<'ast> for TypeDecls<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        self.collect_declared(stmt);
        walk_stmt(self, stmt);
    }

    fn visit_signature_decl(&mut self, declaration: &'ast crate::ast::SignatureDecl) {
        let captured = crate::rakuast::signature_expand::captured_names(declaration);
        self.out.types.extend(captured);
        walk_signature_decl(self, declaration);
    }
}

impl TypeDecls<'_> {
    /// The names `stmt` itself declares, not those of its children.
    // Cost: O(1) plus the harvest of a `use`d module.
    pub(super) fn collect_declared(&mut self, stmt: &Stmt) {
        let out = &mut self.out;
        match stmt {
            // An `import` of a module a `need` loaded imports what a `use`
            // with the same tags would (`need M; import M; T`).
            Stmt::Use { module, tags, .. } | Stmt::Import { module, tags, .. } => {
                // A module's own package is no type; `Test` is not harvested.
                if module == "Test" {
                    insert_declared_name(&mut out.packages, module);
                }
                if let Some(harvest) = self.harvest
                    && harvest(module, Some(tags), &mut out.types)
                {
                    out.imports_through_export_hook = true;
                }
            }
            // `need` loads without importing, so an export hook never runs,
            // and a type the module declares is known only by its qualified
            // name (`M::Plain`): rakudo rejects a bare `Plain` parameter type
            // after `need M` (#19978).
            Stmt::Need { module } => {
                if let Some(harvest) = self.harvest {
                    let mut declared = HashSet::new();
                    harvest(module, None, &mut declared);
                    let package = crate::symbol::Symbol::intern(module);
                    for name in declared {
                        if crate::qualified::is_qualified_str(&name) {
                            insert_declared_name(&mut out.types, &name);
                        } else {
                            let qualified = crate::qualified::qualified(
                                package,
                                crate::symbol::Symbol::intern(&name),
                            );
                            insert_declared_name(&mut out.types, qualified.as_str());
                        }
                    }
                }
            }
            Stmt::ClassDecl {
                name,
                body,
                parents,
                does_parents,
                ..
            } => {
                // A plain `class` is type-like but NOT parametric (parameterizing
                // it with `[T]`/`of T` is X::NotParametric); roles ARE parametric.
                // So is a class with its own `method ^parameterize` (upstream
                // NativeCall's `CArray`), whose `C[T]` calls that meta-method,
                // and one that inherits it (`class M is Hash`).
                insert_declared_name(&mut out.types, name.as_str());
                let parametric = body.iter().any(
                    |s| matches!(s, Stmt::MethodDecl { name, .. } if *name == crate::sym!("^parameterize")),
                ) || parents.iter().any(|parent| {
                    !does_parents.contains(parent)
                        && !out.classes.contains(parent)
                        && (crate::runtime::runtime_class_query::is_parametric_builtin_type_name(
                            parent,
                        ) || !crate::known_types::is_known_type_constraint(parent))
                });
                if !parametric {
                    insert_declared_name(&mut out.classes, name.as_str());
                }
            }
            Stmt::RoleDecl { name, .. } | Stmt::SubsetDecl { name, .. } => {
                insert_declared_name(&mut out.types, name.as_str());
            }
            Stmt::EnumDecl { name, variants, .. } => {
                insert_declared_name(&mut out.types, name.as_str());
                // Enum values are valid value-params (`sub f(SomeEnumValue)`),
                // and serve as suggestions for a mistyped one.
                // A computed body (`(:30SLA, slip <SLB>)`) holds its values in the
                // `__DYNAMIC__` entry: the shared helper reads them out.
                for vname in crate::parser::enum_value_names(variants) {
                    out.types.insert(vname);
                }
            }
            Stmt::Package { name, kind, .. } => {
                // `module`/`package` are not type-like (a parameter typed by one
                // is X::Parameter::BadType); `grammar` is a real type.
                if matches!(
                    kind,
                    crate::ast::PackageKind::Module | crate::ast::PackageKind::Package
                ) {
                    insert_declared_name(&mut out.packages, name.as_str());
                } else {
                    insert_declared_name(&mut out.types, name.as_str());
                }
            }
            // `constant HANDLE = uint32;` aliases a type, and the alias is usable
            // wherever a type name is (`sub GetProcessHeap(--> HANDLE)`, which is
            // how C bindings spell their platform types). A constant bound to a
            // *value* is just as valid there: rakudo turns `sub f(TAU)` /
            // `sub f(TAU $x)` into a value constraint (the value's type plus a
            // smartmatch against it), which the binder resolves from the
            // constant at dispatch time -- `secp256k1`'s
            // `multi infix:<*>(Int $n, G)` special-cases its generator point
            // that way. So every sigilless `constant` name is recorded; whether
            // it names a type or a value is decided when it is bound.
            Stmt::VarDecl {
                name,
                custom_traits,
                constant: Some(crate::ast::ConstantSigil::Term),
                ..
            } if name.starts_with(|c: char| c.is_ascii_uppercase() || c.is_ascii_lowercase()) =>
            {
                insert_declared_name(&mut out.types, name);
            }
            // `my ::T $x` declares the captured type `T`.
            Stmt::VarDecl {
                type_constraint: Some(tc),
                ..
            } if let Some(captured) = crate::qualified::type_capture_name(tc) => {
                out.types.insert(captured.to_string());
            }
            // `require M <T>` declares each sigil-less name it lists when the
            // unit is compiled; the import binds it when the statement runs.
            Stmt::Expr(expr) => {
                if let Some(symbols) = crate::compiler::Compiler::static_require_import(expr) {
                    for symbol in symbols
                        .iter()
                        .filter(|s| !s.starts_with(['$', '@', '%', '&']))
                    {
                        insert_declared_name(&mut out.types, symbol);
                    }
                }
            }
            _ => {}
        }
    }
}

/// The literal paths every `use lib ...` in a unit adds to the search path.
pub(super) struct UseLibDirs<'a> {
    pub(super) file: Option<&'a str>,
    pub(super) program: Option<&'a str>,
    pub(super) out: Vec<String>,
}

impl UseLibDirs<'_> {
    /// Folds each path of one `use lib` argument.
    fn push_paths(&mut self, expr: &Expr) {
        for arg in crate::parser::use_lib_args(expr) {
            if let Some(path) = crate::parser::fold_use_lib_path(arg, self.file, self.program) {
                self.out.push(path);
            }
        }
    }
}

impl<'ast> Visit<'ast> for UseLibDirs<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::Use {
            module,
            arg: Some(arg),
            ..
        } = stmt
            && module == "lib"
        {
            self.push_paths(arg);
        }
        walk_stmt(self, stmt);
    }
}

/// Validates the parameter and return types of every `sub` against the
/// unit's declared types, with the enclosing type captures in scope.
pub(super) struct SubParamTypes<'a> {
    pub(super) interp: &'a Interpreter,
    /// The unit being checked, whose declared types (its `use`d modules'
    /// included) are collected on first need.
    pub(super) unit: &'a [Stmt],
    /// [`Interpreter::eval_declared_types`] of `unit`. Collecting it reads the
    /// source of every `use`d module, so it waits for the first routine that
    /// actually names a type: a unit whose routines constrain nothing (or that
    /// has none) never pays for it (#12026).
    pub(super) declared: std::cell::OnceCell<DeclaredTypes>,
    /// The part of `declared` the unit itself writes, which no module source is
    /// read for.
    pub(super) own: std::cell::OnceCell<DeclaredTypes>,
    pub(super) captures: Captures,
    pub(super) error: Option<RuntimeError>,
}

impl SubParamTypes<'_> {
    fn validate_sub(&mut self, stmt: &Stmt) -> Result<(), RuntimeError> {
        let Stmt::SubDecl {
            param_defs,
            return_type,
            ..
        } = stmt
        else {
            return Ok(());
        };
        // Neither validation reads the declared types without a type to check.
        if return_type.is_none() && param_defs.iter().all(|p| p.type_constraint.is_none()) {
            return Ok(());
        }
        let in_scope: HashSet<String> = self.captures.names.iter().cloned().collect();
        // The names a module declares can only accept a plain type name: most
        // signatures name core types, or the unit's own, and pass without them.
        // A parameterized name is refused when a module declares its base as a
        // plain class, and a qualified one is looked up in the packages.
        let plain = |name: &str| !name.contains('[') && !crate::qualified::is_qualified_str(name);
        if param_defs
            .iter()
            .filter_map(|p| p.type_constraint.as_deref())
            .all(plain)
        {
            let own = self
                .own
                .get_or_init(|| {
                let decls = TypeDecls {
                    harvest: None,
                    out: DeclaredTypes::default(),
                };
                scan(decls, self.unit).out
            });
            if self
                .validate_against(stmt, own, &in_scope)
                .is_ok()
            {
                return Ok(());
            }
        }
        let declared = self
            .declared
            .get_or_init(|| self.interp.eval_declared_types(self.unit));
        self.validate_against(stmt, declared, &in_scope)
    }

    /// [`Self::validate_sub`] with `d` as the types that are declared.
    // Cost: O(p), p = parameters of the sub.
    fn validate_against(
        &self,
        stmt: &Stmt,
        d: &DeclaredTypes,
        in_scope: &HashSet<String>,
    ) -> Result<(), RuntimeError> {
        let Stmt::SubDecl {
            param_defs,
            return_type,
            body,
            ..
        } = stmt
        else {
            return Ok(());
        };
        self.interp.validate_param_type_constraints(
            param_defs,
            &d.types,
            &d.packages,
            &d.classes,
            in_scope,
        )?;
        let via_trait = crate::ast::routine_trait::return_type_is_trait(body);
        self.interp.validate_return_type_constraint(
            return_type.as_deref(),
            param_defs,
            &d.types,
            via_trait,
            in_scope,
        )
    }
}

impl<'ast> Visit<'ast> for SubParamTypes<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.error.is_some() {
            return;
        }
        match stmt {
            // Deliberate stop (kept from the original walk): a type body's
            // routines may forward-reference the enclosing type, and a role's
            // routines its type parameters, before either is registered.
            Stmt::ClassDecl { .. } | Stmt::RoleDecl { .. } | Stmt::AugmentClass { .. } => {}
            _ => {
                if let Err(e) = self.validate_sub(stmt) {
                    self.error = Some(e);
                    return;
                }
                let added = signature_captures(stmt_signatures(stmt));
                Captures::scoped(self, |v| &mut v.captures, added, |v| walk_stmt(v, stmt));
            }
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.error.is_some() {
            return;
        }
        let added = expr_captures(expr);
        Captures::scoped(self, |v| &mut v.captures, added, |v| walk_expr(v, expr));
    }
}

/// The type captures an expression's signature declares for its body.
fn expr_captures(expr: &Expr) -> Vec<String> {
    match expr {
        Expr::AnonSubParams { param_defs, .. } => signature_captures([param_defs.as_slice()]),
        _ => Vec::new(),
    }
}

/// The refusal of a `+` or `**` parameter that cannot take a list.
// Cost: O(1).
fn quantifier_error(param: &ParamDef) -> Option<RuntimeError> {
    crate::ast::param_display::refused_quantifier(param).map(|(quantifier, sigil)| {
        RuntimeError::new(format!(
            "Parameter {quantifier} quantifier not applicable to sigil '{sigil}'"
        ))
    })
}

/// Rejects `class C is T {}` where `T` is a type capture in scope, and a `+`
/// or `**` parameter whose sigil cannot take a list.
#[derive(Default)]
pub(super) struct CaptureInheritance {
    captures: Captures,
    pub(super) error: Option<RuntimeError>,
}

impl CaptureInheritance {
    fn check_parents(&mut self, name: &str, parents: &[String]) {
        for parent in parents {
            let base = crate::qualified::type_capture_name(parent).unwrap_or(parent);
            if !self.captures.contains(base) {
                continue;
            }
            let child_display = if crate::anon_names::is_anon_class_name(name) {
                "<anon>".to_string()
            } else {
                name.to_string()
            };
            let msg = format!(
                "{base} does not support inheritance, so {child_display} cannot inherit from it"
            );
            let mut attrs = ValueMap::default();
            attrs.insert("child-typename".to_string(), Value::str(child_display));
            attrs.insert(
                "parent".to_string(),
                Value::package(crate::symbol::Symbol::intern(base)),
            );
            attrs.insert("message".to_string(), Value::str(msg));
            self.error = Some(RuntimeError::typed("X::Inheritance::Unsupported", attrs));
            return;
        }
    }
}

impl<'ast> Visit<'ast> for CaptureInheritance {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.error.is_some() {
            return;
        }
        if let Stmt::ClassDecl { name, parents, .. } = stmt {
            self.check_parents(name.as_str(), parents);
            if self.error.is_some() {
                return;
            }
        }
        let added = signature_captures(stmt_signatures(stmt));
        Captures::scoped(self, |v| &mut v.captures, added, |v| walk_stmt(v, stmt));
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.error.is_some() {
            return;
        }
        let added = expr_captures(expr);
        Captures::scoped(self, |v| &mut v.captures, added, |v| walk_expr(v, expr));
    }

    fn visit_param(&mut self, param: &'ast ParamDef) {
        if self.error.is_none() {
            self.error = quantifier_error(param);
        }
        walk_param(self, param);
    }
}

/// A type name of a declaration or signature that nothing declares, or that
/// is parameterized though it takes no parameters.
pub(crate) enum UndeclaredType {
    /// A type argument, `Numerix` of `my Array[Numerix] $x`.
    Argument(String),
    /// The type written before the declared name, with the declarator.
    Declaration {
        constraint: String,
        declarator: &'static str,
    },
    /// The type of an `of` trait, `my $x of Foo`.
    OfTrait(String),
    /// The key type of a hash, `my %h{Foo}`.
    HashKey(String),
    /// The type of a parameter, `-> Foo $x { }`.
    Parameter(String),
    /// The type a method returns, `method m(--> Foo) { }`, or a class trusts.
    Return(String),
    /// The parent `parent` of the class or role `child`, `class A is Foo { }`.
    Parent { child: String, parent: String },
    /// A class where a role belongs, `composer` of `class target does List { }`.
    NotComposable { composer: String, target: String },
    /// A type that takes no parameters and is given some, `List[Int]`
    /// (#23396).
    NotParametric(String),
}

/// The first undeclared type of a unit.
pub(crate) struct UndeclaredTypeUse {
    pub(super) found: UndeclaredType,
    /// The line of the statement that names it.
    pub(super) line: i64,
    /// The unit's types visible there, which the error may suggest.
    pub(super) in_scope: Vec<String>,
}

/// Finds the first undeclared type a declaration, parameter or return type
/// names, itself or as an argument (`Array[Numerix]`).
pub(super) struct TypeArgs<'a> {
    pub(super) interp: &'a Interpreter,
    /// The type names visible at the statement being walked: those declared
    /// outside the unit, and the unit's own from their declaration to the end
    /// of its scope. rakudo resolves a type where it is written, so a
    /// type declared further down is not visible yet (#20084). A forward
    /// stub (`class B { ... }`) declares it.
    visible: HashSet<String>,
    /// The unit's own type names that are not visible here, even if the
    /// registry already holds them.
    pending: HashSet<String>,
    /// Every name that was visible at some point up to here. A `::`-qualified
    /// name reaches into a package that ended, and so does code in a package
    /// body (its package may be the same one, reopened).
    reached: HashSet<String>,
    /// The unit's packages, which the run time refuses as a type.
    packages: HashSet<String>,
    /// The visible names that end with the innermost statement list (`my
    /// class`) and with the innermost package body (`our`), innermost last.
    lexical: Vec<String>,
    packaged: Vec<String>,
    package_depth: usize,
    /// Judge the type a declaration itself names, not only type arguments.
    judge_declarations: bool,
    /// How many statement lists a `use` imports into the walk is in: what they
    /// see is not known, so nothing in them is judged.
    opaque: usize,
    /// The unit's own classes that take no parameters, declared so far.
    plain_classes: HashSet<String>,
    /// The visible enums, subsets and constants naming a type without
    /// parameters (`constant K = Int`), each with the name rakudo reports.
    plain_aliases: std::collections::HashMap<String, String>,
    /// The `is` traits a handler of the unit takes, which name no parent.
    /// `None` when what `is Foo` means on a class is not known.
    class_traits: Option<HashSet<String>>,
    /// The unit declares a `trait_mod:<does>` above, which may take a class.
    takes_does: bool,
    /// The classes and roles the walk is in, innermost last.
    enclosing: Vec<Symbol>,
    /// The classes a role met so far `hides`: it names each after `does` as
    /// well, though they are no roles.
    hidden_by_roles: HashSet<String>,
    captures: Captures,
    pub(super) found: Option<UndeclaredTypeUse>,
    /// The line of the statement being walked.
    line: i64,
}

/// The types the statements of `body` declare themselves.
// Cost: O(b), b = statements of `body`.
fn types_declared_in(body: &[Stmt]) -> HashSet<String> {
    let mut own = TypeDecls {
        harvest: None,
        out: DeclaredTypes::default(),
    };
    for stmt in body {
        own.collect_declared(stmt);
    }
    own.out.types
}

/// Whether a statement of `body` declares the type `name`, which may be spelled
/// with the package the body is of (`A::In` for the `In` in `class A`).
// Cost: O(b), b = statements of `body`.
fn body_declares(body: &[Stmt], name: &str) -> bool {
    let last = crate::qualified::unqualified_part(Symbol::intern(name));
    types_declared_in(body)
        .iter()
        .any(|own| own == name || own == last.as_str())
}

/// Whether the type declaration `stmt` is lexically scoped (`my`), and whether
/// it exports its name. `None` for any other statement.
// Cost: O(1).
fn type_decl_scope(stmt: &Stmt) -> Option<(bool, bool)> {
    match stmt {
        Stmt::ClassDecl {
            is_lexical,
            export_tags,
            ..
        } => Some((*is_lexical, export_tags.is_some())),
        Stmt::RoleDecl {
            is_lexical,
            is_export,
            ..
        } => Some((*is_lexical, *is_export)),
        Stmt::SubsetDecl {
            is_my, is_export, ..
        }
        | Stmt::EnumDecl {
            is_my, is_export, ..
        } => Some((*is_my, *is_export)),
        Stmt::Package { is_my, .. } => Some((*is_my, false)),
        _ => None,
    }
}

impl<'a> TypeArgs<'a> {
    /// `declared` holds every name the scan accepts; `own` those of them the
    /// unit itself declares, visible from their declaration on.
    // Cost: O(d), d = declared names.
    pub(super) fn new(
        interp: &'a Interpreter,
        declared: &HashSet<String>,
        own: DeclaredTypes,
        judge_declarations: bool,
    ) -> Self {
        let visible: HashSet<String> = declared.difference(&own.types).cloned().collect();
        let mut scan = TypeArgs {
            interp,
            reached: HashSet::new(),
            visible,
            pending: own.types,
            packages: own.packages,
            lexical: Vec::new(),
            packaged: Vec::new(),
            package_depth: 0,
            judge_declarations,
            opaque: 0,
            plain_classes: HashSet::new(),
            plain_aliases: std::collections::HashMap::new(),
            class_traits: None,
            takes_does: false,
            enclosing: Vec::new(),
            hidden_by_roles: HashSet::new(),
            captures: Captures::default(),
            found: None,
            line: 1,
        };
        for name in scan.visible.clone() {
            scan.reach(&name);
        }
        scan
    }

    /// Judges the parents of the classes of the mainline `stmts` too.
    // Cost: O(n), n = size of the unit's AST.
    pub(super) fn judging_parents(mut self, stmts: &[Stmt]) -> Self {
        self.class_traits = super::unknown_traits::unit_is_traits(stmts);
        self
    }

    /// [`Self::judging_parents`] for the code of an `EVAL`, which may reach
    /// trait handlers outside it (#24578).
    // Cost: O(n), n = size of the unit's AST; O(f) more, f = registered
    // routines, when the unit declares a type.
    pub(super) fn judging_eval_parents(mut self, stmts: &[Stmt]) -> Self {
        if !self.pending.is_empty() {
            self.class_traits = self.interp.eval_is_traits(stmts);
        }
        self
    }

    /// Records `name` as a type a package body may see: the last part of a
    /// compound name (`subset Table::Position`) is one in the package `Table`.
    // Cost: O(n), n = the length of `name`.
    fn reach(&mut self, name: &str) {
        if crate::qualified::is_qualified_str(name) {
            let last = crate::qualified::unqualified_part(Symbol::intern(name));
            self.reached.insert(last.as_str().to_string());
        }
        self.reached.insert(name.to_string());
    }

    fn report(&mut self, found: UndeclaredType) {
        if self.found.is_none() && self.opaque == 0 {
            self.found = Some(UndeclaredTypeUse {
                found,
                line: self.line,
                in_scope: self.visible.iter().cloned().collect(),
            });
        }
    }

    fn check(&mut self, tc: Option<&str>) {
        if self.found.is_none()
            && let Some(tc) = tc
            && let Some(name) = self.interp.first_undeclared_type_arg(
                tc,
                &self.visible,
                &self.pending,
                &self.captures,
                |name| self.is_known(name),
            )
        {
            self.report(UndeclaredType::Argument(name));
        }
        if let Some(tc) = tc {
            self.check_parametric(tc);
        }
    }

    /// Refuses `tc` when a type in it that takes no parameters is given some
    /// (`List[Int]`, `Array[List[Int]]`).
    // Cost: O(n), n = the length of `tc`, plus a registry lookup per `[`.
    fn check_parametric(&mut self, tc: &str) {
        // A string argument may hold any text.
        if self.found.is_some() || tc.contains(['"', '\'', '<', '{']) {
            return;
        }
        for (open, _) in tc.match_indices('[') {
            let head = crate::type_smiley::strip_type_smiley(&tc[..open]);
            let start = head
                .rfind(|c: char| !c.is_alphanumeric() && !matches!(c, '_' | '-' | ':' | '\''))
                .map_or(0, |at| at + head[at..].chars().next().map_or(1, char::len_utf8));
            let base = &head[start..];
            if base.is_empty() || base.starts_with(':') || self.captures.contains(base) {
                continue;
            }
            let own = self.visible.contains(base)
                || self.plain_aliases.contains_key(base)
                || crate::qualified::is_qualified_str(base) && self.plain_classes.contains(base)
                || self.pending.contains(base)
                || self.reached.contains(base);
            // rakudo names the type a constant stands for.
            let plain = if own {
                self.plain_aliases
                    .get(base)
                    .map(String::as_str)
                    .or_else(|| self.plain_classes.contains(base).then_some(base))
            } else {
                (self.interp.is_non_parametric_type(base)
                    || self.interp.types.has_enum_type(base)
                    || self.interp.types.is_subset_type_name(base))
                .then_some(base)
            };
            if let Some(plain) = plain {
                self.report(UndeclaredType::NotParametric(plain.to_string()));
                return;
            }
        }
    }

    /// The type name `expr` is, as the parser spells one.
    // Cost: O(1).
    fn written_type_name(expr: &Expr) -> Option<String> {
        match expr {
            Expr::BareWord(name) => Some(name.to_string()),
            Expr::Literal(value) | Expr::ShadowableTermKeyword { value, .. } => match value.view() {
                crate::ast::LitView::Package(name) => Some(name.resolve()),
                // `Nil[0]`: rakudo names the parent of `Nil` that refuses.
                crate::ast::LitView::Nil => Some("Any".to_string()),
                _ => None,
            },
            _ => None,
        }
    }

    /// The name an `our` type declared here as `name` is known by.
    // Cost: O(d), d = enclosing packages.
    fn packaged_name(&self, name: Symbol) -> String {
        self.enclosing
            .iter()
            .chain([&name])
            .map(|part| part.as_str())
            .collect::<Vec<_>>()
            .join("::")
    }

    /// Records what `stmt` declares that takes no parameters: an enum, a
    /// subset, or a constant naming such a type. A role or class forgets a
    /// type of its name that another scope declared.
    // Cost: O(1) plus a registry lookup for a constant.
    fn note_plain_declaration(&mut self, stmt: &Stmt) {
        match stmt {
            Stmt::RoleDecl { name, .. } | Stmt::ClassDecl { name, .. } => {
                self.plain_aliases.remove(name.as_str());
                self.plain_classes.remove(name.as_str());
            }
            Stmt::EnumDecl { name, is_my, .. } | Stmt::SubsetDecl { name, is_my, .. } => {
                let bare = name.as_str().to_string();
                if *is_my || self.enclosing.is_empty() {
                    self.plain_aliases.insert(bare.clone(), bare);
                    return;
                }
                let full = self.packaged_name(*name);
                // rakudo knows an enum by its short name.
                let shown = match stmt {
                    Stmt::EnumDecl { .. } => bare.clone(),
                    _ => full.clone(),
                };
                self.plain_aliases.insert(full, shown.clone());
                self.plain_aliases.insert(bare, shown);
            }
            Stmt::VarDecl {
                name,
                expr,
                constant,
                ..
            } if constant.is_some() && !name.starts_with(['$', '@', '%', '&']) => {
                let Some(target) = Self::written_type_name(expr) else {
                    return;
                };
                let target = crate::type_smiley::strip_type_smiley(&target);
                let named = if let Some(named) = self.plain_aliases.get(target) {
                    named.clone()
                } else if self.plain_classes.contains(target)
                    || crate::known_types::is_non_parametric_builtin_type_name(target)
                        && !self.visible.contains(target)
                        && !self.pending.contains(target)
                {
                    target.to_string()
                } else {
                    return;
                };
                self.plain_aliases.insert(name.clone(), named);
            }
            _ => {}
        }
    }

    /// Refuses `expr` when it gives a type name arguments (`Int[0]`, also
    /// none, `Int[]`) that the type does not take.
    // Cost: as `check_parametric`; O(1) for any other expression.
    fn check_subscripted_type(&mut self, expr: &Expr) {
        let target = match expr {
            // `Int.[0]` reads an element, as `$t[0]` does.
            Expr::Index {
                spelling: crate::ast::IndexSpelling::DottedBareword,
                ..
            } => return,
            Expr::Index {
                target,
                is_positional: true,
                ..
            }
            | Expr::MultiDimIndex {
                target,
                is_positional: true,
                ..
            }
            | Expr::ZenSlice(target) => &**target,
            _ => return,
        };
        let Some(name) = Self::written_type_name(target) else {
            return;
        };
        // Any other type is judged when the subscript runs: what the word
        // names may be a sub of this unit (a session's `sub Out` beside the
        // running program's class `Out`).
        let base = crate::type_smiley::strip_type_smiley(&name);
        if self.plain_classes.contains(base)
            || crate::known_types::is_non_parametric_builtin_type_name(base)
        {
            self.check_parametric(&format!("{name}["));
        }
    }

    /// Whether `name`, a plain or `::`-qualified type name, may name a type here.
    // Cost: a few set, registry and environment probes.
    fn is_known(&self, name: &str) -> bool {
        if self.captures.contains(name)
            || self.visible.contains(name)
            || self.packages.contains(name)
            || crate::known_types::is_known_type_constraint(name)
        {
            return true;
        }
        if crate::qualified::is_qualified_str(name) {
            return self
                .interp
                .qualified_param_type_is_known(name, &self.reached, &self.packages)
                || super::undeclared_decl_type::is_setting_only_type(name);
        }
        if self.package_depth > 0 && self.reached.contains(name) {
            return true;
        }
        !self.pending.contains(name) && self.interp.may_name_declaration_type(name)
            || super::undeclared_decl_type::is_setting_only_type(name)
    }

    /// Judges the type `tc` a declaration names, then its key type.
    // Cost: O(n) plus the probes of `is_known`, n = the length of `tc`.
    fn check_declared(&mut self, tc: &str, found: impl FnOnce(String) -> UndeclaredType) {
        if !self.judge_declarations || self.found.is_some() {
            return;
        }
        if let Some(name) = super::undeclared_decl_type::nominal_name(tc)
            && !self.is_known(name)
        {
            self.report(found(tc.to_string()));
            return;
        }
        if let Some(key) = super::undeclared_decl_type::written_key_type(tc) {
            self.check_key(key);
        }
    }

    /// Judges the return type `tc` of a routine with the body `body`.
    // Cost: O(b) plus the cost of `check_declared`, b = statements in the body.
    fn check_returned(&mut self, tc: &str, body: &[Stmt]) {
        if crate::ast::routine_trait::return_type_is_trait(body) {
            self.check_declared(tc, UndeclaredType::OfTrait);
        } else {
            self.check_declared(tc, UndeclaredType::Return);
        }
    }

    /// Judges the names a class header composes or hides (`does Foo`, `hides
    /// Foo`). One that `body` declares belongs to an `also does` in it.
    // Cost: O(b) plus the probes of `is_known` per name, b = size of the body.
    fn check_composed<'n>(&mut self, names: impl Iterator<Item = &'n String>, body: &[Stmt]) {
        let mut inner: Option<HashSet<String>> = None;
        for name in names {
            let Some(base) = super::undeclared_decl_type::nominal_name(name) else {
                continue;
            };
            if self.is_known(base) {
                continue;
            }
            let inner = inner.get_or_insert_with(|| types_declared_in(body));
            if !inner.contains(base) {
                self.check_declared(name, UndeclaredType::OfTrait);
            }
        }
    }

    /// Judges `role`, which `target` does: a class is no role.
    // Cost: O(n) plus a few set and registry probes, n = the length of `role`.
    fn check_role(&mut self, target: Symbol, role: &str) {
        if !self.judge_declarations {
            return;
        }
        let Some(base) = super::undeclared_decl_type::nominal_name(role) else {
            return;
        };
        let own = |names: &HashSet<String>| names.contains(base);
        let is_class = if own(&self.visible) {
            own(&self.plain_classes)
        } else {
            !own(&self.pending)
                && !own(&self.reached)
                && !own(&self.packages)
                && !self.captures.contains(base)
                && self.interp.types.names_a_class(base)
        };
        if is_class && !self.takes_does && !self.interp.reaches_does_handler() {
            self.report(UndeclaredType::NotComposable {
                composer: base.to_string(),
                target: crate::value::user_facing_type_name(target.as_str()).into_owned(),
            });
        }
    }

    /// Judges the role of `my $x does Foo`, whose steps
    /// `ast::var_does::expand` makes.
    // Cost: O(1), besides `check_role`.
    fn check_variable_role(&mut self, steps: &[Stmt]) {
        if let [Stmt::VarDecl { .. }, Stmt::Expr(Expr::Binary { op, right, .. }), ..] = steps
            && matches!(op, crate::token_kind::TokenKind::Ident(word) if word == "does")
            && let Expr::BareWord(role) = right.as_ref()
        {
            self.check_role(crate::sym!("a variable"), role);
        }
    }

    /// Judges `parent`, which `child` inherits from (`is Foo`).
    // Cost: O(n) plus the probes of `is_known`, n = the length of `parent`.
    fn check_parent(&mut self, child: Symbol, parent: &str) {
        let Some(traits) = &self.class_traits else {
            return;
        };
        if let Some(base) = super::undeclared_decl_type::nominal_name(parent)
            && !traits.contains(base)
            && base != super::implementation_detail_types::TRAIT_NAME
            && !super::registration_class_parents::is_builtin_parent(base)
            && !self.is_known(base)
        {
            self.report(UndeclaredType::Parent {
                child: crate::value::user_facing_type_name(child.as_str()).into_owned(),
                parent: parent.to_string(),
            });
        }
    }

    // Cost: as `is_known`.
    fn check_key(&mut self, key: &str) {
        if self.judge_declarations
            && let Some(name) = super::undeclared_decl_type::nominal_name(key)
            && !self.is_known(name)
        {
            self.report(UndeclaredType::HashKey(name.to_string()));
        }
    }

    /// Ends the visibility of the names recorded in `list` past `mark`.
    // Cost: O(k), k = the names recorded since.
    fn end_scope(&mut self, list: impl Fn(&mut Self) -> &mut Vec<String>, mark: usize) {
        for name in list(self).split_off(mark) {
            self.visible.remove(&name);
            self.plain_aliases.remove(&name);
            self.pending.insert(name);
        }
    }

    /// Makes the names `stmt` declares visible, to the end of their scope.
    // Cost: O(d), d = the names it declares.
    fn declare(&mut self, stmt: &Stmt) {
        let mut own = TypeDecls {
            harvest: None,
            out: DeclaredTypes::default(),
        };
        own.collect_declared(stmt);
        let scope = type_decl_scope(stmt);
        for name in own.out.types {
            self.pending.remove(&name);
            self.plain_aliases.remove(&name);
            self.reach(&name);
            if !self.visible.insert(name.clone()) {
                continue;
            }
            match scope {
                Some((true, _)) => self.lexical.push(name),
                Some((false, false)) if self.package_depth > 0 => self.packaged.push(name),
                _ => {}
            }
        }
        self.note_plain_declaration(stmt);
        // `my ::K $x` declares the capture `K` in the scope.
        if let Stmt::VarDecl {
            type_constraint: Some(tc),
            ..
        } = stmt
            && let Some(captured) = crate::qualified::type_capture_name(tc)
        {
            self.visible.insert(captured.to_string());
        }
        // `my \T = Int` declares a term, which may hold a type.
        if let Stmt::VarDecl { name, marks, .. } = stmt
            && (marks.sigilless_decl || marks.term != crate::ast::var_marks::TermMark::No)
        {
            self.visible.insert(name.clone());
        }
    }

    /// The types a declaration statement names.
    // Cost: O(n) plus a few probes, n = the length of its type.
    fn check_statement(&mut self, stmt: &Stmt) {
        // `my %h is Hash[Foo]`, `my %h is Map[Int]`.
        if let Stmt::VarDecl { custom_traits, .. } = stmt {
            for (name, _) in custom_traits {
                if name.starts_with(char::is_uppercase) && name.ends_with(']') {
                    self.check(Some(name));
                }
            }
        }
        match stmt {
            Stmt::VarDecl {
                name,
                type_constraint: Some(tc),
                is_state,
                is_our,
                marks,
                ..
            } => {
                let parameter =
                    marks.pointy_param || marks.pointy_native_param || marks.pointy_copy
                        // `my ($a, Foo $x)` declares by a signature.
                        || marks.type_in_signature;
                // `my Foo &f` constrains what the routine returns.
                let returned = name
                    .starts_with('&')
                    .then(|| tc.strip_prefix("Callable[")?.strip_suffix(']'))
                    .flatten();
                if parameter {
                    self.check_declared(tc, UndeclaredType::Parameter);
                } else if marks.type_from_of {
                    self.check_declared(returned.unwrap_or(tc), UndeclaredType::OfTrait);
                } else if !marks.type_from_trait {
                    let declarator = match (is_state, is_our) {
                        (true, _) => "state",
                        (_, true) => "our",
                        _ => "my",
                    };
                    self.check_declared(returned.unwrap_or(tc), |constraint| {
                        UndeclaredType::Declaration {
                            constraint,
                            declarator,
                        }
                    });
                }
                self.check(Some(tc));
            }
            Stmt::ClassDecl {
                name,
                parents,
                does_parents,
                hidden_parents,
                body_parents,
                body,
                marks,
                is_lexical,
                ..
            } => {
                for role in does_parents {
                    self.check_role(*name, role);
                }
                self.check_composed(does_parents.iter().chain(hidden_parents), body);
                for parent in parents {
                    if does_parents.contains(parent)
                        || hidden_parents.contains(parent)
                        // `also is Foo` may name a type the body declares.
                        || (body_parents.contains(parent)
                            && body_declares(body, parent))
                    {
                        continue;
                    }
                    let written = marks
                        .parent_spellings
                        .iter()
                        .find(|(qualified, _)| qualified == parent)
                        .map_or(parent, |(_, written)| written);
                    self.check_parent(*name, written);
                }
                // A class with a role, or with a parent that takes parameters
                // (`is Array`), may get them from it.
                if does_parents.is_empty()
                    && parents.iter().all(|parent| {
                        self.plain_classes.contains(parent)
                            || matches!(parent.as_str(), "List" | "Map" | "Any" | "Cool" | "Seq")
                                && !self.visible.contains(parent)
                                && !self.pending.contains(parent)
                    })
                {
                    let mut own = TypeDecls {
                        harvest: None,
                        out: DeclaredTypes::default(),
                    };
                    own.out.classes.extend(parents.iter().cloned());
                    own.collect_declared(stmt);
                    if own.out.classes.contains(name.as_str())
                        && !*is_lexical
                        && !self.enclosing.is_empty()
                    {
                        let full = self.packaged_name(*name);
                        self.plain_classes.insert(full);
                    }
                    self.plain_classes.extend(own.out.classes);
                }
                for parent in parents {
                    self.check_parametric(parent);
                }
            }
            Stmt::DoesDecl { name, from_is, .. } => {
                // `role R hides C` and `role R is hidden` are kept as marks here.
                let hidden = name
                    .as_str()
                    .strip_prefix(crate::meta_ns::MetaNs::RoleHides.prefix());
                if let Some(hidden) = hidden {
                    self.check_declared(hidden, UndeclaredType::OfTrait);
                } else if !name.as_str().starts_with("__mutsu_") {
                    if !*from_is {
                        if let Some(target) = self.enclosing.last()
                            && !self.hidden_by_roles.contains(name.as_str())
                        {
                            self.check_role(*target, name.as_str());
                        }
                        self.check_declared(name.as_str(), UndeclaredType::OfTrait);
                    } else if let Some(child) = self.enclosing.last() {
                        self.check_parent(*child, name.as_str());
                    }
                }
            }
            Stmt::SubDecl { name, .. } if *name == crate::sym!("trait_mod:<does>") => {
                self.takes_does = true;
            }
            Stmt::TrustsDecl { name } => {
                self.check_declared(name.as_str(), UndeclaredType::Return);
            }
            Stmt::SubsetDecl {
                base,
                base_is_explicit,
                ..
            } => {
                if *base_is_explicit {
                    self.check_declared(base, UndeclaredType::OfTrait);
                }
                self.check_parametric(base);
            }
            Stmt::HasDecl {
                type_constraint,
                type_smiley,
                hash_key_type,
                is_embedded,
                is_our,
                is_my,
                unknown_traits,
                ..
            } => {
                for (_, role, _) in unknown_traits.iter().filter(|(kind, ..)| kind == "does") {
                    self.check_role(crate::sym!("an attribute"), role);
                }
                if let Some(tc) = type_constraint {
                    let declarator = match (is_embedded, is_our, is_my) {
                        (true, _, _) => "HAS",
                        (_, true, _) => "our",
                        (_, _, true) => "my",
                        _ => "has",
                    };
                    let found = |constraint| UndeclaredType::Declaration {
                        constraint,
                        declarator,
                    };
                    match type_smiley {
                        Some(smiley) if !tc.contains(['(', '[', ':']) => {
                            self.check_declared(&format!("{tc}:{smiley}"), found)
                        }
                        _ => self.check_declared(tc, found),
                    }
                }
                self.check(type_constraint.as_deref());
                if let Some(key) = hash_key_type {
                    self.check_key(key);
                }
                self.check(hash_key_type.as_deref());
            }
            _ => {}
        }
    }
}

impl<'ast> Visit<'ast> for TypeArgs<'_> {
    fn visit_stmts(&mut self, body: &'ast [Stmt]) {
        let mark = self.lexical.len();
        let opaque = usize::from(super::undeclared_names::imports_into(body));
        self.opaque += opaque;
        walk_stmts(self, body);
        self.opaque -= opaque;
        self.end_scope(|v| &mut v.lexical, mark);
    }

    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found.is_some() {
            return;
        }
        if let Stmt::SetLine(n, _) = stmt {
            self.line = *n;
        }
        // A desugared group declares in the scope it stands in.
        if let crate::ast::sequence!(stmts) = stmt {
            self.check_variable_role(stmts);
            walk_stmts(self, stmts);
            return;
        }
        // A type is visible inside its own declaration (`class A { has
        // Array[A] $.next }`) and after it.
        self.declare(stmt);
        self.check_statement(stmt);
        // The return type of a block behind `if`, `for` and the like.
        if let Some(tc) = crate::ast::block_return::declared(std::slice::from_ref(stmt)) {
            self.check(Some(tc));
            self.check_declared(tc, UndeclaredType::Return);
        }
        // What a `unit` package declares stays visible: nothing follows it.
        let package = matches!(
            stmt,
            Stmt::Package { is_unit: false, .. }
                | Stmt::ClassDecl { is_unit: false, .. }
                | Stmt::RoleDecl { .. }
        ) || matches!(stmt, Stmt::AugmentClass { .. });
        let mark = self.packaged.len();
        self.package_depth += usize::from(package);
        let entered = match stmt {
            Stmt::ClassDecl { name, .. }
            | Stmt::RoleDecl { name, .. }
            | Stmt::Package { name, .. } => Some(*name),
            _ => None,
        };
        self.enclosing.extend(entered);
        if let Stmt::RoleDecl { body, .. } = stmt {
            let prefix = crate::meta_ns::MetaNs::RoleHides.prefix();
            let hidden = body.iter().filter_map(|stmt| match stmt {
                Stmt::DoesDecl { name, .. } => name.as_str().strip_prefix(prefix),
                _ => None,
            });
            self.hidden_by_roles.extend(hidden.map(str::to_string));
        }
        let added = signature_captures(stmt_signatures(stmt));
        Captures::scoped(
            self,
            |v| &mut v.captures,
            added,
            |v| {
                // A return type sees the signature's own captures.
                if let Stmt::SubDecl { return_type, .. } | Stmt::MethodDecl { return_type, .. } =
                    stmt
                {
                    v.check(return_type.as_deref());
                }
                // A sub's is judged with its signature (`SubParamTypes`).
                if let Stmt::MethodDecl {
                    return_type: Some(tc),
                    body,
                    ..
                }
                | Stmt::ProtoDecl {
                    return_type: Some(tc),
                    body,
                    ..
                } = stmt
                {
                    v.check_returned(tc, body);
                }
                walk_stmt(v, stmt)
            },
        );
        // What follows a `unit` package is its body.
        if entered.is_some() && package {
            self.enclosing.pop();
        }
        if package {
            self.package_depth -= 1;
            self.end_scope(|v| &mut v.packaged, mark);
        }
    }

    /// The types a declaration captures (`my (::T $x, T $y)`) are declared in
    /// the scope around it, from its own later elements on.
    fn visit_signature_decl(&mut self, declaration: &'ast crate::ast::SignatureDecl) {
        for name in crate::rakuast::signature_expand::captured_names(declaration) {
            if self.visible.insert(name.clone()) {
                self.lexical.push(name);
            }
        }
        walk_signature_decl(self, declaration);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found.is_some() {
            return;
        }
        // `:(Foo $x)` is a constant built from its parameters.
        if let Expr::Host(value) = expr
            && let Some(info) = crate::value::signature::extract_sig_info(value.value())
        {
            if let Some(defs) = &info.param_defs {
                let added = signature_captures([defs.as_slice()]);
                Captures::scoped(self, |v| &mut v.captures, added, |v| {
                    for param in defs.iter() {
                        v.visit_param(param);
                    }
                });
            }
            return;
        }
        self.check_subscripted_type(expr);
        let added = expr_captures(expr);
        Captures::scoped(
            self,
            |v| &mut v.captures,
            added,
            |v| {
                if let Expr::AnonSubParams {
                    return_type: Some(tc),
                    body,
                    ..
                } = expr
                {
                    v.check(Some(tc));
                    v.check_returned(tc, body);
                }
                walk_expr(v, expr)
            },
        );
    }

    fn visit_param(&mut self, param: &'ast ParamDef) {
        // A literal parameter (`-> 42 { }`) names no type.
        if let Some(tc) = &param.type_constraint
            && (!param.name.starts_with("__") || param.is_type_only())
        {
            self.check_declared(tc, UndeclaredType::Parameter);
        }
        self.check(param.type_constraint.as_deref());
        walk_param(self, param);
    }
}

/// Finds the first `trusts T` whose target names no declared or known type.
pub(super) struct Trusts<'a> {
    pub(super) interp: &'a Interpreter,
    pub(super) declared: &'a HashSet<String>,
    pub(super) found: Option<String>,
}

impl<'ast> Visit<'ast> for Trusts<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found.is_some() {
            return;
        }
        if let Stmt::TrustsDecl { name } = stmt {
            let target = name.resolve();
            let known = self.declared.contains(target.as_str())
                || self.interp.has_type(&target)
                || self.interp.is_resolvable_type(&target);
            if !known {
                self.found = Some(target.to_string());
                return;
            }
        }
        walk_stmt(self, stmt);
    }
}

/// Walks `stmts` with `v` (shorthand for the entry points).
pub(super) fn scan<'ast, V: Visit<'ast>>(mut v: V, stmts: &'ast [Stmt]) -> V {
    walk_stmts(&mut v, stmts);
    v
}
