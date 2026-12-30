//! The compile-time refusal of an attribute its class does not declare
//! (`class A { method m { $!nope } }`), and of one used where no `self` is
//! (`class A { has $.a; say $!a }`) (#24056).
//!
//! Rakudo resolves `$!nope` when the class is composed, so the program never
//! starts. The classes of a module are judged when they are registered
//! (`registration_class_attr.rs`).

use super::registration_class::AttrValidationCtx;
use super::registration_class_attr::undeclared_attr_symbol_error;
use super::*;
use crate::ast::method_sub_form::is_sub_form;
use crate::ast::{PackageKind, ParamDef, PhaserKind, RoutineDeclarator, attr_twigils};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_param, walk_stmt, walk_stmts};

/// The setting's roles that declare no attribute. Others do: `Enumeration` has
/// `$!key`, `Rational` has `$!numerator`, `Dateish` has `$!year`.
const BARE_ROLES: &[&str] = &[
    "Positional",
    "Associative",
    "Callable",
    "Iterable",
    "Iterator",
    "PredictiveIterator",
    "Numeric",
    "Real",
    "Stringy",
    "Sequence",
    "PositionalBindFailover",
];

/// What a class or role body says about the attributes its code may name.
#[derive(Default)]
struct DeclaredAttributes {
    /// The attributes by sigil and bare name.
    names: HashSet<(char, String)>,
    /// The roles the body composes.
    roles: Vec<String>,
    /// The unit declares the type, and does not only augment it: the
    /// attributes of a core type are not known.
    declared: bool,
    /// Something in it may add attributes the walk cannot see.
    open: bool,
}

impl<'ast> Visit<'ast> for DeclaredAttributes {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::HasDecl {
                name,
                sigil,
                unknown_traits,
                ..
            } => {
                self.names.insert((*sigil, name.resolve().to_string()));
                // Its handler gets the class.
                self.open |= !unknown_traits.is_empty();
            }
            Stmt::DoesDecl {
                name,
                from_is: false,
                ..
            } => self.roles.push(name.resolve().to_string()),
            Stmt::Phaser {
                kind: PhaserKind::Begin,
                ..
            } => self.open = true,
            // A nested type has attributes of its own.
            Stmt::ClassDecl { .. } | Stmt::RoleDecl { .. } | Stmt::AugmentClass { .. } => return,
            _ => {}
        }
        walk_stmt(self, stmt);
    }
}

/// Collects the attributes of the unit's classes and roles, by plain name.
/// Types of one name in several scopes are merged, which only widens what the
/// check accepts.
#[derive(Default)]
struct UnitAttributes {
    by_type: HashMap<String, DeclaredAttributes>,
    /// The unit has a method, in a type or not.
    has_method: bool,
    /// The unit has a `has`, in a type or not.
    has_attribute: bool,
}

impl UnitAttributes {
    // Cost: O(b), b = size of `body`.
    fn add(&mut self, name: &str, body: &[Stmt], composes: &[String]) -> &mut DeclaredAttributes {
        let entry = self.by_type.entry(plain_name(name)).or_default();
        walk_stmts(entry, body);
        entry.roles.extend(composes.iter().cloned());
        entry
    }

    /// The attributes the code of the type `name` may use; `None` when they are
    /// not all known. A class has those of its roles, a role only its own: the
    /// roles it does are composed into the class that does it.
    // Cost: O(r + a), r = roles reached, a = their attributes.
    fn visible_in(&self, name: &str, is_role: bool) -> Option<HashSet<(char, String)>> {
        let mut names = HashSet::new();
        let mut seen = HashSet::new();
        let mut queue = vec![plain_name(name)];
        while let Some(name) = queue.pop() {
            if !seen.insert(name.clone()) {
                continue;
            }
            match self.by_type.get(&name) {
                Some(found) if found.open || !found.declared => return None,
                Some(found) => {
                    names.extend(found.names.iter().cloned());
                    if !is_role {
                        queue.extend(found.roles.iter().map(|role| plain_name(role)));
                    }
                }
                None if BARE_ROLES.contains(&name.as_str()) => {}
                None => return None,
            }
        }
        Some(names)
    }
}

/// The last part of a type's name, without its parameters.
// Cost: O(n), n = the length of `name`.
fn plain_name(name: &str) -> String {
    let base = name.split('[').next().unwrap_or(name);
    let facing = crate::value::user_facing_type_name(base);
    crate::qualified::unqualified_part(Symbol::intern(&facing))
        .as_str()
        .to_string()
}

impl<'ast> Visit<'ast> for UnitAttributes {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::ClassDecl {
                name,
                parents,
                does_parents,
                body,
                marks,
                ..
            } => {
                // A module's declarator, or a trait whose handler gets the class.
                let open = marks.declarator.is_some()
                    || parents.iter().any(|parent| {
                        !does_parents.contains(parent)
                            && !parent.starts_with(char::is_uppercase)
                            && !crate::qualified::is_qualified_str(parent)
                    });
                let entry = self.add(name.as_str(), body, does_parents);
                entry.declared = true;
                entry.open |= open;
            }
            Stmt::RoleDecl {
                name,
                body,
                custom_traits,
                marks,
                ..
            } => {
                let open = marks.declarator.is_some() || !custom_traits.is_empty();
                let entry = self.add(name.as_str(), body, &[]);
                entry.declared = true;
                entry.open |= open;
            }
            Stmt::AugmentClass {
                name,
                body,
                does_roles,
                ..
            } => {
                let composes: Vec<String> =
                    does_roles.iter().map(|role| role.resolve().to_string()).collect();
                self.add(name.as_str(), body, &composes);
            }
            Stmt::MethodDecl { .. } => self.has_method = true,
            _ if is_sub_form(stmt) => self.has_method = true,
            Stmt::HasDecl { .. } => self.has_attribute = true,
            _ => {}
        }
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        self.has_method |= is_method_literal(expr);
        walk_expr(self, expr);
    }
}

/// Whether `expr` is `method { }` or `submethod { }`.
// Cost: O(1).
fn is_method_literal(expr: &Expr) -> bool {
    matches!(
        expr,
        Expr::AnonSubParams {
            declarator: RoutineDeclarator::Method | RoutineDeclarator::Submethod,
            ..
        }
    )
}

/// Whether `stmt` holds an attribute declaration of the class it stands in.
// Cost: O(n), n = size of `stmt`.
fn declares_attribute(stmt: &Stmt) -> bool {
    let mut own = DeclaredAttributes::default();
    own.visit_stmt(stmt);
    !own.names.is_empty()
}

/// The class or role whose body the walk is in.
struct Enclosing {
    /// `None` when its attributes are not all known.
    attributes: Option<HashSet<(char, String)>>,
    name: String,
    kind: &'static str,
}

/// Finds the first use of an attribute the enclosing class does not declare.
struct UndeclaredAttributes {
    unit: UnitAttributes,
    enclosing: Option<Enclosing>,
    /// The full names of the packages the walk is in.
    packages: Vec<String>,
    /// The kind of the innermost package that is no type; `None` in the
    /// mainline.
    package_kind: Option<PackageKind>,
    /// The walk is in a method that stands in no type, where no attribute is.
    /// Without a method there is no `self`, which is another error.
    in_typeless_method: bool,
    /// Whether such a method is judged.
    judges_methods: bool,
    /// Whether a `has` that stands in no type is judged.
    judges_declarations: bool,
    line: i64,
    found: Option<RuntimeError>,
}

impl UndeclaredAttributes {
    fn report(&mut self, mut error: RuntimeError) {
        if self.found.is_none() {
            error.set_code(Some(crate::value::RuntimeErrorCode::ParseGeneric));
            if self.line > 0 {
                error.set_line(Some(self.line as usize));
            }
            self.found = Some(error);
        }
    }

    /// Judges the attribute `name` (spelled with its `!`) of sigil `sigil`.
    // Cost: O(1) expected.
    fn check(&mut self, sigil: char, name: &str) {
        let Some(bare) = name.strip_prefix('!').filter(|bare| !bare.is_empty()) else {
            return;
        };
        if self.judges_methods && self.enclosing.is_none() && self.in_typeless_method {
            let error = match self.package_kind {
                Some(kind) => no_attributes_error(kind, format!("{sigil}!{bare}")),
                // Rakudo trips over the mainline here and says so.
                None => {
                    let message = "Cannot look up attributes in a RakuAST::Package type object. \
                                   Did you forget a '.new'?";
                    let mut attrs = ValueMap::default();
                    attrs.insert("message".to_string(), Value::str(message.to_string()));
                    attrs.insert("payload".to_string(), Value::str(message.to_string()));
                    RuntimeError::typed("X::AdHoc", attrs)
                }
            };
            self.report(error);
            return;
        }
        let Some(Enclosing {
            attributes: Some(attributes),
            name,
            kind,
        }) = &self.enclosing
        else {
            return;
        };
        if !attributes.contains(&(sigil, bare.to_string())) {
            let ctx = AttrValidationCtx {
                attrs: &HashSet::new(),
                pkg_name: name,
                pkg_kind: kind,
            };
            let error = undeclared_attr_symbol_error(&ctx, format!("{sigil}!{bare}"));
            self.report(error);
        }
    }

    /// The name of the type declared as `name` here, with the packages it is in.
    // Cost: O(n), n = the length of the names.
    fn full_name(&self, name: &Symbol, lexical: bool) -> String {
        let name = name.resolve();
        match self.packages.last() {
            Some(package) if !lexical && !crate::qualified::is_qualified_str(&name) => {
                crate::qualified::qualified_text(package, &name).resolve().to_string()
            }
            _ => name.to_string(),
        }
    }

    /// Walks the body of the type `name` with its attributes in force, then
    /// judges the body's own statements, which have no `self`.
    // Cost: O(b), b = size of `body`.
    fn enter(&mut self, name: String, kind: &'static str, stmt: &Stmt, body: &[Stmt]) {
        let entered = Enclosing {
            attributes: self.unit.visible_in(&name, kind == "role"),
            name: name.clone(),
            kind,
        };
        let outer = self.enclosing.replace(entered);
        self.packages.push(name);
        walk_stmt(self, stmt);
        self.packages.pop();
        self.enclosing = outer;
        for stmt in body {
            if let Stmt::SetLine(line, _) = stmt {
                self.line = *line;
            }
            // An attribute's default has a `self`, also written `has $.a //= 5`.
            if self.found.is_none()
                && !declares_attribute(stmt)
                && let Some(variable) = attr_twigils::attr_twigil_in_stmt(stmt)
            {
                self.report(super::system_eval_vars::no_self_error(variable));
            }
        }
    }
}

impl<'ast> Visit<'ast> for UndeclaredAttributes {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found.is_some() {
            return;
        }
        match stmt {
            Stmt::ClassDecl {
                name,
                body,
                is_grammar,
                is_lexical,
                ..
            } => {
                let kind = if *is_grammar { "grammar" } else { "class" };
                self.enter(self.full_name(name, *is_lexical), kind, stmt, body);
                return;
            }
            Stmt::RoleDecl {
                name,
                body,
                is_lexical,
                ..
            } => {
                self.enter(self.full_name(name, *is_lexical), "role", stmt, body);
                return;
            }
            // Only a class of the unit: a core type's attributes are not known.
            Stmt::AugmentClass { name, body, .. } => {
                self.enter(name.resolve().to_string(), "class", stmt, body);
                return;
            }
            // The run-time half of a class body. Its other half, which is judged,
            // has the methods declared in the expressions of this one.
            Stmt::PackageRuntimeBody {
                name,
                decl: crate::ast::PackageRuntimeDecl::Class { .. },
                ..
            } => {
                let unjudged = Enclosing {
                    attributes: None,
                    name: name.resolve().to_string(),
                    kind: "class",
                };
                let outer = self.enclosing.replace(unjudged);
                walk_stmt(self, stmt);
                self.enclosing = outer;
                return;
            }
            Stmt::Package { name, is_unit: false, kind, .. } => {
                self.packages.push(self.full_name(name, false));
                let outer = self.package_kind.replace(*kind);
                walk_stmt(self, stmt);
                self.package_kind = outer;
                self.packages.pop();
                return;
            }
            Stmt::Package { kind, .. } => self.package_kind = Some(*kind),
            _ if matches!(stmt, Stmt::MethodDecl { .. }) || is_sub_form(stmt) => {
                let outer = std::mem::replace(&mut self.in_typeless_method, true);
                walk_stmt(self, stmt);
                self.in_typeless_method = outer;
                return;
            }
            Stmt::SetLine(line, _) => self.line = *line,
            Stmt::HasDecl {
                name,
                sigil,
                is_public,
                is_our: false,
                is_my: false,
                ..
            } if self.judges_declarations && self.enclosing.is_none() => {
                let twigil = if *is_public { '.' } else { '!' };
                let name = format!("{sigil}{twigil}{}", name.resolve());
                self.report(match self.package_kind {
                    Some(kind) => no_attributes_error(kind, name),
                    None => no_package_error(name),
                });
                return;
            }
            _ => {}
        }
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found.is_none() {
            let outer = self.in_typeless_method;
            self.in_typeless_method |= is_method_literal(expr);
            walk_expr(self, expr);
            self.in_typeless_method = outer;
        }
    }

    fn visit_param(&mut self, param: &'ast ParamDef) {
        // `:$!x` is spelled `!x`, `:@!x` with its sigil.
        self.check_spelled(&param.name);
        walk_param(self, param);
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        match kind {
            NameKind::Var => self.check('$', name),
            NameKind::ArrayVar => self.check('@', name),
            NameKind::HashVar => self.check('%', name),
            NameKind::CodeVar => self.check('&', name),
            NameKind::AssignTarget | NameKind::TempTarget => self.check_spelled(name),
            _ => {}
        }
    }
}

impl UndeclaredAttributes {
    /// [`Self::check`] for a name that carries its sigil unless it is `$`.
    // Cost: O(1) expected.
    fn check_spelled(&mut self, name: &str) {
        match name.chars().next() {
            Some(sigil @ ('@' | '%' | '&')) => self.check(sigil, &name[1..]),
            _ => self.check('$', name),
        }
    }
}

/// The error for the attribute `name` used in a method of a `module` or a
/// `package`.
// Cost: O(n), n = the length of `name`.
fn no_attributes_error(kind: PackageKind, name: String) -> RuntimeError {
    let kind = kind.as_str();
    let message = format!("A {kind} cannot have attributes, but you tried to declare '{name}'");
    let mut attrs = ValueMap::default();
    attrs.insert("message".to_string(), Value::str(message));
    attrs.insert("name".to_string(), Value::str(name));
    attrs.insert("package-kind".to_string(), Value::str(kind.to_string()));
    RuntimeError::typed("X::Attribute::Package", attrs)
}

/// The error for the attribute `name` declared in the mainline.
// Cost: O(n), n = the length of `name`.
fn no_package_error(name: String) -> RuntimeError {
    let message =
        format!("You cannot declare attribute '{name}' here; maybe you'd like a class or a role?");
    let mut attrs = ValueMap::default();
    attrs.insert("message".to_string(), Value::str(message));
    attrs.insert("name".to_string(), Value::str(name));
    RuntimeError::typed("X::Attribute::NoPackage", attrs)
}

/// [`check_undeclared_attributes`] for a program or a module, which nothing is
/// around: a `has` in it that stands in no class is refused too. (An EVAL in a
/// `BEGIN` of a class declares an attribute of that class.)
// Cost: O(n), n = size of the unit's AST.
pub(crate) fn check_unit_attributes(stmts: &[Stmt]) -> Result<(), RuntimeError> {
    check_attributes(stmts, false, true)
}

/// Refuses a unit whose classes use attributes they do not declare, or whose
/// methods use one where no class is. `in_object` tells that the unit is run
/// where a `self` is, so that its attributes may be meant.
// Cost: O(n), n = size of the unit's AST.
pub(crate) fn check_undeclared_attributes(
    stmts: &[Stmt],
    in_object: bool,
) -> Result<(), RuntimeError> {
    check_attributes(stmts, in_object, false)
}

// Cost: O(n), n = size of the unit's AST.
fn check_attributes(
    stmts: &[Stmt],
    in_object: bool,
    judges_declarations: bool,
) -> Result<(), RuntimeError> {
    let mut unit = UnitAttributes::default();
    walk_stmts(&mut unit, stmts);
    let judges_methods = unit.has_method && !in_object;
    let judges_declarations = judges_declarations && unit.has_attribute;
    if unit.by_type.is_empty() && !judges_methods && !judges_declarations {
        return Ok(());
    }
    let mut checker = UndeclaredAttributes {
        unit,
        enclosing: None,
        packages: Vec::new(),
        package_kind: None,
        in_typeless_method: false,
        judges_methods,
        judges_declarations,
        line: 0,
        found: None,
    };
    walk_stmts(&mut checker, stmts);
    checker.found.map_or(Ok(()), Err)
}
