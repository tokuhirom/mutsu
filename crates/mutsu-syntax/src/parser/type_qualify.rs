//! A bare type name in a type position resolves where it is written
//! (ADR-12529 §2.1: a type resolves through the symbol table, at compile time
//! when the name is known).
//!
//! `class C { role R {}; method m(R $x) {} }` names the role `C::R`: the
//! constraint is written inside package `C`, whose `R` hides any outer `R`.
//! The run-time type checks used to bridge the gap by treating a qualified
//! type as the same type as any bare name equal to its last segment, which
//! also equated unrelated types (`class A {}; module Q { class A {} }; A.new ~~
//! Q::A` was `True`). This pass writes the qualified name into the AST
//! instead, for the type positions whose spelling the run time resolves by
//! name: a parameter's type, a typed variable or attribute, and a routine's
//! return type.
//!
//! The pass knows the `our`-scoped types the unit declares inside packages
//! (classes, roles, grammars, enums, subsets and packages, under their
//! composed names). A bare name in a type position inside package `P` takes
//! the innermost `P'::name` among `P` and its enclosing packages that the
//! unit declares; any other name is left alone, for the run time to resolve
//! (a top-level or imported type, a `my`-scoped one, a type capture).

use std::collections::{HashMap, HashSet};

use crate::ast::core_named_type::{lexical_core_name, takes_core_name};
use crate::ast::{Expr, ParamDef, Stmt};
use crate::ast_visit::{Visit, VisitMut, walk_expr_mut, walk_param_mut, walk_stmt, walk_stmt_mut};

/// Qualifies the bare type names of the unit `stmts` (see the module comment).
// Cost: O(n * d), n = size of the AST, d = package nesting depth.
pub fn qualify_program(stmts: &mut [Stmt]) {
    let mut decls = PackageTypes::default();
    for stmt in stmts.iter() {
        decls.visit_stmt(stmt);
    }
    if !decls.opens_package && !decls.block_use && !decls.shadows_core && !decls.lexical_class {
        return;
    }
    let mut pass = Qualify {
        declared: &decls.declared,
        local_names: &decls.local_names,
        packages: Vec::new(),
        scopes: Vec::new(),
        lexical_classes: Vec::new(),
        pinned: Vec::new(),
        routine_depth: 0,
        units: 0,
        constants: Vec::new(),
        in_sub_signature: false,
    };
    let later = unit_core_named_types(stmts, &decls.core_named);
    pass.in_scope(stmts, |pass, stmts| {
        for (stmt, later) in stmts.iter_mut().zip(later) {
            pass.note_unit_package_classes(stmt);
            pass.pinned.push(later);
            pass.visit_stmt_mut(stmt);
            pass.pinned.pop();
        }
    });
}

/// Qualifies a unit statement by statement, as the finalization reaches each
/// top-level statement (ADR-15760 §7.2 (d)): the `our` types a package declares
/// are known from the statement that declares them on, as rakudo sees them.
/// `qualify_program` stays for a tree with no finalization (`EVAL($ast)`).
pub struct UnitQualify {
    declared: HashSet<String>,
    local_names: HashSet<String>,
    /// Per top-level statement, the core-named `my` types of the unit.
    core_named: Vec<CoreNamed>,
    /// The `my` classes and roles of the statements so far
    /// ([`Qualify::lexical_classes`]).
    lexical_classes: HashMap<String, String>,
    /// The `my` classes the statements of an open `unit` package declare so
    /// far ([`Qualify::scopes`]).
    package_classes: HashMap<String, String>,
    /// The `unit` packages an earlier statement opened: they hold the rest of
    /// the unit.
    open_units: Vec<Option<&'static str>>,
}

impl UnitQualify {
    /// For the unit whose top-level statements are `top`. `core_named`: the core
    /// types' names that `my` types take over in some scope of the unit.
    // Cost: O(t * c), t = top-level statements, c = names of `core_named`.
    pub fn new(top: &[Stmt], core_named: &HashSet<String>) -> Self {
        UnitQualify {
            declared: HashSet::new(),
            local_names: HashSet::new(),
            core_named: unit_core_named_types(top, core_named),
            lexical_classes: HashMap::new(),
            package_classes: HashMap::new(),
            open_units: Vec::new(),
        }
    }

    /// Qualify the finalized top-level statement `stmt`, the `index`-th of the
    /// unit's list.
    // Cost: O(n * d), n = size of `stmt`, d = package nesting depth.
    pub fn statement(&mut self, index: usize, stmt: &mut Stmt) {
        let mut decls = PackageTypes {
            packages: self.open_units.clone(),
            ..PackageTypes::default()
        };
        decls.visit_stmt(stmt);
        self.declared.extend(decls.declared);
        self.local_names.extend(decls.local_names);
        let pinned = self.core_named.get(index).cloned().unwrap_or_default();
        if self.open_units.is_empty() {
            // A stub's site names the class its definition completes.
            for (name, storage) in lexical_classes(std::slice::from_ref(stmt)) {
                self.lexical_classes.entry(name).or_insert(storage);
            }
        }
        if self.open_units.is_empty()
            && !decls.opens_package
            && !decls.block_use
            && !decls.shadows_core
            && !decls.lexical_class
            && self.lexical_classes.is_empty()
            && pinned.later.is_empty()
        {
            return;
        }
        let mut pass = Qualify {
            declared: &self.declared,
            local_names: &self.local_names,
            packages: self.open_units.clone(),
            scopes: vec![std::mem::take(&mut self.package_classes)],
            lexical_classes: vec![std::mem::take(&mut self.lexical_classes)],
            pinned: vec![pinned],
            routine_depth: 0,
            units: self.open_units.len(),
            constants: Vec::new(),
            in_sub_signature: false,
        };
        pass.note_unit_package_classes(stmt);
        pass.visit_stmt_mut(stmt);
        self.package_classes = pass.scopes.swap_remove(0);
        self.lexical_classes = pass.lexical_classes.swap_remove(0);
        // A `unit` package the statement opened stays open for the ones after it.
        self.open_units = pass
            .packages
            .iter()
            .map(|p| p.map(|name| crate::symbol::Symbol::intern(name).as_str()))
            .collect();
    }
}

/// The package a statement opens: its name, or `None` for a `my`-scoped
/// one, whose nested types the run time stores under lexical names.
/// `unit` tells whether it extends over the rest of the enclosing list.
/// `global`: no package is open around the statement. A class or role there
/// that takes a core type's name is a lexical one (#23539).
fn opened_package(stmt: &Stmt, global: bool) -> Option<(Option<&str>, bool)> {
    match stmt {
        Stmt::ClassDecl { is_unit, .. } if global && takes_core_name(stmt) => {
            Some((None, *is_unit))
        }
        Stmt::RoleDecl { .. } if global && takes_core_name(stmt) => Some((None, false)),
        Stmt::ClassDecl {
            name,
            is_lexical,
            is_unit,
            ..
        } => Some(((!is_lexical).then(|| name.as_str()), *is_unit)),
        Stmt::RoleDecl {
            name, is_lexical, ..
        } => Some(((!is_lexical).then(|| name.as_str()), false)),
        Stmt::Package {
            name,
            is_unit,
            is_my,
            ..
        } => Some(((!is_my).then(|| name.as_str()), *is_unit)),
        // A class or package body's run-time statements, which the BEGIN
        // prologue moved out of its declaration; they run in its package.
        Stmt::PackageRuntimeBody { name, decl, .. } => {
            let my = matches!(
                decl,
                crate::ast::PackageRuntimeDecl::Class {
                    is_lexical: true,
                    ..
                }
            );
            Some(((!my).then(|| name.as_str()), false))
        }
        _ => None,
    }
}

/// The name a type declaration installs in its package, when it is
/// `our`-scoped: the opened packages above, an enum and a subset.
fn declared_type(stmt: &Stmt, global: bool) -> Option<&str> {
    match stmt {
        Stmt::EnumDecl { name, is_my, .. } | Stmt::SubsetDecl { name, is_my, .. } => {
            (!is_my).then(|| name.as_str())
        }
        _ => opened_package(stmt, global).and_then(|(name, _)| name),
    }
}

/// The name of a `my`-scoped type declaration (`global` as for
/// [`opened_package`]).
fn lexical_type(stmt: &Stmt, global: bool) -> Option<&str> {
    match stmt {
        Stmt::ClassDecl { name, .. } | Stmt::RoleDecl { name, .. }
            if global && takes_core_name(stmt) =>
        {
            Some(name.as_str())
        }
        Stmt::ClassDecl {
            name,
            is_lexical: true,
            ..
        }
        | Stmt::EnumDecl {
            name, is_my: true, ..
        }
        | Stmt::SubsetDecl {
            name, is_my: true, ..
        }
        | Stmt::Package {
            name, is_my: true, ..
        } => Some(name.as_str()),
        Stmt::RoleDecl {
            name,
            is_lexical: true,
            ..
        } => Some(name.as_str()),
        _ => None,
    }
}

/// The name of a type or a constant that `stmt` declares, whatever its scope.
// Cost: O(1).
fn declared_type_or_constant(stmt: &Stmt) -> Option<&str> {
    match stmt {
        Stmt::VarDecl {
            name,
            constant: Some(crate::ast::ConstantSigil::Term),
            ..
        } => Some(name),
        Stmt::ClassDecl { name, .. }
        | Stmt::RoleDecl { name, .. }
        | Stmt::EnumDecl { name, .. }
        | Stmt::SubsetDecl { name, .. }
        | Stmt::Package { name, .. } => Some(name.as_str()),
        _ => None,
    }
}

/// The name and declaration id of a `my` class or role.
fn lexical_class(stmt: &Stmt) -> Option<(&str, u64)> {
    match stmt {
        Stmt::ClassDecl {
            name,
            is_lexical: true,
            decl_id,
            ..
        }
        | Stmt::RoleDecl {
            name,
            is_lexical: true,
            decl_id,
            ..
        } if *decl_id != 0 => Some((name.as_str(), *decl_id)),
        _ => None,
    }
}

/// The `my` classes and roles `body` declares: source name to the storage name
/// the run time registers them by outside a package (ADR-0047). A stub and its
/// definition are one class, which the stub's site names.
// Cost: O(n), n = statements of `body`.
fn lexical_classes(body: &[Stmt]) -> HashMap<String, String> {
    let mut classes = HashMap::new();
    let mut pending: Vec<&Stmt> = body.iter().rev().collect();
    while let Some(stmt) = pending.pop() {
        if let crate::ast::sequence!(inner) = stmt {
            // A traited declaration is wrapped with its metadata.
            pending.extend(inner.iter().rev());
        } else if let Some((name, id)) = lexical_class(stmt) {
            classes
                .entry(name.to_string())
                .or_insert_with(|| format!("{name}\u{0}{id}"));
        }
    }
    classes
}

/// Note in `scope` the `my` classes that `body`, statements of the package
/// `prefix`, declares, by source name, under their storage name. `ours` tells
/// whether the scope of `body` has a class of the package by that name.
// Cost: O(b), b = statements of `body`, plus `ours` for each.
fn note_package_classes(
    scope: &mut HashMap<String, String>,
    body: &[Stmt],
    prefix: &str,
    ours: impl Fn(&str) -> bool,
) {
    let mut pending: Vec<&Stmt> = body.iter().collect();
    while let Some(stmt) = pending.pop() {
        match stmt {
            Stmt::ClassDecl {
                name,
                is_lexical: true,
                decl_id,
                ..
            } if *decl_id != 0
                // A `my class` completing the package's own stub
                // (`class S { ... }`) is that package class (#21778).
                && !ours(name.as_str()) =>
            {
                // A stub and its definition are one class: the stub's site
                // names it, and the walk, from the back, reaches it last.
                let full = format!("{prefix}::{name}\u{0}{decl_id}");
                scope.insert(name.as_str().to_string(), full);
            }
            // A traited declaration is wrapped with its metadata.
            crate::ast::sequence!(inner) => pending.extend(inner.iter().rev()),
            _ => {}
        }
    }
}

/// The names of the types `body` itself declares for its package.
// Cost: O(b), b = statements of `body`.
fn package_types_of(body: &[Stmt]) -> HashSet<&str> {
    let mut names = HashSet::new();
    let mut pending: Vec<&Stmt> = body.iter().collect();
    while let Some(stmt) = pending.pop() {
        match stmt {
            crate::ast::sequence!(inner) => pending.extend(inner.iter()),
            _ => names.extend(declared_type(stmt, false)),
        }
    }
    names
}

/// The core-named types a statement list binds, as one of its statements sees
/// them.
#[derive(Default, Clone)]
struct CoreNamed {
    /// Those this statement or an earlier one declares.
    declared: HashSet<String>,
    /// Those only a later statement or a nested scope declares.
    later: HashSet<String>,
}

/// For each statement of `body`, the names of core types that a `my` type
/// declared in `body` takes over.
// Cost: O(n * t), n = statements of `body`, t = such types.
fn core_named_types(body: &[Stmt], global: bool) -> Vec<CoreNamed> {
    let mut seen: Vec<CoreNamed> = Vec::with_capacity(body.len());
    let mut declared: HashSet<String> = HashSet::new();
    for stmt in body {
        // A traited declaration is wrapped with its metadata.
        let mut pending = vec![stmt];
        while let Some(stmt) = pending.pop() {
            match stmt {
                crate::ast::sequence!(inner) => pending.extend(inner.iter()),
                _ => {
                    // A package binds the types it declares in its scope too.
                    let ours = || {
                        declared_type(stmt, global).filter(|name| !global && !name.contains("::"))
                    };
                    if let Some(name) = lexical_type(stmt, global).or_else(ours)
                        && is_core_type(name)
                    {
                        declared.insert(name.to_string());
                    }
                }
            }
        }
        seen.push(CoreNamed {
            declared: declared.clone(),
            later: HashSet::new(),
        });
    }
    for statement in &mut seen {
        statement.later = declared.difference(&statement.declared).cloned().collect();
    }
    seen
}

/// [`core_named_types`] of a unit's own list `top`. A name of `core_named`, which
/// a `my` type takes over in a nested scope, is the core type's in every scope
/// around that one (#24157).
// Cost: O(t * c), t = statements of `top`, c = names of `core_named`.
fn unit_core_named_types(top: &[Stmt], core_named: &HashSet<String>) -> Vec<CoreNamed> {
    let mut seen = core_named_types(top, true);
    if !core_named.is_empty() {
        for statement in &mut seen {
            let hidden = core_named.difference(&statement.declared).cloned();
            statement.later.extend(hidden);
        }
    }
    seen
}

/// Whether the bare `name` is a CORE setting type. The type catalog holds
/// the classes whose MRO the run time answers from a table, which leaves out
/// some CORE types (`Supply`, `Thread`, `Signature`, the core roles); the
/// known-type table covers those.
// Cost: O(|name|).
fn is_core_type(name: &str) -> bool {
    crate::builtin_types::catalog::builtin_type_info(name).is_some()
        || crate::known_types::is_known_type_constraint(name)
}

/// The stack of open packages, `None` for a `my`-scoped one.
type Packages<'a> = Vec<Option<&'a str>>;

/// The composed prefix of the open packages, or `None` when one of them is
/// `my`-scoped (or none is open).
fn prefix(packages: &[Option<&str>]) -> Option<String> {
    if packages.is_empty() {
        return None;
    }
    let mut parts = Vec::with_capacity(packages.len());
    for p in packages {
        parts.push((*p)?);
    }
    Some(parts.join("::"))
}

/// Collects the composed names of the `our`-scoped types declared inside a
/// package.
#[derive(Default)]
struct PackageTypes<'a> {
    declared: HashSet<String>,
    /// The short names the unit declares as something other than an
    /// `our`-scoped type: a `my` type, a constant or another sigil-less term.
    local_names: HashSet<String>,
    packages: Packages<'a>,
    opens_package: bool,
    /// A `use` below the unit's top level was seen.
    block_use: bool,
    /// A `my` type takes the name of a core type (`my class DateTime is
    /// DateTime`), so type positions before it must keep the core meaning.
    shadows_core: bool,
    /// The names of those types.
    core_named: HashSet<String>,
    /// A `my` class or role was seen ([`Qualify::lexical_classes`]).
    lexical_class: bool,
    depth: usize,
    /// Routine bodies being walked. An `enum` or `subset` written inside one
    /// is that routine's lexical (the run time registers it under its bare
    /// name), whatever package the routine is in (TAP: `method m { enum
    /// Mode <Normal Yaml>; my Mode $m }` inside a class).
    routine_depth: usize,
}

impl<'a> Visit<'a> for PackageTypes<'a> {
    fn visit_stmt(&mut self, stmt: &'a Stmt) {
        let global = self.packages.is_empty();
        // A compound name (`class Type::Blob` in `unit module PP`) lives in the
        // stash of `PP::Type` but binds no lexical `Blob` inside the package
        // `PP::Type` (a `role Type` writing `Blob:D` means the core `Blob`).
        let routine_local = self.routine_depth > 0
            && matches!(stmt, Stmt::EnumDecl { .. } | Stmt::SubsetDecl { .. });
        if routine_local && let Some(name) = declared_type(stmt, global) {
            self.local_names.insert(name.to_string());
        } else if let Some(prefix) = prefix(&self.packages)
            && let Some(name) = declared_type(stmt, global)
            && !name.contains("::")
        {
            self.declared.insert(format!("{prefix}::{name}"));
        }
        let is_routine = matches!(stmt, Stmt::SubDecl { .. } | Stmt::MethodDecl { .. });
        self.routine_depth += usize::from(is_routine);
        self.lexical_class |= lexical_class(stmt).is_some();
        if let Some(name) = lexical_type(stmt, global) {
            self.local_names.insert(name.to_string());
            self.shadows_core |= is_core_type(name);
        }
        if let Some(name) = lexical_core_name(stmt) {
            self.core_named.insert(name.to_string());
        }
        if let Stmt::VarDecl { name, .. } = stmt
            && name.starts_with(|c: char| c.is_alphabetic() || c == '_')
        {
            self.local_names.insert(name.clone());
        }
        self.block_use |= self.depth > 0 && matches!(stmt, Stmt::Use { .. });
        let opened = opened_package(stmt, global);
        self.opens_package |= opened.is_some();
        self.depth += 1;
        match opened {
            // A `unit` package holds the rest of the unit: it stays open.
            Some((name, true)) => {
                self.packages.push(name);
                walk_stmt(self, stmt);
            }
            Some((name, false)) => {
                self.packages.push(name);
                walk_stmt(self, stmt);
                self.packages.pop();
            }
            None => walk_stmt(self, stmt),
        }
        self.depth -= 1;
        self.routine_depth -= usize::from(is_routine);
    }
}

struct Qualify<'d> {
    declared: &'d HashSet<String>,
    local_names: &'d HashSet<String>,
    packages: Vec<Option<&'d str>>,
    /// The types each open statement list binds lexically, by source name:
    /// the types a block's `use` imports, under their qualified names, and
    /// the `my` classes it declares inside a package, under the storage name
    /// the run time registers them by (`Pkg::Name\u{0}<decl-id>`, ADR-0047).
    scopes: Vec<HashMap<String, String>>,
    /// The `my` classes and roles each open statement list outside any package
    /// declares, by source name, under their storage name. Only the target of
    /// a coercion type (`Foo()`) is spelled by it: the coercion runs in the
    /// scope of the caller, where another `my class Foo` may be the nearer one
    /// (#23595).
    lexical_classes: Vec<HashMap<String, String>>,
    /// Per open statement list, the core-named `my` types it declares. A name
    /// means what the scope holds where it is written, so ahead of the
    /// declaration it keeps the core type and is spelled `CORE::Name`.
    pinned: Vec<CoreNamed>,
    /// Routine bodies being walked.
    routine_depth: usize,
    /// How many of `packages` (the outermost ones) are `unit` packages.
    units: usize,
    /// The constants the open package blocks import: the number of `scopes`
    /// open at the `use`, the bare name and the module's own. `None`: a
    /// declaration there hides the import of the name.
    constants: Vec<(usize, String, Option<String>)>,
    /// Whether the signature of a `sub` is being walked.
    in_sub_signature: bool,
}

impl Qualify<'_> {
    /// Before the unit's top-level statement `stmt`: note the `my` classes it
    /// declares in the `unit` package around it, if one is open.
    // Cost: O(1), or O(b) for the b statements `stmt` wraps.
    fn note_unit_package_classes(&mut self, stmt: &Stmt) {
        if let Some(prefix) = prefix(&self.packages)
            && let Some(scope) = self.scopes.last_mut()
        {
            let mut classes = HashMap::new();
            note_package_classes(&mut classes, std::slice::from_ref(stmt), &prefix, |name| {
                self.declared.contains(&format!("{prefix}::{name}"))
            });
            for (name, storage) in classes {
                scope.entry(name).or_insert(storage);
            }
        }
    }

    /// Runs `f` over `body` with the `my` classes it declares in scope.
    // Cost: O(b), b = statements of `body`, plus `f`.
    fn in_scope<B: ?Sized + AsRef<[Stmt]>>(
        &mut self,
        body: &mut B,
        f: impl FnOnce(&mut Self, &mut B),
    ) {
        let mut scope = HashMap::new();
        if let Some(prefix) = prefix(&self.packages) {
            let body = body.as_ref();
            let ours = package_types_of(body);
            // Any other `my` type hides the package's one of the name, and is
            // found by the bare name at run time.
            for name in body.iter().filter_map(|stmt| lexical_type(stmt, false)) {
                if !ours.contains(name) && self.declared.contains(&format!("{prefix}::{name}")) {
                    scope.insert(name.to_string(), name.to_string());
                }
            }
            note_package_classes(&mut scope, body, &prefix, |name| ours.contains(name));
        }
        let classes = if self.packages.is_empty() {
            lexical_classes(body.as_ref())
        } else {
            HashMap::new()
        };
        // One that hides an imported type is spelled by its storage name: the
        // run time finds the import by the bare one.
        for (name, storage) in &classes {
            let imported = super::stmt::simple::unit_uses_type(name)
                || self.scopes.iter().any(|outer| outer.contains_key(name));
            if imported {
                scope.insert(name.clone(), storage.clone());
            }
        }
        self.scopes.push(scope);
        self.lexical_classes.push(classes);
        let declared = body.as_ref().iter().filter_map(declared_type_or_constant);
        self.hide_constants(self.scopes.len(), declared);
        f(self, body);
        self.lexical_classes.pop();
        self.scopes.pop();
        let open = self.scopes.len();
        self.constants.retain(|(depth, ..)| *depth <= open);
    }

    /// What the innermost open scope that knows the bare `name` says it is; an
    /// imported constant counts in the signature of a `sub` only (its body finds
    /// the import itself when it runs).
    // Cost: O(s + c), s = open statement lists, c = imported constants.
    fn in_open_scopes(&self, name: &str) -> Option<&String> {
        let scope = self.scopes.iter().rposition(|s| s.contains_key(name));
        let constant = self
            .in_sub_signature
            .then(|| self.constants.iter().rfind(|(_, bare, _)| bare == name))
            .flatten();
        match (scope, constant) {
            (Some(at), Some((depth, _, Some(full)))) if at < *depth - 1 => Some(full),
            (None, Some((.., full))) => full.as_ref(),
            (Some(at), _) => self.scopes[at].get(name),
            (None, None) => None,
        }
    }

    /// `names`, which a scope `depth` lists deep declares, are not the
    /// constants an outer block imports under them.
    // Cost: O(n * c), n = names, c = imported constants (usually none).
    fn hide_constants<'n>(&mut self, depth: usize, names: impl Iterator<Item = &'n str>) {
        if self.constants.is_empty() {
            return;
        }
        for name in names {
            if self.constants.iter().any(|(_, bare, _)| bare == name) {
                self.constants.push((depth, name.to_string(), None));
            }
        }
    }

    /// A `use` in a block binds the types it imports in the block's pad, for
    /// the statements after it (ADR-8751): a type name resolves at compile
    /// time, in source order. The unit's own top level is no block, and its
    /// imports stay the run time's.
    // Cost: O(t), t = the module's exported types and constants.
    fn note_block_use(&mut self, stmt: &Stmt) {
        let Stmt::Use {
            module,
            arg: None,
            tags,
            ..
        } = stmt
        else {
            return;
        };
        // A constant that the block of a package imports may hold a type
        // (`constant AT is export = Hash`): the block's subs are registered
        // ahead of the import, and the import ends with the block, so their
        // signatures name the module's own. A C type's name (`size_t`) is
        // known without the import.
        let in_block = self.packages.len() > self.units && self.routine_depth == 0;
        if in_block && let Some(vars) = super::stmt::simple::scanned_exported_vars(module) {
            for var in vars.iter().filter(|var| var.term && !var.hook) {
                if var.imported_by(tags) && !crate::native_types::is_native_type_name(&var.name) {
                    self.constants.push((
                        self.scopes.len(),
                        var.name.clone(),
                        Some(format!("{}::{}", var.package, var.name)),
                    ));
                }
            }
        }
        let Some(types) = super::stmt::simple::scanned_exported_types(module) else {
            return;
        };
        let scope = self.scopes.last_mut().expect("an open scope");
        for ty in types.iter().filter(|ty| ty.imported_by(tags)) {
            scope.insert(ty.name.clone(), ty.qualified.clone());
        }
    }

    /// The type a block's `use` imports under the bare `name`, unless a
    /// nearer `my` class of that name hides it (whose storage name carries
    /// its declaration id).
    // Cost: O(s), s = open statement lists.
    fn resolve_import(&self, name: &str) -> Option<String> {
        let full = self.in_open_scopes(name)?;
        (!full.contains('\u{0}')).then(|| full.clone())
    }

    /// The innermost declared `P::name` for the bare `name`, from the open
    /// packages outwards.
    // Cost: O(d * |name|), d = package nesting depth.
    fn resolve(&self, name: &str) -> Option<String> {
        if self.keeps_core_type(name) {
            return Some(format!("CORE::{name}"));
        }
        if let Some(full) = self.in_open_scopes(name) {
            return Some(full.clone());
        }
        for depth in (1..=self.packages.len()).rev() {
            let Some(prefix) = prefix(&self.packages[..depth]) else {
                continue;
            };
            let candidate = format!("{prefix}::{name}");
            // A type the unit declares, or one a `use`d module declared under
            // the package (`use URI::Path` inside `unit class URI`, where
            // `Path` names `URI::Path`). The parser's type registry does not
            // tell a type from a `my` type or a type-valued constant (`my
            // constant CArray is export = NativeCall::Types::CArray`), so a
            // name the unit declares as one of those is left alone. A
            // package's stash is consulted after GLOBAL, as in rakudo: a
            // `DS` role in GLOBAL wins over a loaded `P::DS` inside `P`.
            if self.declared.contains(&candidate)
                || (!self.local_names.contains(name)
                    // A core type (`Attribute`) is found in GLOBAL before the
                    // package's stash, so `use AttrX::Mooish::Attribute` inside
                    // `unit module AttrX::Mooish` leaves `Attribute` the core one.
                    && !is_core_type(name)
                    && !super::stmt::simple::is_user_declared_type(name)
                    && super::stmt::simple::is_user_declared_type(&candidate))
            {
                return Some(candidate);
            }
        }
        None
    }

    /// The storage name of the innermost `my` class or role `name` in scope.
    // Cost: O(s), s = open statement lists.
    fn resolve_lexical_class(&self, name: &str) -> Option<String> {
        self.lexical_classes
            .iter()
            .rev()
            .find_map(|scope| scope.get(name))
            .cloned()
    }

    /// Whether `name` is written ahead of the `my` type that takes a core
    /// type's name, with no such declaration behind it in the lists around it.
    // Cost: O(s + d * |name|), s = open statement lists, d = package nesting
    // depth.
    fn keeps_core_type(&self, name: &str) -> bool {
        let mut ahead = false;
        for list in self.pinned.iter().rev() {
            if list.declared.contains(name) {
                return false;
            }
            ahead |= list.later.contains(name);
        }
        ahead
    }

    /// Whether an open package declares `name` as a package type: a stub
    /// `role Variable { ... }` that a later `my role Variable { }` completes
    /// names the package's type, not the core one (Build::Graph, #21778).
    // Cost: O(d * |name|), d = package nesting depth.
    fn package_declares(&self, name: &str) -> bool {
        (1..=self.packages.len()).any(|depth| {
            prefix(&self.packages[..depth])
                .is_some_and(|prefix| self.declared.contains(&format!("{prefix}::{name}")))
        })
    }

    /// The package type the unit declares, or the import of a block's `use`,
    /// that the bare `name` in a routine's body names. A declaration there runs
    /// with the routine, in a program that may have a type of the name too
    /// (#24231). Outside any routine it runs in its package.
    // Cost: O(s + d * |name|), s = open statement lists, d = package nesting depth.
    fn resolve_in_routine(&self, name: &str) -> Option<String> {
        if self.routine_depth == 0 || self.in_open_scopes(name).is_some() {
            return self.resolve_import(name);
        }
        (1..=self.packages.len()).rev().find_map(|depth| {
            let candidate = format!("{}::{name}", prefix(&self.packages[..depth])?);
            self.declared.contains(&candidate).then_some(candidate)
        })
    }

    /// `spelling` with each bare type name qualified: the base name and the
    /// names in a parameterization or coercion (`R:D`, `Box[R]`, `R(Str)`).
    // Cost: O(s * d), s = length of the spelling.
    fn qualify(&self, spelling: &mut String) {
        self.qualify_with(spelling, Self::resolve);
    }

    /// [`Self::qualify`] by `resolve`.
    fn qualify_with(&self, spelling: &mut String, resolve: fn(&Self, &str) -> Option<String>) {
        let bytes = spelling.as_bytes();
        let mut out = String::with_capacity(spelling.len());
        let mut changed = false;
        let mut i = 0;
        while i < bytes.len() {
            let c = spelling[i..].chars().next().expect("a char boundary");
            if !(c.is_alphabetic() || c == '_') {
                out.push(c);
                i += c.len_utf8();
                continue;
            }
            // An identifier, `::`-joined parts included.
            let start = i;
            let mut end = i;
            loop {
                while let Some(ch) = spelling[end..].chars().next()
                    && (ch.is_alphanumeric() || matches!(ch, '_' | '-' | '\''))
                {
                    end += ch.len_utf8();
                }
                if spelling[end..].starts_with("::")
                    && spelling[end + 2..]
                        .chars()
                        .next()
                        .is_some_and(|ch| ch.is_alphabetic() || ch == '_')
                {
                    end += 2;
                    continue;
                }
                break;
            }
            let word = &spelling[start..end];
            // A smiley (`:D`) or a type capture (`::T`) follows a colon.
            let after_colon = start > 0 && bytes[start - 1] == b':';
            let bare = !after_colon && !word.contains("::");
            let class = || {
                (spelling[end..].starts_with('('))
                    .then(|| self.resolve_lexical_class(word))
                    .flatten()
            };
            match bare.then(|| resolve(self, word).or_else(class)).flatten() {
                Some(q) => {
                    out.push_str(&q);
                    changed = true;
                }
                None => out.push_str(word),
            }
            i = end;
        }
        if changed {
            *spelling = out;
        }
    }

    /// Qualify the type an attribute default is, when it is one the package
    /// declares (an attribute without an initializer starts as its type), or
    /// the type a `.=` default calls its method on (`call_assign_invocant`),
    /// like the attribute's type.
    // Cost: O(n * d), n = the spelling's length, d = package nesting depth.
    fn qualify_default_type(&self, default: &mut Expr) {
        let call = match default {
            Expr::Spelled(spelled) => &mut spelled.expr,
            other => other,
        };
        if let Expr::BareWord(name) = call {
            if self.package_declares(name) {
                self.qualify(name);
            }
        } else if let Expr::MethodCall { target, .. } = call
            && let Expr::BareWord(name) = target.as_mut()
            && (name.contains('[') || self.package_declares(name))
        {
            self.qualify(name);
        }
    }

    fn qualify_opt(&self, spelling: &mut Option<String>) {
        if let Some(s) = spelling {
            self.qualify(s);
        }
    }
}

impl VisitMut for Qualify<'_> {
    fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
        let later = core_named_types(body, self.packages.is_empty());
        self.in_scope(body, |pass, body| {
            for (stmt, later) in body.iter_mut().zip(later) {
                pass.note_block_use(stmt);
                pass.pinned.push(later);
                pass.visit_stmt_mut(stmt);
                pass.pinned.pop();
            }
        });
    }

    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        let in_sub = matches!(stmt, Stmt::SubDecl { .. } | Stmt::ProtoDecl { .. });
        let outer_signature = std::mem::replace(&mut self.in_sub_signature, in_sub);
        let constants = self.constants.len();
        match stmt {
            // `::T` of a signature, and a role's parameters.
            Stmt::SubDecl { param_defs, .. } => {
                let captures = param_defs.iter().filter_map(|p| p.captured_type_name());
                self.hide_constants(self.scopes.len(), captures);
            }
            Stmt::RoleDecl { type_params, .. } => {
                let names = type_params.iter().map(String::as_str);
                self.hide_constants(self.scopes.len(), names);
            }
            _ => {}
        }
        match stmt {
            Stmt::VarDecl {
                type_constraint, ..
            } => self.qualify_opt(type_constraint),
            Stmt::HasDecl {
                type_constraint,
                default,
                ..
            } => {
                self.qualify_opt(type_constraint);
                // `has S[Int] $.x .= new` calls `new` on the attribute's type,
                // spelled as written; the default runs when an object is
                // built, outside the package that names `S` (#20752).
                if let Some(default) = default {
                    self.qualify_default_type(default);
                }
            }
            Stmt::ClassDecl {
                parents,
                does_parents,
                ..
            } => {
                for parent in parents.iter_mut().chain(does_parents.iter_mut()) {
                    self.qualify_with(parent, Self::resolve_in_routine);
                }
            }
            Stmt::SubsetDecl { base, .. } => self.qualify_with(base, Self::resolve_in_routine),
            Stmt::DoesDecl { name, .. } => {
                let mut spelling = name.as_str().to_string();
                self.qualify_with(&mut spelling, Self::resolve_in_routine);
                if spelling != name.as_str() {
                    *name = crate::symbol::Symbol::intern(&spelling);
                }
            }
            Stmt::SubDecl { return_type, .. }
            | Stmt::MethodDecl { return_type, .. }
            | Stmt::ProtoDecl { return_type, .. } => self.qualify_opt(return_type),
            _ => {}
        }
        let in_routine = matches!(stmt, Stmt::SubDecl { .. } | Stmt::MethodDecl { .. });
        self.routine_depth += usize::from(in_routine);
        // The open package's name outlives the borrow of `stmt`: the stack
        // holds names leaked into the symbol table's `'static` strings.
        match opened_package(stmt, self.packages.is_empty()).map(|(name, unit)| {
            (
                name.map(|n| crate::symbol::Symbol::intern(n).as_str()),
                unit,
            )
        }) {
            Some((name, true)) => {
                self.packages.push(name);
                self.units += 1;
                walk_stmt_mut(self, stmt);
            }
            Some((name, false)) => {
                self.packages.push(name);
                walk_stmt_mut(self, stmt);
                self.packages.pop();
            }
            None => walk_stmt_mut(self, stmt),
        }
        self.routine_depth -= usize::from(in_routine);
        self.in_sub_signature = outer_signature;
        // A `use` statement's own imports stay.
        if !matches!(stmt, Stmt::Use { .. }) {
            self.constants.truncate(constants);
        }
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        if let Expr::AnonSubParams { return_type, .. } = expr {
            self.qualify_opt(return_type);
        }
        if let Expr::BareWord(name) = expr
            && self.keeps_core_type(name)
        {
            *name = format!("CORE::{name}");
        }
        let in_routine = matches!(expr, Expr::AnonSub { .. } | Expr::AnonSubParams { .. });
        self.routine_depth += usize::from(in_routine);
        walk_expr_mut(self, expr);
        self.routine_depth -= usize::from(in_routine);
    }

    fn visit_param_mut(&mut self, param: &mut ParamDef) {
        self.qualify_opt(&mut param.type_constraint);
        walk_param_mut(self, param);
    }
}
