//! Compile-time installation of `our`-scoped types declared inside code
//! (#10470, #10494).
//!
//! Rakudo installs an `our` class/role into its package while compiling the
//! declaration, and composes the class then, running its roles' bodies, so
//! `sub f { class K does R { } }; say K` prints `(K)` and has run `R`'s body
//! although `f` never runs. mutsu registers such a declaration where it
//! textually sits (`RegisterDecl` in the routine's bytecode), i.e. only when
//! the enclosing routine or block runs. So each one also gets a
//! declaration-only shell registration that runs at BEGIN time, exactly like
//! [`Compiler::hoist_type_decl_shells`] does for the unit's own forward
//! references. The in-place registration still runs on every entry of the
//! enclosing code and re-registers the full type under the same name, so the
//! class body's statements keep running at run time (as in Rakudo) and the
//! type object stays the same one.
//!
//! Where the shells run: the BEGIN prologue (ADR-0134) collects each
//! top-level statement's nested declarations ([`nested_type_decls`]) into a
//! [`Stmt::NestedTypeShells`] marker at that statement's place among the
//! unit's BEGIN-time effects, so a shell runs after the declarations that
//! precede it (a role or parent class declared above the routine is
//! registered by then) and sees the unit's lexicals in their static state: a
//! role body that bumps `my $n` declared above the routine leaves `$n`
//! bumped (#10524).
//!
//! An `our` enum is installed the same way (#23642), its values computed there
//! and only there: the declaration's own `RegisterEnum` takes them over. Its
//! keys go into the package too, unless a type of the name is there.

use super::Compiler;
use super::lexical_type_shells::TypeShell;
use super::signature_code::stmt_with_own_signature_code;
use crate::ast::{Expr, NestedTypeShell, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmt};
use std::collections::HashSet;

/// Collects class/role declarations nested in code, each with the packages
/// enclosing it.
struct NestedTypeDecls {
    /// The packages enclosing the statement being visited, outermost first,
    /// as written. Empty = the package the top-level statement is in.
    packages: Vec<String>,
    /// Whether the statement being visited sits inside code (a routine,
    /// block, closure or statement body) rather than directly in a
    /// declaration scope (the unit, a package, class or role body), where the
    /// declaration registers before or as its scope's code runs.
    in_code: bool,
    /// Whether an enclosing class is itself declared inside code, so the body
    /// that would install this class's `our` routines may never run.
    in_shell_class: bool,
    /// The names declared so far inside code, without their sigils: a value
    /// that reads one is only known when that code runs.
    code_names: HashSet<String>,
    /// The types declared so far inside code.
    code_types: HashSet<String>,
    /// The `my` variables of the bodies of `packages`, as
    /// [`NestedTypeShell::homes`].
    homes: Vec<(String, u32)>,
    /// The names declared so far that are no such variable, nearer than one.
    nearer: HashSet<String>,
    /// Whether the statement visited now stands in a package body itself.
    in_body: bool,
    /// The variable of a package body whose declaration is visited now.
    body_variable: Option<String>,
    found: Vec<NestedTypeShell>,
}

impl NestedTypeDecls {
    /// Walk a package-like declaration's body with `name` as the enclosing
    /// package, in declaration (not code) context.
    // Cost: O(n), n = size of the declaration's subtree.
    fn walk_package(&mut self, name: &str, stmt: &Stmt) {
        let saved = std::mem::replace(&mut self.in_code, false);
        self.walk_body(name, stmt);
        self.in_code = saved;
    }

    /// Walk the body of the package or type `stmt` with `name` as the enclosing
    /// package: its own variables are nearer than any declared around it.
    // Cost: O(n), n = size of the declaration's subtree.
    fn walk_body(&mut self, name: &str, stmt: &Stmt) {
        self.packages.push(name.to_string());
        let known = self.homes.len();
        let depth = self.packages.len() as u32;
        let mut hidden = Vec::new();
        for (own, ours) in body_variables(stmt) {
            hidden.extend(self.nearer.take(own));
            let depth = if ours { NOT_STORED } else { depth };
            self.homes.push((own.to_string(), depth));
        }
        let saved = std::mem::replace(&mut self.in_body, true);
        walk_stmt(self, stmt);
        self.in_body = saved;
        self.nearer.extend(hidden);
        self.homes.truncate(known);
        self.packages.pop();
    }

    /// Whether a value of an enum reads a name declared inside code.
    // Cost: O(n), n = size of the values.
    fn reads_code_name(&self, variants: &[(String, Option<Expr>)]) -> bool {
        struct Reads<'a> {
            names: &'a HashSet<String>,
            found: bool,
        }
        impl<'ast> Visit<'ast> for Reads<'_> {
            fn visit_name(&mut self, name: &str, _kind: NameKind) {
                self.found |= self.names.contains(bare(name));
            }
        }
        if self.code_names.is_empty() {
            return false;
        }
        let mut reads = Reads {
            names: &self.code_names,
            found: false,
        };
        for value in variants.iter().filter_map(|(_, value)| value.as_ref()) {
            reads.visit_expr(value);
        }
        reads.found
    }

    /// Record `stmt`, which is `decl` or the routines taken from it.
    // Cost: O(p + h * b + n), p = `packages`, h = `homes`, b = `h` + the
    // statements of `decl`'s body, n = size of `stmt`.
    fn record(&mut self, stmt: &Stmt, decl: &Stmt) {
        let mut homes: Vec<(String, u32)> = Vec::new();
        for (name, depth) in self.homes.iter().rev() {
            if !self.nearer.contains(name)
                && !homes.iter().any(|(nearest, _)| nearest == name)
                && !body_variables(decl).any(|(own, _)| own == name)
            {
                homes.push((name.clone(), *depth));
            }
        }
        let own = body_variables(decl).filter(|(_, ours)| *ours);
        let mut ours: Vec<String> = own.map(|(name, _)| name.to_string()).collect();
        homes.retain(|(name, depth)| {
            let stored = *depth != NOT_STORED;
            if !stored {
                ours.push(name.clone());
            }
            stored
        });
        // The routines taken from `decl` stand apart from its variables and
        // its types.
        let mut body_types = Vec::new();
        if !std::ptr::eq(stmt, decl) {
            body_types = types_in_body(decl);
            let own = body_variables(decl).filter(|(_, ours)| !ours);
            let depth = self.packages.len() as u32 + 1;
            homes.extend(own.map(|(name, _)| (name.to_string(), depth)));
        }
        self.found.push(NestedTypeShell {
            packages: self.packages.clone(),
            homes,
            ours,
            body_types,
            decl: stmt_with_own_signature_code(stmt),
        });
    }
}

impl<'ast> Visit<'ast> for NestedTypeDecls {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::ClassDecl {
                name,
                is_lexical,
                is_unit,
                name_expr,
                body,
                marks,
                ..
            } => {
                // A lexical, `anon` or runtime-named class is not installed in
                // a package, and neither is anything nested in it that this
                // pass could name.
                if *is_lexical || name_expr.is_some() || marks.anon {
                    return;
                }
                let saved = self.in_shell_class;
                if self.in_code && !*is_unit && !Compiler::is_stub_class_body(body) {
                    self.record(stmt, stmt);
                    self.in_shell_class = true;
                }
                if self.in_shell_class
                    && let Some(subs) = our_subs_of(stmt)
                {
                    self.record(&subs, stmt);
                }
                self.walk_package(name.as_str(), stmt);
                self.in_shell_class = saved;
            }
            Stmt::RoleDecl {
                name,
                is_lexical,
                marks,
                ..
            } => {
                if *is_lexical || marks.anon {
                    return;
                }
                if self.in_code {
                    self.record(stmt, stmt);
                }
                let saved = std::mem::replace(&mut self.in_shell_class, false);
                self.walk_package(name.as_str(), stmt);
                self.in_shell_class = saved;
            }
            // `unit module M;` packages the rest of the scope. The compiler
            // switches its package when it reaches the marker, so the
            // following statements' shells qualify against it there.
            Stmt::Package { is_unit: true, .. } => {}
            Stmt::Package { is_my: true, .. } => {}
            Stmt::Package { name, .. } if self.in_code => {
                // The package's body is code that may never run either.
                if let Some(subs) = our_subs_of(stmt) {
                    self.record(&subs, stmt);
                }
                self.walk_body(&name.resolve(), stmt);
            }
            Stmt::Package { name, .. } => self.walk_package(name.as_str(), stmt),
            Stmt::EnumDecl {
                name,
                is_my: false,
                variants,
                ..
            } if (self.in_code || self.in_shell_class) && !name.as_str().is_empty() => {
                if !self.reads_code_name(variants) {
                    self.record(stmt, stmt);
                }
            }
            // Only its traits need to run ahead of the code; the `where` clause
            // may read what the code declares.
            Stmt::SubsetDecl {
                is_my: false,
                name,
                base,
                custom_traits,
                ..
            } => {
                if (self.in_code || self.in_shell_class)
                    && !name.as_str().is_empty()
                    && custom_traits
                        .iter()
                        .any(|(name, _)| !crate::ast::will_complain::is_entry(name))
                    && !self.code_types.contains(base)
                {
                    let mut shell = stmt.clone();
                    if let Stmt::SubsetDecl {
                        predicate,
                        is_export,
                        custom_traits,
                        ..
                    } = &mut shell
                    {
                        *predicate = None;
                        *is_export = false;
                        custom_traits.retain(|(t, _)| !crate::ast::will_complain::is_entry(t));
                    }
                    self.found.push(NestedTypeShell {
                        packages: self.packages.clone(),
                        homes: Vec::new(),
                        ours: Vec::new(),
                        body_types: Vec::new(),
                        decl: shell,
                    });
                }
            }
            // Transparent groupings: they open no scope that runs later.
            Stmt::SetLine(..) | crate::ast::sequence!(_) => walk_stmt(self, stmt),
            _ => {
                if let Stmt::VarDecl { name, .. } = stmt
                    && self.in_body
                {
                    self.body_variable = Some(name.clone());
                }
                let saved = (
                    std::mem::replace(&mut self.in_code, true),
                    std::mem::replace(&mut self.in_body, false),
                );
                walk_stmt(self, stmt);
                (self.in_code, self.in_body) = saved;
            }
        }
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        let declares = matches!(
            kind,
            NameKind::VarDecl | NameKind::Param | NameKind::BlockParam | NameKind::SubDecl
        );
        if kind == NameKind::Decl && self.in_code {
            self.code_types.insert(name.to_string());
        }
        if declares && self.body_variable.take_if(|own| own == name).is_none() {
            self.nearer.insert(name.to_string());
        }
        if declares && (self.in_code || self.in_shell_class) {
            self.code_names.insert(bare(name).to_string());
        }
    }
}

/// The depth, in `NestedTypeDecls::homes`, of an `our` variable: it hides a
/// `my` further out, and is in no package's store of `my` variables.
const NOT_STORED: u32 = 0;

/// The variables that the body of the package or type `decl` declares at its
/// own level, each with whether it is an `our` or a constant.
// Cost: O(s), s = statements of the body.
fn body_variables(decl: &Stmt) -> impl Iterator<Item = (&str, bool)> {
    let body = match decl {
        Stmt::ClassDecl { body, .. } | Stmt::RoleDecl { body, .. } | Stmt::Package { body, .. } => {
            &body[..]
        }
        _ => &[],
    };
    crate::ast::scope_members(body).filter_map(|stmt| match stmt {
        Stmt::VarDecl {
            name,
            is_our,
            constant,
            ..
        } => Some((name.as_str(), *is_our || constant.is_some())),
        _ => None,
    })
}

/// A variable's name without its sigil.
// Cost: O(1).
fn bare(name: &str) -> &str {
    name.trim_start_matches(['$', '@', '%', '&', '\\'])
}

/// The non-lexical classes and roles declared inside code anywhere in one
/// top-level statement, in source order (see the module doc comment).
// Cost: O(n), n = size of the statement's AST.
pub fn nested_type_decls(stmt: &Stmt) -> Vec<NestedTypeShell> {
    let mut collector = NestedTypeDecls {
        packages: Vec::new(),
        in_code: false,
        in_shell_class: false,
        code_names: HashSet::new(),
        code_types: HashSet::new(),
        homes: Vec::new(),
        nearer: HashSet::new(),
        in_body: false,
        body_variable: None,
        found: Vec::new(),
    };
    collector.visit_stmt(stmt);
    collector.found
}

/// The types that the body of the class or package `decl` declares at its own
/// level.
// Cost: O(s), s = statements of the body, plus a copy of each such type.
fn types_in_body(decl: &Stmt) -> Vec<Stmt> {
    let (Stmt::ClassDecl { body, .. } | Stmt::Package { body, .. }) = decl else {
        return Vec::new();
    };
    crate::ast::scope_members(body)
        .filter(|stmt| {
            matches!(
                stmt,
                Stmt::ClassDecl { .. }
                    | Stmt::RoleDecl { .. }
                    | Stmt::SubsetDecl { .. }
                    | Stmt::EnumDecl { .. }
                    | Stmt::Package { .. }
            )
        })
        .cloned()
        .collect()
}

/// The `our` routines and constants of the class or package `decl`, as a
/// declaration of its package: its body installs them, and it does not run
/// with the shell. A constant is taken when computing it twice is not seen.
// Cost: O(s), s = statements of the body, plus a copy of each routine.
fn our_subs_of(decl: &Stmt) -> Option<Stmt> {
    let (Stmt::ClassDecl { name, body, .. } | Stmt::Package { name, body, .. }) = decl else {
        return None;
    };
    // A routine of a package calls the package's private ones, which only the
    // package's own body binds.
    if matches!(decl, Stmt::Package { .. })
        && body.iter().any(|stmt| {
            matches!(stmt, Stmt::SubDecl { scope, is_export: false, .. }
                if *scope != crate::ast::SubScope::Our)
        })
    {
        return None;
    }
    let subs: Vec<Stmt> = body
        .iter()
        .filter(|stmt| match stmt {
            Stmt::SubDecl { scope, .. } => *scope == crate::ast::SubScope::Our,
            Stmt::ProtoDecl { is_our, .. } => *is_our,
            Stmt::VarDecl {
                constant: Some(_),
                is_our: true,
                expr,
                custom_traits,
                ..
            } => custom_traits.is_empty() && is_plain_value(expr),
            _ => false,
        })
        .cloned()
        .collect();
    (!subs.is_empty()).then(|| Stmt::Package {
        name: *name,
        body: subs,
        kind: crate::ast::PackageKind::Package,
        custom_traits: Vec::new(),
        is_unit: false,
        is_my: false,
        decl_id: 0,
        spans: None,
    })
}

/// Whether `expr` is built from literals alone, so that computing it has no
/// effect and reads no variable.
// Cost: O(n), n = size of `expr`.
pub fn is_plain_value(expr: &Expr) -> bool {
    struct Plain(bool);
    impl<'ast> Visit<'ast> for Plain {
        fn visit_expr(&mut self, expr: &'ast Expr) {
            self.0 &= matches!(
                expr,
                Expr::Literal(_)
                    | Expr::Spelled(_)
                    | Expr::ArrayLiteral(_)
                    | Expr::Grouped(_)
                    | Expr::Unary { .. }
                    | Expr::Binary { .. }
            );
            if self.0 {
                walk_expr(self, expr);
            }
        }
    }
    let mut plain = Plain(true);
    plain.visit_expr(expr);
    plain.0
}

impl Compiler {
    /// Emit the shell registration of one nested declaration, qualified
    /// against the packages enclosing it inside its top-level statement.
    // Cost: O(p + d), p = length of the package path, d = size of the
    // declaration's shell.
    pub(super) fn emit_nested_type_shell(&mut self, shell: &NestedTypeShell) {
        let saved = (self.current_package.clone(), self.in_unit_package);
        let mut package: Option<String> = None;
        let mut homes = std::collections::HashMap::new();
        for (at, segment) in shell.packages.iter().enumerate() {
            package = Some(match (segment.strip_prefix("GLOBAL::"), &package) {
                (Some(absolute), _) => absolute.to_string(),
                (None, Some(outer)) => format!("{outer}::{segment}"),
                (None, None) => self.qualify_package_name(segment),
            });
            let own = shell.homes.iter().filter(|(_, n)| *n as usize == at + 1);
            for (name, _) in own {
                let home = package.as_deref().unwrap_or_default();
                homes.insert(name.clone(), crate::symbol::Symbol::intern(home));
            }
        }
        // The declaration's own, which its routines mean.
        let depth = shell.packages.len() + 1;
        let mut own = shell.homes.iter().filter(|(_, n)| *n as usize == depth);
        if let Stmt::Package { name, .. } = &shell.decl
            && let Some((first, _)) = own.next()
        {
            let home = match &package {
                Some(outer) => crate::symbol::Symbol::intern(&format!("{outer}::{name}")),
                None => crate::symbol::Symbol::intern(&self.qualify_package_name(name.as_str())),
            };
            homes.insert(first.clone(), home);
            homes.extend(own.map(|(name, _)| (name.clone(), home)));
        }
        let around = (!homes.is_empty()).then(|| self.enter_shell_homes(homes));
        // The declaration is written in a block, whatever is open here.
        let in_block = std::mem::replace(&mut self.package_in_block, true);
        let ours = (self.local_scopes.len(), shell.ours.clone());
        let ours = std::mem::replace(&mut self.shell_ours, ours);
        if let Some(package) = package {
            self.current_package = package;
            self.in_unit_package = true;
        }
        let mut enum_name = String::new();
        if let Stmt::Package { name, .. } = &shell.decl {
            let stored_as = self.qualify_package_name(name.as_str());
            self.within_body_types(&shell.body_types, Some(&stored_as), |compiler| {
                compiler.compile_stmt(&shell.decl);
            });
        } else if matches!(shell.decl, Stmt::EnumDecl { .. }) {
            let idx = self.code.add_stmt(shell.decl.clone());
            if let Stmt::EnumDecl { name, .. } = &shell.decl {
                enum_name = self.qualify_package_name(name.as_str());
            }
            let package = crate::value::Value::str(self.current_package.clone());
            let package_idx = self.code.add_constant(package);
            self.code
                .emit(crate::opcode::OpCode::RegisterEnumShell { idx, package_idx });
            self.emit_enum_traits(&shell.decl, Some(&enum_name));
        } else if matches!(shell.decl, Stmt::SubsetDecl { .. }) {
            self.emit_register_subset(shell.decl.clone(), false, true);
        } else {
            self.emit_type_decl_shell(&shell.decl, TypeShell::Nested);
        }
        (self.current_package, self.in_unit_package) = saved;
        self.shell_ours = ours;
        self.package_in_block = in_block;
        if let Some(around) = around {
            self.leave_package_homes(around);
        }
    }
}
