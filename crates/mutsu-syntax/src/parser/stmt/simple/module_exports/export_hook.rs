//! Approximating the export set of a module that exports through a run-time
//! `sub EXPORT` hook (ADR-0087).
//!
//! The surrounding static scan looks for `is export` traits. A module that
//! computes its exports in `sub EXPORT` carries none, so it contributes nothing
//! to the importer's parse-time knowledge and every call shape that needs the
//! parser to know a name is a routine — a listop call above all — fails to
//! parse. This module supplies the approximation the scan falls back to.

use super::InlineModuleExport;
use crate::ast::Stmt;
use crate::ast::var_marks::TermMark;
use std::collections::{HashMap, HashSet};

/// Does this module install its imports at run time through a `sub EXPORT`
/// hook, rather than through `is export` traits?
///
/// `sub EXPORT` is Raku's escape hatch for computing an export set at load
/// time: whatever `Map` it returns becomes the importer's lexical import. The
/// static scan in the parent module cannot evaluate it — mutsu loads modules at run time, so
/// the set genuinely does not exist while the importing file is being parsed —
/// which is why its presence switches on the unit-scope approximation here
/// (ADR-0087).
///
/// Only a *unit-scope* `EXPORT` counts: that is the only place rakudo looks for
/// the hook, so a `sub EXPORT` nested inside a class body is an ordinary
/// routine and says nothing about how the module exports.
// Cost: O(n), n = number of statements in the unit's own scope.
pub(super) fn declares_export_sub(stmts: &[Stmt]) -> bool {
    unit_scope(stmts).any(|stmt| match stmt {
        Stmt::SubDecl { name, .. } | Stmt::ProtoDecl { name, .. } => name.resolve() == "EXPORT",
        _ => false,
    })
}

/// The compunit's own unit scope. `unit module Foo;` wraps the rest of the
/// file, but its declarations are still the compunit's unit-scope ones.
fn unit_scope(stmts: &[Stmt]) -> impl Iterator<Item = &Stmt> {
    crate::ast::scope_members(stmts).through_unit_package()
}

/// Approximate the export set of a `sub EXPORT` module with the routines it
/// declares in its own unit scope (ADR-0087).
///
/// The dominant idiom exports exactly that set — `UNIT::.grep: { .key.starts-with('&') }`
/// (String::Utils, and most of lizmat's ecosystem) — and every other shape
/// draws its `Pair` values from the same pool of unit-scope routines. The
/// approximation is therefore a superset in practice: it can name a routine the
/// module keeps to itself, and it misses a name the hook synthesises out of
/// thin air.
///
/// That asymmetry is deliberate. The only thing the parse phase does with this
/// set is decide that an identifier is a routine, which is what lets
/// `root <abcd abce>` parse as a listop call instead of an infix `<` comparison.
/// A name that is *not* really exported still resolves against the run-time
/// import set, which is computed by actually running `sub EXPORT`, so a
/// superset costs a worse diagnostic at worst and never changes the meaning of
/// a program that runs. Registering nothing — today's behavior — makes every
/// such call shape a hard parse error.
pub(super) fn collect_unit_scope_routines(
    stmts: &[Stmt],
    out: &mut HashMap<String, InlineModuleExport>,
) {
    for stmt in unit_scope(stmts) {
        match stmt {
            Stmt::SubDecl { name, .. } | Stmt::ProtoDecl { name, .. } => {
                let resolved = name.resolve();
                // `EXPORT` is the hook itself; rakudo never exports it, and the
                // `UNIT::` idiom excludes it by name. A qualified `sub Foo::bar`
                // is installed in a package, not in the unit's lexical scope.
                if resolved.is_empty() || resolved == "EXPORT" || resolved.contains("::") {
                    continue;
                }
                out.entry(resolved.clone()).or_insert(InlineModuleExport {
                    name: resolved,
                    precedence: None,
                    associativity: None,
                    is_test_assertion: false,
                });
            }
            _ => {}
        }
    }
}

/// The unit-scope `sub EXPORT`'s own body, if this module declares one —
/// same unit scope as [`declares_export_sub`].
fn find_export_sub_body(stmts: &[Stmt]) -> Option<&[Stmt]> {
    unit_scope(stmts).find_map(|stmt| match stmt {
        Stmt::SubDecl { name, body, .. } if name.resolve() == "EXPORT" => Some(body.as_slice()),
        _ => None,
    })
}

/// The body of the `sub EXPORT` rakudo really calls: one in the compunit's
/// outer scope. A `sub EXPORT` below a `unit module` line is a routine of the
/// package (`find_export_sub_body` takes it too, for its superset of parse
/// names), so the literal keys a `use` declares as bindings come from this one
/// only.
// Cost: O(s), s = statements of the outer scope.
fn find_export_hook_body(stmts: &[Stmt]) -> Option<&[Stmt]> {
    crate::ast::scope_members(stmts)
        .take_while(|stmt| {
            !matches!(
                stmt,
                Stmt::Package { is_unit: true, .. } | Stmt::ClassDecl { is_unit: true, .. }
            )
        })
        .find_map(|stmt| match stmt {
            Stmt::SubDecl { name, body, .. } if name.resolve() == "EXPORT" => Some(body.as_slice()),
            _ => None,
        })
}

/// The declarations whose values an `EXPORT` hook's body can hand out: the
/// members of the body's own scope and, when the scope ends in a bare block —
/// whose value is the hook's return value — that block's members too, and so
/// on. An earlier bare block is a scope of its own that ends before the
/// returned `Map` is built, so nothing declared in it can be exported.
// Cost: O(n), n = number of statements in those scopes.
fn export_body_members(body: &[Stmt]) -> Vec<&Stmt> {
    let mut out = Vec::new();
    let mut scope = body;
    loop {
        let start = out.len();
        out.extend(crate::ast::scope_members(scope));
        let tail = out[start..]
            .iter()
            .rev()
            .find(|s| !matches!(s, Stmt::SetLine(..)));
        match tail {
            Some(Stmt::Block(inner)) => scope = inner,
            _ => return out,
        }
    }
}

/// A second idiom `sub EXPORT` modules use, distinct from the `UNIT::`-grep
/// [`collect_unit_scope_routines`] approximates: building the exported names as
/// LOCAL declarations inside the hook's own body and hand-assembling the
/// returned `Map` from them (French's `my &infix:<et> = sub (...) {...}`,
/// `my \vrai = True;`, ...; lizmat's ecosystem leans on `UNIT::` instead, but
/// not every `sub EXPORT` module does).
///
/// The operator-slot spelling `my &infix:<op> = ...` is collected by
/// [`collect_export_hook_operator_subs`]: the custom-infix-word matcher takes a
/// word only when it is a declared (or CORE) infix, so the importer's parse has
/// to learn "et" is one (#9918).
///
/// A plain VALUE term (`my \vrai = True;`) needs this walk: an unknown
/// bareword defaults to a listop-call head, so `vrai et 2` misparsed as
/// `vrai(et, 2)` and died evaluating `et` as if it were a zero-arg call
/// (`Unknown function: et`) — the infix guess never even got a chance,
/// because the term guess ran first and swallowed it as an argument.
///
/// `my \x = ...` compiles to a `VarDecl` marked [`TermMark::Readonly`]
/// (the parser's mark for a sigilless declaration); this walks the hook's body
/// ([`export_body_members`]: through a `SyntheticBlock`, and into a bare block
/// that ends the body) collecting every one it finds, so the importer's parse learns `vrai` is a term with
/// no arguments to swallow, the same way an exported `constant` already does.
fn collect_export_body_value_terms(stmts: &[Stmt], out: &mut Vec<String>) {
    let members = export_body_members(stmts);
    for member in &members {
        // The same declaration a `.AST` parse keeps as written.
        if let Stmt::Ast(node) = member
            && let crate::ast::parsed::ParsedStmt::SigillessDecl(decl) = node.as_ref()
        {
            out.push(decl.name.clone());
        }
    }
    for member in &members {
        if let Stmt::VarDecl { name, marks, .. } = member
            && marks.term == TermMark::Readonly
        {
            out.push(name.clone());
        }
    }
}

/// Extend `out` with the value terms an `EXPORT` hook declares locally in its
/// own body — see [`collect_export_body_value_terms`]. A no-op unless this
/// module actually declares the hook (checked again here rather than trusting
/// the caller, since the AST walk and the `declares_export_sub` regex
/// fallback can disagree on best-effort-parsed sources).
pub(super) fn collect_export_hook_value_terms(stmts: &[Stmt], out: &mut Vec<String>) {
    if let Some(body) = find_export_sub_body(stmts) {
        collect_export_body_value_terms(body, out);
    }
}

/// A fourth idiom: an operator declared as an ordinary LOCAL routine inside the
/// hook's own body and handed out through the returned `Map` (Understitch's
/// `sub infix:<_> (...) is equiv(&infix:<~>) { ... }` followed by
/// `Map.new: '&infix:<_>' => &infix:<_>`). It carries no `is export`, so the
/// precise walker skips it.
///
/// Without it every form that asks whether an operator is DECLARED — plain
/// word-infix use (#9918) and the reduction metaop `[_]` — rejects it.
/// A categorical routine declared in the hook has no purpose other than being
/// exported (the hook's body is a private lexical scope that ends when it
/// returns), so it is collected, with the precedence/associativity traits the
/// importer's parse needs.
pub(super) fn collect_export_hook_operator_subs(
    stmts: &[Stmt],
    exports: &mut HashMap<String, InlineModuleExport>,
) {
    if let Some(body) = find_export_sub_body(stmts) {
        collect_operator_subs_in(body, exports);
    }
}

fn collect_operator_subs_in(stmts: &[Stmt], exports: &mut HashMap<String, InlineModuleExport>) {
    for stmt in export_body_members(stmts) {
        match stmt {
            Stmt::SubDecl {
                name,
                associativity,
                precedence_trait,
                ..
            } => {
                let resolved = name.resolve();
                if !is_operator_routine_name(&resolved) {
                    continue;
                }
                exports.entry(resolved.clone()).or_insert_with(|| {
                    super::sub_export_entry(
                        resolved,
                        precedence_trait.as_ref(),
                        associativity.clone(),
                        false,
                    )
                });
            }
            // The operator-slot variable spelling, `my &infix:<et> = sub {...}`
            // (French). It is exported the same way, and the importer's parse
            // must know it: an undeclared word is not an infix (#9918).
            Stmt::VarDecl { name, .. } => {
                let Some(resolved) = name.strip_prefix('&') else {
                    continue;
                };
                if !is_operator_routine_name(resolved) {
                    continue;
                }
                exports.entry(resolved.to_string()).or_insert_with(|| {
                    super::sub_export_entry(resolved.to_string(), None, None, false)
                });
            }
            _ => {}
        }
    }
}

fn is_operator_routine_name(name: &str) -> bool {
    [
        "infix:<",
        "prefix:<",
        "postfix:<",
        "circumfix:<",
        "postcircumfix:<",
    ]
    .iter()
    .any(|category| name.starts_with(category))
}

/// A sixth idiom: the returned `Map` names an operator or a term by a string
/// literal key, `Map.new('&term:<today>' => &today)` (the Today dist), so the
/// exported name exists only as that key. `&term:<today>` makes the bareword
/// `today` a term -- the importer's parse must know it, or `today + 1`
/// parses as the listop call `today(+1)`.
///
/// A plain routine is named the same way (`'&config' => -> &block {...}`,
/// Red's migration artifacts), and the `Map` may be built by a helper the hook
/// calls (`sub EXPORT($kind) { Red::Migration::Artifact::builders($kind) }`),
/// so every such key in a module that declares the hook counts: the usual
/// superset, which only lets the importer's parse read `config { ... }` as a
/// listop call.
// Cost: O(n), n = AST nodes of the module.
pub(super) fn collect_export_hook_literal_keys(
    stmts: &[Stmt],
    exports: &mut HashMap<String, InlineModuleExport>,
) {
    if find_export_sub_body(stmts).is_none() {
        return;
    }
    let mut keys = LiteralPairKeys::default();
    for stmt in stmts {
        crate::ast_visit::Visit::visit_stmt(&mut keys, stmt);
    }
    for name in keys.names {
        exports
            .entry(name.clone())
            .or_insert_with(|| super::sub_export_entry(name, None, None, false));
    }
}

/// Whether `name` is an ordinary routine identifier (`config`, `make-table`).
// Cost: O(k), k = length of `name`.
fn is_plain_routine_name(name: &str) -> bool {
    let mut chars = name.chars();
    chars.next().is_some_and(|c| c.is_alphabetic() || c == '_')
        && name
            .chars()
            .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''))
}

/// The `'&name' => ...` pair keys a module with an `EXPORT` hook spells out.
#[derive(Default)]
struct LiteralPairKeys {
    names: Vec<String>,
}

impl<'ast> crate::ast_visit::Visit<'ast> for LiteralPairKeys {
    fn visit_expr(&mut self, expr: &'ast crate::ast::Expr) {
        if let crate::ast::Expr::Binary {
            left,
            op: crate::token_kind::TokenKind::FatArrow,
            ..
        } = expr
            && let crate::ast::Expr::Literal(key) = left.as_ref()
            && let Some(name) = key.as_str().and_then(|k| k.strip_prefix('&'))
            && (is_operator_routine_name(name)
                || name.starts_with("term:<")
                || is_plain_routine_name(name))
        {
            self.names.push(name.to_string());
        }
        crate::ast_visit::walk_expr(self, expr);
    }
}

/// The variables and lowercase terms an `EXPORT` hook names by a string
/// literal key of a pair (`'$x' => $x`, `'@log' => @log`, `'vrai' => vrai`),
/// in their key spelling (ADR-8751). A block that `use`s the module declares
/// each one as its own binding, which the import fills with the hook's value
/// (`Compiler::bind_block_imported_vars`).
///
/// A superset, like the rest of this file: a key the hook does not return at
/// run time binds `Any`. A key with a twigil, and a sigilless key that does
/// not start with a lowercase letter, are left out: an uppercase one is
/// usually a type (`'MyAlias' => Int`), which type positions resolve by name,
/// so it keeps the run-time import.
// Cost: O(n), n = AST nodes of the hook's body.
pub(super) fn collect_export_hook_value_keys(stmts: &[Stmt]) -> Vec<String> {
    let Some(body) = find_export_hook_body(stmts) else {
        return Vec::new();
    };
    let mut keys = LiteralValueKeys::default();
    for stmt in body {
        crate::ast_visit::Visit::visit_stmt(&mut keys, stmt);
    }
    keys.names
}

/// The `'$name' => ...` / `'name' => ...` pair keys an `EXPORT` body spells
/// out ([`collect_export_hook_value_keys`]).
#[derive(Default)]
struct LiteralValueKeys {
    names: Vec<String>,
}

impl<'ast> crate::ast_visit::Visit<'ast> for LiteralValueKeys {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        // A routine declared in the hook is private to it: the named
        // arguments its body passes (`M::tj($o, :pretty(True))`) are not
        // export keys (#17273).
        if !matches!(stmt, Stmt::SubDecl { .. }) {
            crate::ast_visit::walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast crate::ast::Expr) {
        if let crate::ast::Expr::Binary {
            left,
            op: crate::token_kind::TokenKind::FatArrow,
            form: crate::ast::BinaryForm::Infix | crate::ast::BinaryForm::QuotedKey,
            ..
        } = expr
            && let crate::ast::Expr::Literal(key) = left.as_ref()
            && let Some(key) = key.as_str()
            && is_value_export_key(key)
            && !self.names.iter().any(|name| name == key)
        {
            self.names.push(key.to_string());
        }
        crate::ast_visit::walk_expr(self, expr);
    }
}

/// Whether `key` names a plain variable (`$x`, `@x`, `%x`) or a lowercase
/// sigilless term (`vrai`, `is-even`).
// Cost: O(n), n = length of `key`.
fn is_value_export_key(key: &str) -> bool {
    let bare = key.strip_prefix(['$', '@', '%']).unwrap_or(key);
    let mut chars = bare.chars();
    let first_ok = match chars.next() {
        Some(c) if bare.len() < key.len() => c.is_alphabetic() || c == '_',
        Some(c) => c.is_lowercase(),
        None => false,
    };
    first_ok && chars.all(|c| c.is_alphanumeric() || c == '_' || c == '-' || c == '\'')
}

/// The uppercase literal pair keys of an `EXPORT` hook's body whose value is
/// a bare type name (`'MyAlias' => Int`, `'HookClass' => HookClass`): types
/// the hook hands out, which the importer's parse must know as type names.
// Cost: O(n), n = AST nodes of the hook's body.
pub(super) fn collect_export_hook_type_keys(stmts: &[Stmt]) -> Vec<String> {
    let Some(body) = find_export_hook_body(stmts) else {
        return Vec::new();
    };
    let mut keys = LiteralTypeKeys::default();
    for stmt in body {
        crate::ast_visit::Visit::visit_stmt(&mut keys, stmt);
    }
    keys.names
}

/// The subsets and classes the compunit's outer scope declares under a native
/// type's name (Native::Overflow's `my subset int8 of Int where ...`). A hook
/// can hand them out under keys it computes, so an importer's declaration must
/// not take the name for the native type (#24726).
// Cost: O(s), s = statements of the outer scope.
pub(super) fn collect_own_native_named_types(stmts: &[Stmt]) -> Vec<String> {
    crate::ast::scope_members(stmts)
        .filter_map(|stmt| match stmt {
            Stmt::SubsetDecl { name, .. } | Stmt::ClassDecl { name, .. } => Some(name.resolve()),
            _ => None,
        })
        .filter(|name| crate::native_types::is_core_native_type_name(name))
        .collect()
}

/// Types re-exported through a qualified `Pkg::EXPORT::TAG::` stash reference.
/// Look through the module's methods too: a hook may return `Exporter.exports`,
/// whose method body contains the stash reference.
// Cost: O(n + r * t), n = AST nodes, r = stash references,
// t = exported types in a referenced module.
pub(super) fn collect_export_hook_stash_types(stmts: &[Stmt]) -> Vec<String> {
    #[derive(Default)]
    struct StashTypes {
        names: Vec<String>,
        seen: HashSet<String>,
    }
    impl<'ast> crate::ast_visit::Visit<'ast> for StashTypes {
        fn visit_expr(&mut self, expr: &'ast crate::ast::Expr) {
            if let crate::ast::Expr::PseudoStash(stash) = expr
                && let Some((module, tag)) = stash.split_once("::EXPORT::")
                && let Some(tag) = tag.strip_suffix("::")
                && let Some(types) = super::exported_types::scanned_exported_types(module)
            {
                let tags = if tag == "DEFAULT" {
                    Vec::new()
                } else {
                    vec![tag.to_string()]
                };
                for ty in types.iter().filter(|ty| ty.imported_by(&tags)) {
                    if self.seen.insert(ty.name.clone()) {
                        self.names.push(ty.name.clone());
                    }
                }
            }
            crate::ast_visit::walk_expr(self, expr);
        }
    }
    let mut found = StashTypes::default();
    for stmt in stmts {
        crate::ast_visit::Visit::visit_stmt(&mut found, stmt);
    }
    found.names
}

/// The `'Name' => Type` pair keys ([`collect_export_hook_type_keys`]).
#[derive(Default)]
struct LiteralTypeKeys {
    names: Vec<String>,
}

impl<'ast> crate::ast_visit::Visit<'ast> for LiteralTypeKeys {
    fn visit_expr(&mut self, expr: &'ast crate::ast::Expr) {
        if let crate::ast::Expr::Binary {
            left,
            op: crate::token_kind::TokenKind::FatArrow,
            right,
            ..
        } = expr
            && let crate::ast::Expr::Literal(key) = left.as_ref()
            && let Some(key) = key.as_str()
            && key.starts_with(|c: char| c.is_uppercase())
            && key
                .chars()
                .all(|c| c.is_alphanumeric() || c == '_' || c == '-' || c == ':')
            && let crate::ast::Expr::BareWord(value) = right.as_ref()
            && value.starts_with(|c: char| c.is_uppercase())
            && !self.names.iter().any(|name| name == key)
        {
            self.names.push(key.to_string());
        }
        crate::ast_visit::walk_expr(self, expr);
    }
}
