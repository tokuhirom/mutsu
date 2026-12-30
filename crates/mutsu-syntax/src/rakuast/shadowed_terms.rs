//! Which math-constant term names a RakuAST unit redeclares.
//!
//! `Term::Name` for `pi`/`e`/`tau` is the setting constant unless the unit
//! declares a term of that name (`-> \e { }`, `constant e`, an enum member):
//! the parser makes the same choice at parse time, but the node does not say
//! which one it meant, so lowering re-derives it from the unit's declarations.

use std::collections::HashSet;

use super::lower::{leaf_str, list_field, named_child, named_child_or_positional, positional_leaf};
use super::name_parts::{self, NameShape};
use super::{RakuAstClass, RakuAstFieldValue, RakuAstNode};
use crate::ast::Stmt;
use crate::ast::parsed::ParsedStmt;
use crate::ast_visit::Visit;
use crate::rakuast::Item;
use crate::rakuast::ItemView;
use crate::scope::{ListScope, ListStack, NameScope, UnitFacts, UnitGuard};

/// Opens a statement list's scope for the `True` / `False` it redeclares, which
/// holds in its own block and what is nested in it, as in the parser.
// Cost: O(1).
pub(super) fn enter_scope(names: &NameScope) -> ListScope<'_> {
    ListScope::enter(names, ListStack::Keywords)
}

/// Record the `True` / `False` term the statement `stmt` declares, if it does.
// Cost: O(1).
pub(super) fn note_keyword_declaration(names: &NameScope, stmt: &RakuAstNode) {
    let target = if stmt.class == RakuAstClass::StatementExpression {
        match named_child(stmt, "expression") {
            Ok(inner) => inner,
            Err(_) => return,
        }
    } else {
        stmt
    };
    let name = match target.class {
        RakuAstClass::VarDeclarationConstant => leaf_str(target, "name").ok(),
        RakuAstClass::VarDeclarationTerm => named_child(target, "name")
            .ok()
            .and_then(name_parts::name_shape)
            .and_then(|shape| match shape {
                NameShape::Identifier(name) => Some(name),
                _ => None,
            }),
        _ => None,
    };
    if let Some(name) = name.filter(|n| n == "True" || n == "False") {
        names.note_in_list(ListStack::Keywords, name);
    }
}

/// Whether an enclosing statement list redeclares the term `True` / `False`.
// Cost: O(s), s = open scopes.
pub(super) fn is_keyword_shadowed(names: &NameScope, name: &str) -> bool {
    names.in_open_list(ListStack::Keywords, name)
}

/// Install, for the unit `root` while the guard lives, the names it declares
/// that lowering resolves other names against: the constants it redeclares,
/// its sigilless terms, its packages and its routines. One walk of the unit
/// finds all four.
// Cost: O(n), n = nodes in the unit.
pub(super) fn scan<'a>(names: &'a NameScope, root: &RakuAstNode) -> UnitGuard<'a> {
    let mut found = Found::default();
    walk(root, false, &mut found);
    UnitGuard::enter(
        names,
        UnitFacts {
            shadowed: found.shadowed,
            terms: found.terms,
            packages: found.packages,
            routines: found.routines,
            core_named: HashSet::new(),
        },
    )
}

/// [`scan`] for an executing unit, which is the parser's own statements: the
/// same four facts, read from the statements themselves.
// Cost: O(n), n = nodes in the unit.
#[cfg(test)]
pub(super) fn scan_stmts<'a>(names: &'a NameScope, stmts: &[Stmt]) -> UnitGuard<'a> {
    UnitGuard::enter(names, facts_of(stmts))
}

/// The facts of `scan_stmts` for a unit finalized in source order (ADR-15760 §7.2 (c)):
/// only its routines are installed up front (a routine is hoisted); each
/// top-level statement adds the rest as it is reached ([`declare_statement`]).
// Cost: O(n), n = nodes in the unit.
pub(super) fn scan_routines<'a>(names: &'a NameScope, stmts: &[Stmt]) -> UnitGuard<'a> {
    let UnitFacts {
        routines,
        core_named,
        ..
    } = facts_of(stmts);
    UnitGuard::enter(
        names,
        UnitFacts {
            routines,
            core_named,
            ..UnitFacts::default()
        },
    )
}

/// Add what the top-level statement `stmt` declares, other than routines, to
/// the installed unit facts.
// Cost: O(n), n = size of `stmt`.
pub(super) fn declare_statement(names: &NameScope, stmt: &Stmt) {
    names.extend_unit_in_order(facts_of(std::slice::from_ref(stmt)));
}

/// The facts the statements `stmts` declare.
// Cost: O(n), n = nodes of `stmts`.
fn facts_of(stmts: &[Stmt]) -> UnitFacts {
    let mut facts = Facts::default();
    crate::ast_visit::walk_stmts(&mut facts, stmts);
    let Facts {
        terms,
        shadowed,
        packages,
        routines,
        core_named,
    } = facts;
    let mut all_shadowed = terms.clone();
    all_shadowed.extend(shadowed);
    UnitFacts {
        shadowed: all_shadowed,
        terms,
        packages,
        routines,
        core_named,
    }
}

/// What the parser's statements declare that lowering resolves names against:
/// sigilless terms, the names a constant or an enum makes the unit's own, the
/// packages, and the routines (`sub`, `my &name`, a `&name` parameter).
#[derive(Default)]
struct Facts {
    terms: HashSet<String>,
    shadowed: HashSet<String>,
    packages: HashSet<String>,
    routines: HashSet<String>,
    core_named: HashSet<String>,
}

impl<'ast> Visit<'ast> for Facts {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Some(name) = crate::ast::core_named_type::lexical_core_name(stmt) {
            self.core_named.insert(name.to_string());
        }
        match stmt {
            Stmt::Ast(node) => match node.as_ref() {
                ParsedStmt::SigillessDecl(source) => {
                    self.terms.insert(source.name.clone());
                }
                // `my (\e, \f) := ...`: each sigilless element is a term.
                ParsedStmt::SignatureDecl(source) => {
                    let sigilless = source.vars.iter().filter(|var| var.sigilless);
                    self.terms.extend(sigilless.map(|var| var.name.clone()));
                }
                _ => {}
            },
            Stmt::SubDecl { name, .. } => {
                self.routines.insert(name.resolve());
            }
            // `my &name` declares a routine of the unit.
            Stmt::VarDecl { name, constant, .. } => {
                if let Some(code) = name.strip_prefix('&') {
                    self.routines.insert(code.to_string());
                }
                if let Some(sigil) = constant {
                    // `constant term:<$box> = ...` declares the term `$box`.
                    // A sigiled constant is the term `term:<$x>`, as the
                    // conversion spells it; the parser stores the bare name.
                    if matches!(sigil, crate::ast::ConstantSigil::Term) {
                        self.terms.insert(name.clone());
                    }
                    self.shadowed.insert(name.clone());
                }
            }
            Stmt::EnumDecl { name, variants, .. } => {
                self.shadowed.insert(name.resolve());
                self.shadowed
                    .extend(variants.iter().map(|(variant, _)| variant.clone()));
            }
            Stmt::ClassDecl { name, .. }
            | Stmt::RoleDecl { name, .. }
            | Stmt::Package { name, .. } => {
                self.packages.insert(name.resolve());
            }
            _ => {}
        }
        crate::ast_visit::walk_stmt(self, stmt);
    }

    fn visit_param(&mut self, param: &'ast crate::ast::ParamDef) {
        // `-> \p { ... }`: a sigilless parameter is a term of its body.
        if param.sigilless {
            self.terms.insert(param.name.clone());
        }
        // A `&name` parameter is a routine of the unit.
        if let Some(name) = param.name.strip_prefix('&') {
            self.routines.insert(name.to_string());
        }
        crate::ast_visit::walk_param(self, param);
    }
}

/// The terms the statement `stmt` of the parser declares in its own scope:
/// `my \x`, the `\x` of a `my (...)`, a `constant`.
// Cost: O(d), d = the names it declares.
pub(crate) fn declared_terms(stmt: &Stmt) -> Vec<&str> {
    match stmt {
        Stmt::Ast(node) => match node.as_ref() {
            ParsedStmt::SigillessDecl(source) => vec![source.name.as_str()],
            ParsedStmt::SignatureDecl(source) => {
                let sigilless = source.vars.iter().filter(|var| var.sigilless);
                sigilless.map(|var| var.name.as_str()).collect()
            }
            _ => Vec::new(),
        },
        Stmt::VarDecl {
            name,
            constant: Some(crate::ast::ConstantSigil::Term),
            ..
        } => {
            vec![name.as_str()]
        }
        _ => Vec::new(),
    }
}

/// Whether the unit being lowered declares a package named `name`.
/// A declared `class Nil` makes `Nil` that type, not the setting's `Nil` term.
// Cost: O(k), k = length of `name`.
pub(super) fn declares_package(names: &NameScope, name: &str) -> bool {
    names.unit().packages.contains(name)
}

/// Whether the unit being lowered declares a sigilless term `name`.
// Cost: O(k), k = length of `name`.
pub(super) fn is_declared_term(names: &NameScope, name: &str) -> bool {
    names.unit().terms.contains(name)
}

/// Whether `name` is a sigilless value term the unit declares or the parser
/// scope it is lowered in knows (a term imported from a module).
// Cost: O(s), s = open parser scopes.
pub(super) fn is_value_term(names: &NameScope, name: &str) -> bool {
    is_declared_term(names, name) || crate::parser::is_user_declared_value_term(name)
}

/// Whether the unit being lowered, or the code that called the `EVAL` it is,
/// declares a term named `name`.
// Cost: O(k), k = length of `name`.
pub(super) fn is_shadowed(names: &NameScope, name: &str) -> bool {
    names.unit().shadowed.contains(name) || names.caller_declares_constant(name)
}

fn is_term_declaration(class: RakuAstClass) -> bool {
    matches!(
        class,
        RakuAstClass::ParameterTargetTerm
            | RakuAstClass::VarDeclarationConstant
            | RakuAstClass::VarDeclarationTerm
            | RakuAstClass::TypeEnum
    )
}

#[derive(Default)]
struct Found {
    shadowed: HashSet<String>,
    terms: HashSet<String>,
    packages: HashSet<String>,
    routines: HashSet<String>,
}

fn walk(node: &RakuAstNode, in_decl: bool, found: &mut Found) {
    if node.class == RakuAstClass::TypeEnum
        && let Ok(term) = named_child(node, "term")
        && term.class == RakuAstClass::QuotedString
        && let Ok(processors) = list_field(term, "processors")
        && matches!(
            processors
                .iter()
                .filter_map(|p| p.as_str())
                .collect::<Vec<_>>()
                .as_slice(),
            ["words" | "quotewords", "val"]
        )
        && let Ok(segments) = list_field(term, "segments")
    {
        for segment in segments {
            if let ItemView::RakuAst(segment) = segment.view()
                && segment.class == RakuAstClass::StrLiteral
                && let Ok(text) = positional_leaf(segment)
                && let ItemView::Str(text) = text.view()
            {
                found
                    .shadowed
                    .extend(text.split_whitespace().map(str::to_string));
            }
        }
    }
    if let Some(name) = super::declared_routines::declared_by(node) {
        found.routines.insert(name);
    }
    if matches!(
        node.class,
        RakuAstClass::Class
            | RakuAstClass::Role
            | RakuAstClass::Grammar
            | RakuAstClass::Module
            | RakuAstClass::Package
    ) && let Ok(name) = named_child(node, "name")
        && let Some(NameShape::Identifier(name)) = name_parts::name_shape(name)
    {
        found.packages.insert(name);
    }
    let declared = match node.class {
        RakuAstClass::VarDeclarationTerm => named_child(node, "name").ok(),
        RakuAstClass::ParameterTargetTerm => named_child_or_positional(node).ok(),
        _ => None,
    };
    if let Some(name) = declared
        && let Some(NameShape::Identifier(name)) = name_parts::name_shape(name)
    {
        found.terms.insert(name);
    }
    if node.class == RakuAstClass::VarDeclarationConstant
        && let Ok(name) = leaf_str(node, "name")
    {
        // `constant term:<$box> = ...` declares the term `$box`, sigil and all.
        if let Some(term) = name
            .strip_prefix("term:<")
            .and_then(|rest| rest.strip_suffix('>'))
        {
            found.terms.insert(term.to_string());
        } else if !name.starts_with(['$', '@', '%', '&']) {
            found.terms.insert(name);
        }
    }
    let in_decl = in_decl || is_term_declaration(node.class);
    for field in &node.fields {
        // The initializer of `constant p = pi` / `my \p = pi` reads terms, it
        // declares none.
        let in_decl = in_decl
            && !(matches!(
                node.class,
                RakuAstClass::VarDeclarationConstant | RakuAstClass::VarDeclarationTerm
            ) && field.name == Some("initializer"));
        match &field.value {
            RakuAstFieldValue::Node(v) => walk_value(v, in_decl, found),
            RakuAstFieldValue::List(items) => {
                for v in items {
                    walk_value(v, in_decl, found);
                }
            }
            RakuAstFieldValue::Adverb(_) => {}
        }
    }
}

fn walk_value(v: &Item, in_decl: bool, found: &mut Found) {
    match v.view() {
        ItemView::RakuAst(child) => walk(child, in_decl, found),
        ItemView::Str(s) if in_decl => {
            found.shadowed.insert(s.to_string());
        }
        _ => {}
    }
}
