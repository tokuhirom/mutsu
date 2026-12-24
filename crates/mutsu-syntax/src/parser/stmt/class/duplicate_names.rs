//! A name declared twice in one class, role or grammar body.

use crate::ast::{Expr, Stmt};
use crate::ast::compile_error::{CompileError, ErrAttr, ErrAttrs};
use crate::parser::parse_result::PError;
use crate::symbol::Symbol;
use std::collections::{HashMap, HashSet};

/// How a declaration takes its name among the methods of a package.
#[derive(Clone, Copy, PartialEq)]
enum Claim {
    /// `method`, `submethod`, `token`, ...: the one routine of its name.
    Only,
    /// A `proto`: candidates may follow, nothing else may.
    Proto,
    /// A `multi` candidate.
    Multi,
}

/// One declaration that enters the method table.
struct Entry {
    name: String,
    /// The word the refusal calls it by: `method`, `submethod`, `regex`.
    kind: &'static str,
    claim: Claim,
    private: bool,
}

/// What `stmt` adds to the method table of the package it stands in. A name
/// only known at run time (`method ::($n)`) is left to the registration, and
/// so is a `my`/`our` routine, which is no method.
// Cost: O(1), one symbol read.
fn method_entry(stmt: &Stmt) -> Option<Entry> {
    let (name, kind, claim, private) = match stmt {
        Stmt::MethodDecl {
            name,
            name_expr: None,
            multi,
            is_private,
            is_our: false,
            is_my,
            is_submethod,
            ..
        } if !*is_my => {
            let kind = if *is_submethod { "submethod" } else { "method" };
            let claim = if *multi { Claim::Multi } else { Claim::Only };
            (name, kind, claim, *is_private)
        }
        Stmt::ProtoDecl {
            name,
            is_method: true,
            ..
        } => (name, "method", Claim::Proto, false),
        Stmt::TokenDecl {
            name,
            multi,
            is_my: false,
            is_our: false,
            ..
        }
        | Stmt::RuleDecl {
            name,
            multi,
            is_my: false,
            is_our: false,
            ..
        } => {
            let claim = if *multi { Claim::Multi } else { Claim::Only };
            (name, "regex", claim, false)
        }
        Stmt::ProtoToken {
            name,
            is_my: false,
            is_our: false,
            ..
        } => (name, "regex", Claim::Proto, false),
        _ => return None,
    };
    let name = name.resolve();
    let name = name.strip_prefix('!').unwrap_or(&name).to_string();
    (!name.is_empty()).then_some(Entry {
        name,
        kind,
        claim,
        private,
    })
}

/// The name of a `my`/`our` method or submethod, which is a lexical routine of
/// the package's block and no entry of its method table.
// Cost: O(1), one symbol read.
fn lexical_method(stmt: &Stmt) -> Option<String> {
    let Stmt::MethodDecl {
        name,
        name_expr: None,
        multi: false,
        is_my,
        is_our,
        body,
        ..
    } = stmt
    else {
        return None;
    };
    // `my method foo {...}` announces the one that follows.
    let stub = matches!(body.as_slice(), [Stmt::Expr(Expr::Call { name, .. })]
        if crate::ast::stub::is_marker(name.as_str()));
    if stub || !(*is_my || *is_our) {
        return None;
    }
    let name = name.resolve();
    let name = name.strip_prefix('!').unwrap_or(&name);
    (!name.is_empty()).then(|| name.to_string())
}

fn refusal(class: &str, message: String, attrs: &[(&'static str, &str)]) -> PError {
    let mut all = ErrAttrs::new();
    all.insert("message", ErrAttr::str(message.clone()));
    for (key, value) in attrs {
        all.insert(key, ErrAttr::str((*value).to_string()));
    }
    let exception = CompileError::make_instance(Symbol::intern(class), all);
    PError::fatal_with_exception(message, Box::new(exception))
}

/// Refuse a second only method, submethod or regex of one name in the body of
/// `package`, and a second private method. A role may hold a `multi` beside an
/// only method (`is_role`); a class or grammar may not. A second `my` or `our`
/// method of one name declares a routine of the block again.
// Cost: O(n), n = statements of `body`.
pub fn reject_duplicate_methods(package: &str, body: &[Stmt], is_role: bool) -> Result<(), PError> {
    let mut taken: HashMap<String, Claim> = HashMap::new();
    let mut private: HashSet<String> = HashSet::new();
    let mut candidates: HashMap<String, &'static str> = HashMap::new();
    let mut lexical: HashSet<String> = HashSet::new();
    for name in body.iter().filter_map(lexical_method) {
        if lexical.contains(&name) {
            return Err(refusal(
                "X::Redeclaration",
                format!("Redeclaration of method '{name}'."),
                &[("symbol", &name), ("what", "method")],
            ));
        }
        lexical.insert(name);
    }
    for entry in body.iter().filter_map(method_entry) {
        if entry.private {
            if entry.claim == Claim::Only && !private.insert(entry.name.clone()) {
                let name = &entry.name;
                return Err(refusal(
                    "X::Comp::AdHoc",
                    format!("Private method '{name}' already declared in package {package}"),
                    &[],
                ));
            }
            continue;
        }
        if entry.claim == Claim::Multi {
            candidates.entry(entry.name).or_insert(entry.kind);
            continue;
        }
        let name = &entry.name;
        if taken.contains_key(name) {
            let kind = entry.kind;
            return Err(refusal(
                "X::Method::Duplicate",
                format!(
                    "Package '{package}' already has a {kind} '{name}' (did you mean to declare a multi method?)"
                ),
                &[
                    ("method", name),
                    ("method-type", kind),
                    ("typename", package),
                ],
            ));
        }
        taken.insert(entry.name, entry.claim);
    }
    if is_role {
        return Ok(());
    }
    let mut mixed: Vec<&String> = candidates
        .keys()
        .filter(|name| taken.get(*name) == Some(&Claim::Only))
        .collect();
    mixed.sort();
    match mixed.first() {
        Some(name) => Err(refusal(
            "X::Comp::AdHoc",
            format!(
                "Cannot have a multi candidate for '{name}' when an only method is also in the package '{package}'"
            ),
            &[],
        )),
        None => Ok(()),
    }
}

/// Refuse a second attribute of one name and sigil in the body of `package`
/// (`has $.m; has $!m`).
// Cost: O(n), n = statements of `body`.
pub fn reject_duplicate_attributes(package: &str, body: &[Stmt]) -> Result<(), PError> {
    let mut seen: HashSet<(char, Symbol)> = HashSet::new();
    for stmt in body {
        if let Stmt::HasDecl {
            name,
            sigil,
            is_our: false,
            is_my: false,
            ..
        } = stmt
            && !name.as_str().is_empty()
            && !seen.insert((*sigil, *name))
        {
            return Err(refusal(
                "X::AdHoc",
                format!(
                    "Package '{package}' already has an attribute named '{sigil}!{}'",
                    name.as_str()
                ),
                &[],
            ));
        }
    }
    Ok(())
}
