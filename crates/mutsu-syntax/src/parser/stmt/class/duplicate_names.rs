//! Checks on the names declared in one class, role or grammar body.

use crate::ast::compile_error::{CompileError, ErrAttr, ErrAttrs};
use crate::ast::{SrcSpan, Stmt};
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

/// Where a package body was written, for the position of a refusal.
pub struct BodySource<'a> {
    /// The source from the body's `{` (or `;`) on.
    pub start: &'a str,
    /// What follows the body.
    pub rest: &'a str,
    /// The package's own name, `SrcSpan::NONE` for an anonymous one.
    pub name: SrcSpan,
}

impl<'a> BodySource<'a> {
    /// The source from byte `offset` of the unit on, when that lies in the body.
    // Cost: O(h), h = leaked heredoc regions, as `source_offset`.
    fn at(&self, offset: u32) -> Option<&'a str> {
        let base = crate::parser::primary::source_offset(self.start)?;
        let within = (offset as usize).checked_sub(base)?;
        self.start.get(within..)
    }

    /// The source from the name declared by `body[index]` on: Rakudo points a
    /// duplicate at it. Without a recorded position, the end of the body.
    // Cost: O(s), s = length of the statement's source.
    fn declared_name(&self, body: &[Stmt], index: usize, name: &str) -> &'a str {
        let marker = body[..index].iter().rev().find_map(|stmt| match stmt {
            Stmt::SetLine(_, span) => Some(*span),
            _ => None,
        });
        let Some(statement) = marker
            .filter(|span| span.is_some())
            .and_then(|span| self.at(span.from))
        else {
            return self.rest;
        };
        // The declarator comes first, so `method method` finds its name.
        let declarator = statement.find(char::is_whitespace).unwrap_or(0);
        match statement[declarator..].find(name) {
            Some(at) => {
                let from = declarator + at;
                let private = statement[..from].ends_with('!');
                &statement[from - usize::from(private)..]
            }
            None => statement,
        }
    }

    /// `error`, reported at the source position `place`.
    // Cost: O(1).
    fn placed(error: PError, place: &str) -> PError {
        PError {
            remaining_len: Some(place.len()),
            ..error
        }
    }
}

/// ParametricRoleHOW has no add_meta_method. A custom declarator may
/// supply that operation, and lexical methods never go to the HOW.
// Cost: O(n), n = statements directly in the role body.
pub fn check_role_metamethods(body: &[Stmt], start: &str, custom: bool) -> Result<(), PError> {
    if custom {
        return Ok(());
    }
    for stmt in body {
        let Stmt::MethodDecl {
            name,
            is_my: false,
            is_our: false,
            spans,
            ..
        } = stmt
        else {
            continue;
        };
        if !name.as_str().starts_with('^') {
            continue;
        }
        // The method name span starts immediately after the caret.
        let place = spans.as_ref().and_then(|spans| {
            let base = crate::parser::primary::source_offset(start)?;
            let offset = (spans.name.from as usize).checked_sub(base + 1)?;
            start.get(offset..).filter(|tail| tail.starts_with('^'))
        });
        return Err(PError::comp_adhoc_at(
            "Cannot find method 'add_meta_method' on object of type Perl6::Metamodel::ParametricRoleHOW".into(),
            place.unwrap_or(start),
        ));
    }
    Ok(())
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
    if crate::ast::stub::is_stub_body(body) || !(*is_my || *is_our) {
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

/// `package` has a routine of this name that the `kind` `name` cannot join.
fn already_has(package: &str, kind: &str, name: &str) -> PError {
    refusal(
        "X::Method::Duplicate",
        format!(
            "Package '{package}' already has a {kind} '{name}' (did you mean to declare a multi method?)"
        ),
        &[
            ("method", name),
            ("method-type", kind),
            ("typename", package),
        ],
    )
}

/// Refuse a second only method, submethod or regex of one name in the body of
/// `package`, and a second private method. A role may hold a `multi` beside an
/// only method (`is_role`); a class or grammar may not. A second `my` or `our`
/// method of one name declares a routine of the block again.
// Cost: O(n), n = statements of `body`.
pub fn reject_duplicate_methods(
    package: &str,
    body: &[Stmt],
    is_role: bool,
    source: &BodySource<'_>,
) -> Result<(), PError> {
    let mut taken: HashMap<String, (Claim, &'static str)> = HashMap::new();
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
    for (index, stmt) in body.iter().enumerate() {
        let Some(entry) = method_entry(stmt) else {
            continue;
        };
        if entry.private {
            // A `multi` makes no difference: the second `!p` is refused.
            if !private.insert(entry.name.clone()) {
                let name = &entry.name;
                let error = refusal(
                    "X::Comp::AdHoc",
                    format!("Private method '{name}' already declared in package {package}"),
                    &[],
                );
                let place = source.declared_name(body, index, name);
                return Err(BodySource::placed(error, place));
            }
            continue;
        }
        if entry.claim == Claim::Multi {
            let first = *candidates.entry(entry.name.clone()).or_insert(entry.kind);
            if first != entry.kind && !is_role {
                let place = source.declared_name(body, index, &entry.name);
                let error = already_has(package, entry.kind, &entry.name);
                return Err(BodySource::placed(error, place));
            }
            continue;
        }
        let name = &entry.name;
        if taken.contains_key(name) {
            let place = source.declared_name(body, index, name);
            return Err(BodySource::placed(
                already_has(package, entry.kind, name),
                place,
            ));
        }
        taken.insert(entry.name, (entry.claim, entry.kind));
    }
    if is_role {
        return Ok(());
    }
    let mut mixed: Vec<&String> = candidates
        .keys()
        .filter(|name| matches!(taken.get(*name), Some((Claim::Only, _))))
        .collect();
    mixed.sort();
    match mixed.first() {
        // A `multi submethod` beside a `method` is refused as a second one.
        Some(name) if taken[*name].1 != candidates[*name] => {
            let error = already_has(package, candidates[*name], name);
            let candidate = body.iter().position(|stmt| {
                method_entry(stmt).is_some_and(|entry| {
                    !entry.private && entry.claim != Claim::Only && entry.name == **name
                })
            });
            Err(match candidate {
                Some(index) => BodySource::placed(error, source.declared_name(body, index, name)),
                None => error,
            })
        }
        Some(name) => {
            let error = refusal(
                "X::Comp::AdHoc",
                format!(
                    "Cannot have a multi candidate for '{name}' when an only method is also in the package '{package}'"
                ),
                &[],
            );
            // The package's name stands before the body.
            let place = crate::parser::primary::source_offset(source.start)
                .filter(|_| source.name.is_some())
                .and_then(|start| start.checked_sub(source.name.from as usize))
                .map_or(source.rest.len(), |before| source.start.len() + before);
            Err(PError {
                remaining_len: Some(place),
                ..error
            })
        }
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
