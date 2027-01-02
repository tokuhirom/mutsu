//! The package that the head of a qualified name (`P` of `$P::q`) means in the
//! scope that wrote it (`CompiledCode::written_packages`, #24689).

use super::*;
use crate::ast_visit::Visit;
use crate::opcode::NamedPackage;
use crate::opcode::{CompiledCode, OpCode};

/// Collect the terms a package installs, including those in nested
/// packages. A lexical nested package is only visible inside its owner.
// Cost: O(n + k), n = declarations in package bodies, k = qualified name lengths.
pub(super) fn package_constants(decl: &Stmt) -> Vec<Symbol> {
    #[derive(Default)]
    struct Members {
        owner: Option<Symbol>,
        terms: Vec<Symbol>,
    }
    impl<'ast> Visit<'ast> for Members {
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            if let Stmt::VarDecl {
                name,
                is_our: true,
                constant: Some(_),
                ..
            } = stmt
                && let Some(owner) = self.owner
                && !name.starts_with(['$', '@', '%', '&'])
            {
                self.terms
                    .push(crate::qualified::qualified(owner, Symbol::intern(name)));
                return;
            }
            let Some(decl) = crate::ast::package_header::declaration(stmt) else {
                return;
            };
            let (name, body, lexical) = match decl {
                Stmt::Package {
                    name, body, is_my, ..
                } => (*name, body, *is_my),
                Stmt::ClassDecl {
                    name,
                    body,
                    is_lexical,
                    ..
                }
                | Stmt::RoleDecl {
                    name,
                    body,
                    is_lexical,
                    ..
                } => (*name, body, *is_lexical),
                _ => return,
            };
            let owner = match self.owner {
                Some(_) if lexical => return,
                Some(outer) => crate::qualified::qualified(outer, name),
                None => name,
            };
            let saved = self.owner.replace(owner);
            self.visit_stmts(body);
            self.owner = saved;
        }
    }
    let mut members = Members::default();
    members.visit_stmt(decl);
    members.terms
}

impl Compiler {
    /// A parenthesized call of a package term applies the value, even
    /// beside an our sub of that name. An inner package hides the outer one.
    // Cost: O(d * k), d = scope depth, k = length of the name.
    pub(super) fn calls_package_constant(&self, name: Symbol) -> bool {
        let Some((head, _)) = name.as_str().split_once("::") else {
            return false;
        };
        for frame in self
            .local_scopes
            .iter()
            .rev()
            .chain(self.enclosing_scopes.iter().rev())
            .chain(self.declaring_scopes.iter().rev())
        {
            if frame.names_package_constant(name) {
                return true;
            }
            if frame.names_type(head) {
                return false;
            }
        }
        false
    }

    /// The packages that scopes around this frame declare and qualified names
    /// of `code`, this frame's finished chunk, start with. A `P` that the frame
    /// declares itself is left to the env, which has it when the name is read.
    // Cost: O(c + q * (s + o)), c = the chunk's constants and closures, q = the
    // qualified names of both, s = scope frames, o = ops of the chunk.
    pub(super) fn written_packages(&self, code: &CompiledCode) -> Vec<(Symbol, Symbol)> {
        if self.enclosing_scopes.is_empty() && self.declaring_scopes.is_empty() {
            return Vec::new();
        }
        let mut found: Vec<(Symbol, Symbol)> = Vec::new();
        for constant in &code.constants {
            // The compiler named the variable already: what an `EVAL` or a
            // recompile of the body as a loop needs to know of its head.
            if let Some((head, full)) = constant.as_str().and_then(pinned_head) {
                if !found.iter().any(|(seen, _)| *seen == head) {
                    found.push((head, full));
                }
                continue;
            }
            let Some(head) = constant.as_str().and_then(qualifier_head) else {
                continue;
            };
            let head_sym = Symbol::intern(head);
            if found.iter().any(|(seen, _)| *seen == head_sym)
                || self.class_body_types.contains_key(head)
                || self
                    .local_scopes
                    .iter()
                    .any(|frame| frame.type_in_scope(head).is_some())
                || declares_package(code, head)
            {
                continue;
            }
            let full = self
                .enclosing_scopes
                .iter()
                .rev()
                .chain(self.declaring_scopes.iter().rev())
                .find(|frame| frame.type_in_scope(head).is_some())
                .and_then(|frame| {
                    frame
                        .package_named(head)
                        .or_else(|| frame.declared_type(head))
                });
            if let Some(full) = full {
                found.push((head_sym, Symbol::intern(full)));
            }
        }
        // A block that `map` or `grep` inlines runs as part of this code.
        for &(head, full) in code
            .closure_compiled_codes
            .iter()
            .filter(|closure| !closure.is_routine)
            .flat_map(|closure| &closure.written_packages)
        {
            if !found.iter().any(|(seen, _)| *seen == head)
                && !declares_package(code, head.as_str())
            {
                found.push((head, full));
            }
        }
        found
    }

    /// The constant that names the variable `name` in an operation on it
    /// ([`Self::written_lexical_var`]).
    // Cost: as `written_lexical_var`.
    pub(super) fn variable_name_constant(&mut self, name: &str) -> u32 {
        let key = self
            .written_lexical_var(name)
            .unwrap_or_else(|| name.to_string());
        self.code.add_constant(Value::str(key))
    }

    /// The types and packages the scopes around this code declare, as far as
    /// their full names are known (`EvalScope::packages`).
    // Cost: O(n log n), n = the types and packages of the scopes.
    pub(super) fn packages_here(&self) -> Vec<NamedPackage> {
        let mut found: std::collections::BTreeMap<&str, Option<NamedPackage>> = Default::default();
        // The types of the class body around this code are looked up through
        // the class, and hide those of the scopes outside.
        for name in self.class_body_types.keys() {
            found.insert(name, None);
        }
        for frame in self
            .local_scopes
            .iter()
            .rev()
            .chain(self.enclosing_scopes.iter().rev())
            .chain(self.declaring_scopes.iter().rev())
        {
            for name in frame.package_names() {
                found.entry(name).or_insert_with(|| {
                    let ty = frame
                        .declared_type(name)
                        .or_else(|| frame.type_in_scope(name).flatten());
                    Some(NamedPackage {
                        name: name.to_string(),
                        full: ty.or_else(|| frame.package_named(name))?.to_string(),
                        is_type: ty.is_some(),
                    })
                });
            }
        }
        found.into_values().flatten().collect()
    }

    /// The key of the package variable `name` (`P::q`, `@P::a`) whose head is
    /// a lexical package or class where it is written (`P\0<id>::q`), or one
    /// of the package around it (`M::P::q`). The spelling alone is the key of
    /// a global `P`'s `q` (#24689), and the answer is `None` for it.
    // Cost: O(n) for a name whose head no scope declares, plus O(s), n =
    // length of the name, s = scope frames.
    pub(super) fn written_lexical_var(&self, name: &str) -> Option<String> {
        let form = if name.starts_with('&') {
            super::class_body_types::Written::Code
        } else {
            super::class_body_types::Written::Variable
        };
        self.class_body_symbol(name, form)
            .or_else(|| self.written_under_head(name, qualifier_head(name)?))
    }

    /// The constant that names the stash `P::` or `P::I::`: that of the
    /// package `P` means where the code is written.
    // Cost: as `written_lexical_var`.
    pub(super) fn stash_name_constant(&mut self, stash: &str) -> u32 {
        // `UNIT::EXPORT::DEFAULT::` is the unit's own `EXPORT::DEFAULT::`.
        let stash = stash
            .strip_prefix("UNIT::")
            .filter(|rest| rest.starts_with("EXPORT::"))
            .unwrap_or(stash);
        let written = stash
            .strip_suffix("::")
            .and_then(|package| match package.split_once("::") {
                Some(_) => qualifier_head(package),
                None => is_package_head(package).then_some(package),
            })
            .and_then(|head| {
                // A type of the class body around the code (`E::.keys` in a
                // method of the class that declares `enum E`).
                // Where its name is not known here, the spelling stands and
                // the binding the code sees tells.
                match self.class_body_type(head) {
                    Some(full) => full.map(|full| format!("{full}{}", &stash[head.len()..])),
                    None => self.written_under_head(stash, head),
                }
            });
        let name = written.unwrap_or_else(|| stash.to_string());
        self.code.add_constant(Value::str(name))
    }

    /// `name` with its first part `head` replaced by the full name of the
    /// package it means here; `None` where that is the spelling.
    // Cost: O(n + s), n = length of the name, s = scope frames.
    fn written_under_head(&self, name: &str, head: &str) -> Option<String> {
        let frame = self
            .local_scopes
            .iter()
            .rev()
            .chain(self.enclosing_scopes.iter().rev())
            .chain(self.declaring_scopes.iter().rev())
            .find(|frame| frame.type_in_scope(head).is_some())?;
        let full = frame
            .package_named(head)
            .or_else(|| frame.declared_type(head))?;
        (full != head).then(|| {
            let start = name.find(head).unwrap_or(0);
            [&name[..start], full, &name[start + head.len()..]].concat()
        })
    }
}

/// `P` and its full name `M::P\0<id>` in the key `$M::P\0<id>::I::q` of a
/// variable.
// Cost: O(n), n = length of the text.
fn pinned_head(text: &str) -> Option<(Symbol, Symbol)> {
    let id = text.find('\u{0}')?;
    let end = id + text[id..].find("::")?;
    let full = text[..end].trim_start_matches(['$', '@', '%', '&']);
    let (_, last) = full.rsplit_once("::").unwrap_or(("", full));
    let (head, digits) = last.split_once('\u{0}')?;
    (!head.is_empty() && !digits.is_empty() && digits.bytes().all(|b| b.is_ascii_digit()))
        .then(|| (Symbol::intern(head), Symbol::intern(full)))
}

/// `P` of the name `$P::q`, with or without a sigil. A string of the program
/// that looks like one gives a head nothing asks for.
// Cost: O(n), n = length of the text.
pub(super) fn qualifier_head(text: &str) -> Option<&str> {
    let (head, member) = text.split_once("::")?;
    let head = head.strip_prefix(['$', '@', '%', '&']).unwrap_or(head);
    (!member.is_empty() && is_package_head(head)).then_some(head)
}

/// Whether `head` can name a package: an identifier, and no pseudo-package.
// Cost: O(n), n = length of the text.
fn is_package_head(head: &str) -> bool {
    head.starts_with(|c: char| c.is_alphabetic() || c == '_')
        && head
            .chars()
            .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''))
        && !crate::compile_shared::is_pseudo_package_name(head)
}

/// Whether a block of `code` declares a package or a lexical class `head`.
// Cost: O(o), o = ops of the chunk.
fn declares_package(code: &CompiledCode, head: &str) -> bool {
    let spelled = |name: &str| name.split('\u{0}').next() == Some(head);
    code.ops.iter().any(|op| match op {
        OpCode::RegisterPackage { name_idx } | OpCode::RegisterPackageMy { name_idx } => code
            .constants[*name_idx as usize]
            .as_str()
            .is_some_and(spelled),
        _ => false,
    }) || code
        .class_decl_plans
        .iter()
        .any(|plan| plan.name.as_str() == head)
}
