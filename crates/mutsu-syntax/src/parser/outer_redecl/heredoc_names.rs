//! The names of the heredoc body checks (`heredoc`): what a body uses, and what
//! a scope declares besides its variables.
//!
//! A key is the name with its sigil (`$x`, `&f`, `&infix:<±>`), and the bare
//! name for a type, a package, a constant or a sigilless variable.

use super::{Ctx, decl_key, ref_key};
use crate::ast::{Expr, Stmt, SubScope};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_regex_node};
use crate::regex_tree::RegexNode;
use std::collections::{HashMap, HashSet};

/// How a scope declares a name.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Known {
    /// Only in the scope.
    Lexical,
    /// In the package around it as well, where code outside finds it.
    ThroughPackage,
}

pub(super) type DeclaredNames = HashMap<String, Known>;

/// A name a heredoc body uses.
pub(super) struct NameUse {
    pub(super) key: String,
    /// The routine a bare word calls when it names nothing else.
    pub(super) routine: Option<String>,
    /// The name as an error shows it.
    pub(super) shown: String,
}

impl NameUse {
    /// The keys the name may stand for.
    // Cost: O(1).
    pub(super) fn keys(&self) -> impl Iterator<Item = &str> {
        std::iter::once(self.key.as_str()).chain(self.routine.as_deref())
    }
}

/// A placeholder parameter a heredoc body uses.
pub(super) struct BodyPlaceholder {
    pub(super) name: String,
    /// Whether it is in a `{ ... }` of the text.
    pub(super) nested: bool,
}

/// The names a heredoc body uses, in order, without repeats.
#[derive(Default)]
pub(super) struct BodyNames {
    uses: Vec<NameUse>,
    placeholders: Vec<BodyPlaceholder>,
    /// What the body declares itself, by key.
    own: HashSet<String>,
    /// How many `{ ... }` of the text are around.
    blocks: usize,
    /// How many closures with parameters of their own are around.
    closures: usize,
}

impl BodyNames {
    /// Reads the body `body`.
    // Cost: O(n), n = size of its tree.
    pub(super) fn read(&mut self, body: &Expr) {
        self.visit_expr(body);
    }

    /// Reads the body `text`; one that does not parse uses nothing.
    // Cost: O(n), n = length of the text.
    pub(super) fn read_text(&mut self, text: &str) {
        if let Ok(body) = crate::parser::interpolate_heredoc_content(text) {
            self.visit_expr(&body);
        }
    }

    /// What the body uses of the code around it.
    // Cost: O(k), k = names.
    pub(super) fn finish(mut self) -> (Vec<NameUse>, Vec<BodyPlaceholder>) {
        let own = &self.own;
        self.uses
            .retain(|name| !name.keys().any(|k| own.contains(k)));
        (self.uses, self.placeholders)
    }

    // Cost: O(k), k = names so far.
    fn add(&mut self, key: String, routine: Option<String>, shown: String) {
        if !self.uses.iter().any(|u| u.shown == shown) {
            self.uses.push(NameUse {
                key,
                routine,
                shown,
            });
        }
    }

    /// The package `name` is looked up in, if it says one.
    // Cost: O(|name|).
    fn add_package(&mut self, name: &str) -> bool {
        let Some((package, _)) = name.split_once("::") else {
            return false;
        };
        if !package.is_empty() {
            self.add(package.to_string(), None, package.to_string());
        }
        true
    }

    // Cost: O(|name|).
    fn add_variable(&mut self, sigil: char, name: &str) {
        let slurpy = name == "_" && sigil != '$';
        if slurpy || name.starts_with('^') || name.starts_with(':') && !name.starts_with("::") {
            if self.closures == 0 {
                self.placeholders.push(BodyPlaceholder {
                    name: format!("{sigil}{name}"),
                    nested: self.blocks > 0,
                });
            }
        } else if let Some(key) = ref_key(sigil, name) {
            self.add(key.clone(), None, key);
        } else if name.starts_with(char::is_alphabetic) {
            self.add_package(name);
        }
    }

    /// The routine `name`, shown with its `&` if it is written so or is an
    /// operator.
    // Cost: O(|name|).
    fn add_routine(&mut self, name: &str, sigil: bool) {
        let operator = is_operator(name);
        if name.starts_with("__") || !operator && self.add_package(name) {
            return;
        }
        let key = format!("&{name}");
        let shown = match sigil || operator && !name.starts_with("circumfix:") {
            true => key.clone(),
            false => name.to_string(),
        };
        self.add(key, None, shown);
    }
}

/// Whether `name` is that of an operator (`infix:<±>`).
// Cost: O(|name|).
fn is_operator(name: &str) -> bool {
    name.split_once(":<").is_some_and(|(category, _)| {
        matches!(
            category,
            "infix" | "prefix" | "postfix" | "circumfix" | "postcircumfix" | "term"
        )
    })
}

impl<'ast> Visit<'ast> for BodyNames {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            // A heredoc in the body binds where the body does.
            Expr::HeredocInterpolation(text, _, None) => self.read_text(text),
            Expr::AnonSub { .. }
            | Expr::AnonSubParams { .. }
            | Expr::Lambda { .. }
            | Expr::Block(_) => {
                self.closures += 1;
                walk_expr(self, expr);
                self.closures -= 1;
            }
            Expr::DoStmt(_) | Expr::DoBlock { .. } => {
                self.blocks += 1;
                walk_expr(self, expr);
                self.blocks -= 1;
            }
            _ => walk_expr(self, expr),
        }
    }

    fn visit_regex_node(&mut self, node: &'ast RegexNode) {
        if let RegexNode::Interpolation { name, .. } = node {
            self.add_variable('$', name);
        }
        walk_regex_node(self, node);
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        match kind {
            NameKind::Var => self.add_variable('$', name),
            NameKind::ArrayVar => self.add_variable('@', name),
            NameKind::HashVar => self.add_variable('%', name),
            NameKind::AssignTarget => {
                if let Some(key) = decl_key(name) {
                    self.add(key.clone(), None, key);
                }
            }
            NameKind::CodeVar => self.add_routine(name, true),
            NameKind::Call | NameKind::UserRoutineCall => self.add_routine(name, false),
            NameKind::Operator => self.add_routine(&format!("infix:<{name}>"), true),
            NameKind::Term | NameKind::Type => {
                let end = name.find([':', '[', '(']).unwrap_or(name.len());
                let word = &name[..end];
                if word.starts_with(char::is_alphabetic) {
                    let routine =
                        (kind == NameKind::Term && end == name.len()).then(|| format!("&{word}"));
                    self.add(word.to_string(), routine, word.to_string());
                }
            }
            NameKind::VarDecl | NameKind::Param | NameKind::BlockParam => {
                self.own.extend(decl_key(name));
                self.own.insert(name.trim_start_matches('\\').to_string());
            }
            NameKind::Decl | NameKind::SubDecl => {
                self.own.insert(format!("&{name}"));
                self.own.insert(name.to_string());
            }
            _ => {}
        }
    }
}

impl Ctx {
    /// Records that the innermost scope declares `name`, which has its sigil,
    /// or a `\` or nothing for a bare name.
    // Cost: O(|name|).
    pub(super) fn note_name(&mut self, name: &str, through_package: bool) {
        let key = name.trim_start_matches('\\');
        if key.starts_with("__") || !is_operator(key.trim_start_matches('&')) && key.contains("::")
        {
            return;
        }
        let known = match through_package {
            true => Known::ThroughPackage,
            false => Known::Lexical,
        };
        if let Some(scope) = self.scopes.last_mut() {
            scope.names.insert(key.to_string(), known);
        }
    }

    /// Records the routine, type, constant or `&` variable `stmt` declares.
    // Cost: O(|names|).
    pub(super) fn note_declared_names(&mut self, stmt: &Stmt) {
        match stmt {
            Stmt::SubDecl {
                scope: SubScope::Anon,
                ..
            } => {}
            Stmt::SubDecl {
                name,
                name_expr: None,
                ..
            }
            | Stmt::ProtoDecl {
                name,
                is_method: false,
                ..
            }
            | Stmt::MethodDecl {
                name, is_my: true, ..
            }
            | Stmt::TokenDecl {
                name, is_my: true, ..
            }
            | Stmt::RuleDecl {
                name, is_my: true, ..
            } => self.note_name(&format!("&{}", name.as_str()), false),
            Stmt::ClassDecl {
                name, is_lexical, ..
            }
            | Stmt::RoleDecl {
                name, is_lexical, ..
            } => self.note_name(name.as_str(), !*is_lexical),
            Stmt::Package {
                name, is_my: my, ..
            }
            | Stmt::SubsetDecl {
                name, is_my: my, ..
            } => self.note_name(name.as_str(), !*my),
            Stmt::EnumDecl {
                name,
                variants,
                is_my,
                ..
            } => {
                self.note_name(name.as_str(), !*is_my);
                for (key, _) in variants.iter() {
                    self.note_name(key, !*is_my);
                }
            }
            _ => {}
        }
    }
}
