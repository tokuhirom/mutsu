//! Whether a routine written without a signature takes arguments through its
//! body: `@_`, `%_` or a placeholder.

use crate::ast::Stmt;
use crate::ast_visit::{NameKind, Visit};

#[derive(Default)]
struct UsesArguments(bool);

impl<'ast> Visit<'ast> for UsesArguments {
    fn visit_name(&mut self, name: &str, kind: NameKind) {
        self.0 |= match kind {
            NameKind::ArrayVar | NameKind::HashVar => name == "_" || is_placeholder(name),
            // Text that is parsed later may name any of them.
            NameKind::Source | NameKind::Regex | NameKind::Symbolic => {
                name.contains(['_', '^', ':'])
            }
            _ => matches!(name, "@_" | "%_") || is_placeholder(name),
        };
    }
}

/// Whether `name` is spelled as a placeholder, with or without its sigil.
// Cost: O(1).
fn is_placeholder(name: &str) -> bool {
    let bare = name.strip_prefix(['$', '@', '%', '&']).unwrap_or(name);
    let mut chars = bare.chars();
    matches!(chars.next(), Some('^' | ':')) && chars.next().is_some_and(char::is_alphabetic)
}

/// Whether anything in `body` may read the arguments of the routine it
/// belongs to. A block nested in it counts too, although its `@_` is its own.
// Cost: O(n), n = size of `body`.
pub(super) fn uses_arguments(body: &[Stmt]) -> bool {
    let mut uses = UsesArguments::default();
    uses.visit_stmts(body);
    uses.0
}
