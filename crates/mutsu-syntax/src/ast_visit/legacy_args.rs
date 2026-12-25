//! Whether a routine body writes the legacy argument variables `@_` / `%_`.

use super::{NameKind, Visit, walk_stmts};
use crate::ast::Stmt;

/// Collects whether any sigiled `@_`/`%_` write target occurs in a subtree.
#[derive(Default)]
struct LegacyArgScan {
    written: bool,
}

impl<'ast> Visit<'ast> for LegacyArgScan {
    fn visit_name(&mut self, name: &str, kind: NameKind) {
        match (name, kind) {
            // A write, `temp` or declaration names the variable with its sigil.
            (
                "@_" | "%_",
                NameKind::VarDecl | NameKind::AssignTarget | NameKind::TempTarget | NameKind::Param,
            ) => self.written = true,
            _ => {}
        }
    }
}

/// Whether `body` assigns, `temp`s or declares a sigiled `@_` / `%_`
/// (a `name: "@_"` field: a variable declaration, an assignment target, a
/// `temp`/`let` target or a parameter), nested blocks and routines included.
// Cost: O(n), n = size of the body's subtree.
pub fn legacy_arg_writes(body: &[Stmt]) -> bool {
    scan(body).written
}

fn scan(body: &[Stmt]) -> LegacyArgScan {
    let mut scan = LegacyArgScan::default();
    walk_stmts(&mut scan, body);
    scan
}

#[cfg(test)]
mod tests {
    use super::*;

    fn body(src: &str) -> Vec<Stmt> {
        crate::parser::parse_program(src).expect("parse").0
    }

    #[test]
    fn writes_need_a_sigiled_target() {
        assert!(legacy_arg_writes(&body("@_ = 1, 2")));
        assert!(legacy_arg_writes(&body("my %_ = a => 1")));
        assert!(legacy_arg_writes(&body("temp @_ = 3")));
        assert!(!legacy_arg_writes(&body("say @_")));
    }
}
