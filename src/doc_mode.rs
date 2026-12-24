//! `--doc`: the program with its `DOC` phasers and a last `INIT` that renders
//! `$=pod` with `Pod::To::Text` (or the renderer named by `--doc=NAME`), as
//! rakudo's `add-INIT-phaser-for-doc-handling` does.

use crate::ast::Stmt;
use crate::ast_visit::{VisitMut, walk_stmt_mut};
use crate::value::RuntimeError;

/// Makes every `DOC` phaser the phaser it holds.
struct RunDocPhasers;

impl VisitMut for RunDocPhasers {
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        if let Stmt::DocPhaser(phaser) = stmt {
            *stmt = std::mem::replace(phaser.as_mut(), Stmt::Block(Vec::new()));
        }
        walk_stmt_mut(self, stmt);
    }
}

/// The module `--doc=renderer` names: `Text` is `Pod::To::Text`, and a name of
/// several parts is the module itself.
// Cost: O(n), n = length of the name.
fn renderer_module(renderer: &str) -> String {
    if crate::qualified::is_qualified_str(renderer) {
        renderer.to_string()
    } else {
        crate::qualified::qualified_text("Pod::To", renderer).to_string()
    }
}

/// Turn the statements of a program into those that `--doc=renderer` runs.
// Cost: O(n), n = size of the program.
pub(crate) fn render_instead(stmts: &mut Vec<Stmt>, renderer: &str) -> Result<(), RuntimeError> {
    RunDocPhasers.visit_stmts_mut(stmts);
    let module = renderer_module(renderer);
    let (phaser, _) = crate::parser::parse_fragment(&format!(
        "INIT {{ use {module}; say {module}.render($=pod); exit }}"
    ))
    .map_err(RuntimeError::from)?;
    stmts.extend(phaser);
    Ok(())
}
