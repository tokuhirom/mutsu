//! The CHECK-time refutation of an EVAL'd unit (#19985).

use crate::ast::Stmt;
use crate::value::{RuntimeError, Value, ValueView};

use super::Interpreter;

impl Interpreter {
    /// [`Self::check_static_refutations`] for an EVAL'd unit (#19985): a
    /// call rakudo's optimizer refutes is the unit's compile error, and
    /// nothing in it runs. `source` is the EVAL'd text the statement spans
    /// index; a lowered `RakuAST::Node` has none to point into, and is left to
    /// the run-time check, as is a unit with a BEGIN or CHECK phaser, whose
    /// verdict rakudo reports after them.
    // Cost: as `check_static_refutations`, plus O(s), s = top-level
    // statements.
    pub(crate) fn check_eval_static_refutations(
        &mut self,
        stmts: &[Stmt],
        source: Option<&str>,
    ) -> Result<(), RuntimeError> {
        let check_phase = stmts.iter().any(|stmt| {
            matches!(
                stmt,
                Stmt::Phaser {
                    kind: crate::ast::PhaserKind::Begin | crate::ast::PhaserKind::Check,
                    ..
                }
            )
        });
        let Some(source) = source.filter(|_| !check_phase) else {
            return Ok(());
        };
        self.check_static_refutations(stmts, source)
    }

    /// The CHECK-time errors of `err` (its refutations, an
    /// `X::Undeclared::Symbols`) name the unit they are in, as its own `$?FILE`
    /// spells it: `EVAL_0`. rakudo's parse errors name the unit joined onto
    /// `$*CWD`, its CHECK-time ones do not. For `X::Comp.gist` and `.filename`
    /// (#19994).
    // Cost: O(e), e = errors in `err`.
    pub(crate) fn name_check_time_unit(&self, err: RuntimeError) -> RuntimeError {
        let Some(file) = self.env.get("?FILE").cloned() else {
            return err;
        };
        let name = |exception: &Value| {
            let instance = match exception.view() {
                ValueView::Mixin(inner, _) => inner.as_ref().clone(),
                _ => exception.clone(),
            };
            if let ValueView::Instance { attributes, .. } = instance.view() {
                attributes.insert_if_absent("filename".to_string(), file.clone());
            }
        };
        let Some(exception) = err.exception.as_deref() else {
            return err;
        };
        // A group (`report::grouped`) has no file of its own: each refutation
        // is its panic or one of its sorrows.
        match exception.view() {
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } if class_name.as_str() == "X::Comp::Group" => {
                let map = attributes.as_map();
                let sorrows = map
                    .get("sorrows")
                    .map(crate::value::to_list::value_to_list)
                    .unwrap_or_default();
                for one in map.get("panic").into_iter().chain(sorrows.iter()) {
                    name(&one.deref_container());
                }
            }
            _ => name(exception),
        }
        err
    }
}
