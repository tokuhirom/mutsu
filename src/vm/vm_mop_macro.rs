//! ADR-22082: the `MopMacro` op, which answers a MOP macro (`.WHAT`, `.HOW`,
//! `.WHO`, `.WHERE`, `.REPR`, `.DEFINITE`) written as a plain identifier call.
//!
//! Rakudo compiles each of these to a primitive op on the value
//! (`RakuAST::Call::Method.IMPL-SPECIAL-OP`), so the call neither reaches a
//! method the receiver declares (`class C { method WHAT { ... } }` still gives
//! `C.new.WHAT` as `(C)`) nor autothreads a `Junction` (`any(1, 2).WHAT` is
//! `(Junction)`). Every other spelling of the call (quoted, dynamic, hyper,
//! qualified, `.^find_method`) is ordinary dispatch and reaches `Mu`'s rows.

use super::*;
use crate::opcode::MopMacroKind;

impl Interpreter {
    /// The answer of the MOP macro `kind` on `target`. `code` is the running
    /// code, which a pseudo-package's `.WHO` reads its locals from.
    // Cost: O(1) for the receiver tests, then the answer function's own cost
    // (`dispatch_what`, `dispatch_how`, ...); a Proxy adds its FETCH.
    pub(crate) fn mop_macro_answer(
        &mut self,
        code: Option<&CompiledCode>,
        target: Value,
        kind: MopMacroKind,
    ) -> Result<Value, RuntimeError> {
        // A macro describes the value a container or a Proxy holds.
        let target = if target.is_container_ref() && !target.is_proxy_value() {
            target.deref_container()
        } else {
            target
        };
        // A `.VAR` view of a Proxy (`$p.VAR.WHAT`) is the container itself.
        let target = if matches!(
            target.view(),
            ValueView::Proxy {
                decontainerized: true,
                ..
            }
        ) {
            target
        } else {
            self.auto_fetch_proxy(&target)?
        };
        // A routine or an aggregate that `does` composed roles onto is seen
        // through every holder (ADR-11827, ADR-20967).
        let target = Self::composed_current_view(&target).unwrap_or(target);
        // A raw VM collection (`nqp::list()`, a `BOOT*` type object) and an
        // `IterationBuffer` view answer the meta questions themselves.
        if let Some(answer) = Self::vm_collection_method(&target, kind.name()) {
            return answer;
        }
        match kind {
            MopMacroKind::What => {
                // `$*LANG.WHAT` is the grammar handle a slang mixin records
                // (ADR-0026).
                if let ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                } = target.view()
                    && class_name.as_str() == crate::parser::COMP_LANG_CLASS
                    && let Some(answer) = self.dispatch_slang_comp_lang_method(
                        &class_name.resolve(),
                        "WHAT",
                        &[],
                        attributes
                            .as_map()
                            .get(crate::parser::LANG_ACTIVATIONS_ATTR),
                    )
                {
                    return answer;
                }
                self.dispatch_what(&target, Vec::new())
            }
            MopMacroKind::How => self.dispatch_how(&target, &[]),
            MopMacroKind::Who => match target.view() {
                // A pseudo-package's stash lists the scope the call is made in.
                ValueView::Package(name) if Self::is_pseudo_package_name(name.as_str()) => {
                    Ok(self.build_pseudo_stash(code, &name.resolve()))
                }
                _ => self.dispatch_who(&target),
            },
            MopMacroKind::Where => {
                // A NativeCall handle reports the address of its storage.
                if let Some(address) = self.try_native_handle_repr_where(&target, "WHERE") {
                    return Ok(address);
                }
                crate::builtins::method_table::identity_where(&target, &[])
                    .unwrap_or_else(|| Ok(Value::NIL))
            }
            MopMacroKind::Repr => Ok(self.mu_repr_late(&target)),
            MopMacroKind::Definite => Ok(Value::truth(crate::runtime::value_is_definite(
                &target,
            ))),
        }
    }
}
