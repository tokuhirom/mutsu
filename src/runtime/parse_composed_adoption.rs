//! The unit's adoption of a package the parse composed when it closed it
//! (ADR-19959 §2.2).
//!
//! The parse-time compose compiled the package's methods on their own,
//! outside every scope of the unit: a method there resolves an operator or a
//! routine the enclosing block declares by name only, and misses it (a
//! block's `sub infix:«>»`, #20165). The unit's own compile compiled the same
//! methods in place, in the block's scope. Adopting the package, the unit
//! installs those bodies into the package's methods. The methods keep their
//! identity (the routine cells a slang's action worked on); only their code is
//! the unit's.

use super::*;

impl Interpreter {
    /// Install into the methods of `class`, a package the parse composed,
    /// the bodies the unit's compile compiled for its declaration
    /// (`method_decls`, keyed into `compiled_fns`). A method is matched by
    /// name and signature; one the unit compiled no body for keeps its own.
    /// Whether any body was installed.
    // Cost: O(d * m), d = the declaration's methods, m = the candidates of a
    // method name (one unless it is a `multi`).
    pub(crate) fn adopt_unit_compiled_methods(
        &mut self,
        class: &str,
        method_decls: &[crate::opcode::CompiledMethodDecl],
        compiled_fns: &crate::opcode::CompiledFns,
    ) -> bool {
        let compiled: Vec<(Symbol, std::sync::Arc<crate::opcode::CompiledFunction>)> = method_decls
            .iter()
            .filter(|decl| decl.name_expr.is_none())
            .filter_map(|decl| {
                let key = decl.compiled_routine_key?;
                Some((decl.name, std::sync::Arc::clone(compiled_fns.get(&key)?)))
            })
            .collect();
        if compiled.is_empty() {
            return false;
        }
        let owner = Symbol::intern(class);
        let mut installed = false;
        let mut registry = self.registry_mut();
        for (name, function) in &compiled {
            let Some(defs) = registry.user_methods_mut(owner, *name) else {
                continue;
            };
            // The candidate the composed declaration registered with this
            // signature (a `multi` has several).
            for def in defs.iter_mut().filter(|def| {
                def.role_origin.is_none()
                    && format!("{:?}", function.param_defs) == format!("{:?}", def.param_defs)
            }) {
                def.compiled_code = Some(std::sync::Arc::clone(&function.code));
                def.compiled_fns = function.compiled_fns.clone();
                installed = true;
            }
        }
        installed
    }
}
