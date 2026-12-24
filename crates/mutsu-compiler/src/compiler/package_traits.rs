//! Compile package trait arguments through the ordinary expression pipeline.

use super::*;

impl Compiler {
    /// `also is TRAIT;` among the statements of a `unit module M;`: the trait
    /// is applied to `M` where the statement stands, after the `use`s and the
    /// `trait_mod:<is>` candidates in front of it.
    // Cost: O(a), a = size of the trait's argument.
    pub(super) fn compile_unit_package_also(&mut self, stmt: &Stmt) {
        if let Some(applied) = crate::parser::stmt_also_is(stmt) {
            let package = Value::str(self.current_package.clone());
            let package_idx = self.code.add_constant(package);
            self.emit_package_traits(Some(package_idx), &[applied]);
        }
    }

    pub(super) fn emit_package_traits(
        &mut self,
        package_idx: Option<u32>,
        traits: &[(String, Option<Expr>)],
    ) {
        for (name, argument) in traits {
            match argument {
                Some(argument) => self.compile_expr(argument),
                None => {
                    self.code.emit(OpCode::LoadTrue);
                }
            }
            let trait_idx = self.code.add_constant(Value::str(name.clone()));
            self.code.emit(OpCode::ApplyPackageTrait {
                package_idx,
                trait_idx,
                explicit_argument: argument.is_some(),
            });
        }
    }
}
