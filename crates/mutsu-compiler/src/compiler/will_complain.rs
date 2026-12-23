//! `will complain BLOCK` on a declaration ([`crate::ast::will_complain`]): the
//! declaration compiles without the clause, and the block is handed to the
//! runtime as a trait of the variable or type.

use super::*;
use crate::ast::will_complain::COMPLAIN;

impl Compiler {
    /// Compile the declaration `bare` and file `block` as its complaint.
    // Cost: O(n), n = size of the declaration and the block.
    pub(super) fn compile_complaining_decl(&mut self, bare: &Stmt, block: &Expr) {
        match bare {
            // The initializer is checked against the declaration too, so the
            // complaint is filed first, marked as the coming declaration's
            // own; a declaration that does not take it over (a destructured
            // one) is followed by a second filing.
            Stmt::VarDecl { name, .. } => {
                self.emit_var_complaint(name, block, true);
                self.compile_stmt(bare);
                self.emit_var_complaint(name, block, false);
            }
            Stmt::SubsetDecl { name, .. }
            | Stmt::ClassDecl { name, .. }
            | Stmt::EnumDecl { name, .. } => {
                self.compile_stmt(bare);
                if !name.as_str().is_empty() {
                    self.compile_expr(&Expr::BareWord(name.resolve().to_string()));
                    self.emit_type_complaint(block);
                    self.code.emit(OpCode::Pop);
                }
            }
            _ => self.compile_stmt(bare),
        }
    }

    /// [`Self::compile_complaining_decl`] for a declaration whose value is
    /// used: it stays on the stack.
    // Cost: O(n), n = size of the declaration and the block.
    pub(super) fn compile_complaining_decl_value(&mut self, bare: &Stmt, block: &Expr) {
        let bare_value = Expr::DoStmt(Box::new(bare.clone()));
        match bare {
            Stmt::VarDecl { name, .. } => {
                self.emit_var_complaint(name, block, true);
                self.compile_expr(&bare_value);
                self.emit_var_complaint(name, block, false);
            }
            _ => {
                self.compile_expr(&bare_value);
                self.emit_type_complaint(block);
            }
        }
    }

    /// File `block` for the variable `name`; `ahead` of its declaration it goes
    /// in an array, by which the declaration knows it for its own and keeps it.
    // Cost: O(n), n = size of the block.
    fn emit_var_complaint(&mut self, name: &str, block: &Expr, ahead: bool) {
        if ahead {
            let own = Expr::ArrayLiteral(vec![block.clone()]);
            self.with_escape(true, |c| c.compile_expr(&own));
        } else {
            self.with_escape(true, |c| c.compile_expr(block));
        }
        let name_idx = self.code.add_constant(Value::str(name.to_string()));
        let trait_name_idx = self
            .code
            .add_constant(Value::str(format!("will {COMPLAIN}")));
        self.code.emit(OpCode::ApplyVarTrait {
            name_idx,
            trait_name_idx,
            has_arg: true,
            slot: None,
            raw_init: false,
            scope: crate::opcode::VarDeclScope::of(false, false),
        });
    }

    /// File `block` for the type object on top of the stack, which stays.
    // Cost: O(n), n = size of the block.
    fn emit_type_complaint(&mut self, block: &Expr) {
        self.with_escape(true, |c| c.compile_expr(block));
        let trait_idx = self
            .code
            .add_constant(Value::str(format!("will {COMPLAIN}")));
        self.code.emit(OpCode::ApplyPackageTrait {
            package_idx: None,
            trait_idx,
            explicit_argument: true,
        });
    }
}
