use super::*;

impl Compiler {
    /// A declared type with a coercion that names no source type (`Int()`,
    /// `Array[Int()]`), spelled with the source it means, as the variable's
    /// `.VAR.of` and error messages name it. The tree keeps what was written,
    /// which `.AST` shows. `None` when there is nothing to name.
    // Cost: O(n), n = length of the type.
    pub(super) fn named_coercion_constraint(
        type_constraint: &Option<String>,
    ) -> Option<Option<String>> {
        let tc = type_constraint.as_ref().filter(|tc| tc.contains("()"))?;
        Some(Some(crate::type_smiley::name_empty_coercions(tc.clone())))
    }

    /// The constraint string an expression-position container declaration
    /// (`(my Int @c)`, `$(my Int %{Int})`) registers via `SetVarType`, or
    /// `None` when nothing should be tagged. Boxed element types only —
    /// native `int`/`num`/`str` change the storage and would panic in the
    /// auto-vivify. An object hash (`my Int %j{Cool}`) keeps its key type, as
    /// the statement-position declaration does.
    // Cost: O(n), n = length of the type.
    pub(super) fn expr_decl_settable_constraint(
        &self,
        name: &str,
        type_constraint: &Option<String>,
    ) -> Option<String> {
        if !(name.starts_with('@') || name.starts_with('%')) {
            return None;
        }
        let tc = type_constraint.as_ref()?;
        let resolved_tc = self.resolve_type_alias_constraint(tc);
        let is_native_value_type = if name.starts_with('@') {
            crate::native_types::is_native_array_element_type(&resolved_tc)
        } else {
            self.is_native_type_constraint(&resolved_tc)
        };
        if is_native_value_type {
            return None;
        }
        (!resolved_tc.is_empty()).then_some(resolved_tc)
    }

    /// Compile DoStmt expression (do { ... }, do if, do for, etc.).
    /// Compile a `let`/`temp` statement so it leaves its value on the stack.
    ///
    /// `let $x = 42` is an assignment, so its value is the assigned one — this
    /// runs the save plus the assignment and then pushes the temporized
    /// variable. Used both for `(temp $x = 42)` in genuine expression position
    /// and for a block-final `let`/`temp`, whose value is the block's value and
    /// therefore decides whether the frame's `let` saves are kept or restored
    /// (#7646).
    pub(super) fn compile_let_stmt_as_value(&mut self, stmt: &Stmt) {
        match stmt {
            Stmt::TempMethodAssign { .. } => self.compile_temp_method_assign(stmt, true),
            Stmt::Let { name, .. } => match self.compile_let_element(stmt) {
                Some(element) => self.compile_expr(&element),
                None => self.compile_stmt_then_read(stmt, name),
            },
            other => {
                self.compile_stmt(other);
                self.emit_nil_value();
            }
        }
    }

    /// Run `stmt` and leave the variable `name` on the stack.
    // Cost: as compiling `stmt`.
    pub(super) fn compile_stmt_then_read(&mut self, stmt: &Stmt, name: &str) {
        self.compile_stmt(stmt);
        // Reuse the same logic as Expr::ArrayVar/HashVar/Var compilation.
        if let Some(stripped) = name.strip_prefix('@') {
            self.compile_expr(&Expr::ArrayVar(stripped.to_string()));
        } else if let Some(stripped) = name.strip_prefix('%') {
            self.compile_expr(&Expr::HashVar(stripped.to_string()));
        } else {
            self.compile_expr(&Expr::Var(name.to_string()));
        }
    }
}
