//! `++` / `--` on an rw-accessor lvalue: `$obj.count++`, `++Foo.counter`,
//! `gk().count++`, `C.^find_method("m").count++` (#19915).
//!
//! The accessor is read, the value is incremented in a temp, and the temp is
//! written back through `__mutsu_assign_method_lvalue`, the writeback
//! `$obj.count += 1` uses. A variable or type-object invocant is read again by
//! name for the writeback. Any other invocant (a call, a method call, a
//! subscript) is evaluated once into a temp that both the read and the write
//! use, so its side effects happen once.

use super::*;

impl Compiler {
    /// Compile prefix `++`/`--` on an rw-accessor lvalue (`++$obj.count`).
    ///
    /// Cro's session middleware writes `'Visit ' ~ ++$session.count`; before
    /// the prefix forms had a method-call arm, every such route answered with
    /// an empty body.
    ///
    /// Returns `false` when `expr` is not a method call, so the caller keeps
    /// its existing fallback.
    pub(super) fn compile_prefix_incdec_method_lvalue(&mut self, expr: &Expr, inc: bool) -> bool {
        let Expr::MethodCall { .. } = expr else {
            return false;
        };
        let (read, target, target_var) = self.method_incdec_receiver(expr);
        let Expr::MethodCall { name, args, .. } = &read else {
            return false;
        };
        let tmp_value_name = format!("__mutsu_tmp_method_preinc_{}", self.code.constants.len());
        let tmp_value_idx = self.code.add_constant(Value::str(tmp_value_name.clone()));
        // Read the accessor, increment the temp in place (prefix leaves the NEW
        // value on the stack), then write the temp back through the accessor and
        // yield the new value.
        self.compile_expr(&read);
        // The accessor read may hand back the target's own container
        // (a Pair whose value was captured from a variable, an `is rw`
        // accessor returning its cell). The temp is a value SNAPSHOT,
        // never an alias: without this deref the temp global stays
        // bound to that cell, and on the next iteration of a loop
        // `SetGlobal` writes the freshly-read cell *through* it —
        // storing the container into itself, which stalls the
        // increment and then makes every later read recurse forever.
        self.code.emit(OpCode::DerefContainer);
        self.code.emit(OpCode::SetGlobal(tmp_value_idx));
        if inc {
            self.code.emit(OpCode::PreIncrement(tmp_value_idx, None));
        } else {
            self.code.emit(OpCode::PreDecrement(tmp_value_idx, None));
        }
        self.code.emit(OpCode::Pop);
        self.emit_method_incdec_writeback(target, *name, args, &tmp_value_name, target_var);
        self.compile_expr(&Expr::Var(tmp_value_name));
        true
    }

    /// Compile postfix `++`/`--` on an rw-accessor lvalue (`$obj.count++`):
    /// the old value is the result. Returns `false` when `expr` is not a
    /// method call.
    pub(super) fn compile_postfix_incdec_method_lvalue(&mut self, expr: &Expr, inc: bool) -> bool {
        let Expr::MethodCall { .. } = expr else {
            return false;
        };
        let (read, target, target_var) = self.method_incdec_receiver(expr);
        let Expr::MethodCall { name, args, .. } = &read else {
            return false;
        };
        let label = if inc { "inc" } else { "dec" };
        let tmp_value_name = format!("__mutsu_tmp_method_{label}_{}", self.code.constants.len());
        let tmp_result_name = format!(
            "__mutsu_tmp_method_{label}_result_{}",
            self.code.constants.len()
        );
        let tmp_value_idx = self.code.add_constant(Value::str(tmp_value_name.clone()));
        let tmp_result_idx = self.code.add_constant(Value::str(tmp_result_name.clone()));
        self.compile_expr(&read);
        // A value snapshot, never an alias (see the prefix form).
        self.code.emit(OpCode::DerefContainer);
        self.code.emit(OpCode::SetGlobal(tmp_value_idx));
        if inc {
            self.code.emit(OpCode::PostIncrement(tmp_value_idx, None));
        } else {
            self.code.emit(OpCode::PostDecrement(tmp_value_idx, None));
        }
        self.code.emit(OpCode::SetGlobal(tmp_result_idx));
        self.emit_method_incdec_writeback(target, *name, args, &tmp_value_name, target_var);
        self.compile_expr(&Expr::Var(tmp_result_name));
        true
    }

    /// Write the temp `value_name` back through the accessor `name` of
    /// `target`, leaving nothing on the stack.
    fn emit_method_incdec_writeback(
        &mut self,
        target: Expr,
        name: Symbol,
        args: &[Expr],
        value_name: &str,
        target_var: Option<String>,
    ) {
        let assign_expr = crate::lvalue_call::assign_method(
            target,
            Expr::Literal(crate::ast::Literal::from(Value::str(name.resolve()))),
            args.to_vec(),
            Expr::Var(value_name.to_string()),
            crate::lvalue_call::AssignMethodHints {
                target_var,
                ..Default::default()
            },
        );
        self.compile_expr(&assign_expr);
        self.code.emit(OpCode::Pop);
    }

    /// For `expr`, a method call: the read to compile, the invocant
    /// expression the writeback uses, and the variable name for its
    /// optional env write-back.
    ///
    /// A plain/array/hash variable is read again by name, under the
    /// sigil-prefixed name the writeback convention uses. A `BareWord`
    /// invocant (`Foo.counter++`, the type object of a class-level attribute
    /// accessor) stays a `BareWord` so it resolves to the package. Any other
    /// invocant is evaluated here, once, into a temp that both the read and
    /// the writeback name.
    // Cost: O(1) code emitted besides the invocant's own.
    fn method_incdec_receiver(&mut self, expr: &Expr) -> (Expr, Expr, Option<String>) {
        let Expr::MethodCall {
            target,
            name,
            args,
            modifier,
            quoted,
            sugar,
        } = expr
        else {
            unreachable!("method_incdec_receiver is called on a method call");
        };
        let named = match target.as_ref() {
            Expr::Var(n) => Some((Expr::Var(n.clone()), n.clone())),
            Expr::ArrayVar(n) => {
                let name = format!("@{}", n);
                Some((Expr::Var(name.clone()), name))
            }
            Expr::HashVar(n) => {
                let name = format!("%{}", n);
                Some((Expr::Var(name.clone()), name))
            }
            Expr::BareWord(n) => Some((Expr::BareWord(n.clone()), n.clone())),
            _ => None,
        };
        if let Some((target, var)) = named {
            return (expr.clone(), target, Some(var));
        }
        let tmp_target_name = format!("__mutsu_tmp_method_target_{}", self.code.constants.len());
        let tmp_target_idx = self.code.add_constant(Value::str(tmp_target_name.clone()));
        self.compile_expr(target);
        self.code.emit(OpCode::SetGlobal(tmp_target_idx));
        let target = Expr::Var(tmp_target_name);
        let read = Expr::MethodCall {
            target: Box::new(target.clone()),
            name: *name,
            args: args.clone(),
            modifier: *modifier,
            quoted: *quoted,
            sugar: *sugar,
        };
        (read, target, None)
    }
}
