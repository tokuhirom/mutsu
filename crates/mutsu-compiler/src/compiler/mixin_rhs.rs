//! The right-hand side of `does`/`but`: a role initializer `R(v)`.

use super::*;

impl Compiler {
    /// Compile the right operand of `does`/`but`.
    ///
    /// Rakudo rewrites a top-level call with exactly one argument (`$x does
    /// R(v)`, or a named `R(:x(v))`) into `infix:<does>($x, R, :value(v))`
    /// when `R` names a type, so the role is applied with `v` as its
    /// initializer instead of being called (a `CALL-ME` is not consulted, and
    /// `R(1, 2)` or `(R(v))` is an ordinary call that fails to coerce). Whether `R` is a role is only
    /// known at run time here, so both arms are emitted:
    ///
    /// ```text
    ///   JumpIfNotRole(R, call)
    ///   <v>  MakeRoleInit  Jump(end)       (R was pushed by JumpIfNotRole)
    /// call:
    ///   <R(v) as an ordinary call>
    /// end:
    /// ```
    ///
    /// Any other operand compiles as an ordinary expression.
    ///
    /// Returns whether the operand is a parenthesized list, whose elements are
    /// composed one by one (the `tuple` flag of the mixin ops): `(A, B)`, but
    /// not `<a b>`, `((A, B))` or a variable holding a list.
    ///
    /// `does` tells the two operators apart for an enum: `$n does E(v)` takes
    /// `v` as the initial value of the role E composes as, while `$n but E(v)`
    /// mixes in the member the call returns.
    pub(super) fn compile_mixin_rhs(&mut self, rhs: &Expr, does: bool) -> bool {
        self.compile_mixin_operand(rhs, does);
        matches!(rhs, Expr::Grouped(inner) if matches!(**inner, Expr::ArrayLiteral(_)))
    }

    fn compile_mixin_operand(&mut self, rhs: &Expr, does: bool) {
        // `X does R :value(V)`: the role (any expression yielding one) and
        // its initial value (#20550).
        if let Expr::Binary {
            left: role,
            right: value,
            form: crate::ast::BinaryForm::MixinValue,
            ..
        } = rhs
        {
            self.compile_expr(role);
            self.compile_expr(value);
            self.code.emit(OpCode::MakeRoleInit);
            return;
        }
        let Expr::Call { name, args, .. } = rhs else {
            self.compile_expr(rhs);
            return;
        };
        let [arg] = args.as_slice() else {
            self.compile_expr(rhs);
            return;
        };
        // `R()`, whose only argument is the parser's own.
        if Self::is_callsite_line_marker(arg) {
            self.compile_expr(rhs);
            return;
        }
        // `R(Int)`, with a type written as one, names the coercion type.
        let enum_value = matches!(arg, Expr::BareWord(name)
            if super::compile_inputs::is_user_declared_enum_value(name));
        if !enum_value && self.names_a_type(arg) {
            self.compile_expr(rhs);
            return;
        }
        // A single named argument is the initializer too, its name ignored
        // (raku: `1 but R(:y(5))` sets R's one attribute to 5). A slip
        // (`R(|@a)`) is an ordinary call.
        let value = match arg {
            Expr::Binary {
                op: TokenKind::FatArrow,
                right,
                ..
            } => right.as_ref(),
            _ if Self::is_named_arg_expr(arg) => {
                self.compile_expr(rhs);
                return;
            }
            _ => arg,
        };
        // A `my role` the scopes around declare is named by its registered
        // name: an `EVAL` run again leaves an earlier role of the spelling.
        let spelled = name.resolve();
        let role = self
            .written_param_type(&spelled)
            .filter(|registered| registered.contains('\u{0}'))
            .map_or_else(|| spelled.to_string(), str::to_string);
        let name_idx = self.code.add_constant(Value::str(role));
        let not_role = self.code.emit(OpCode::JumpIfNotRole(name_idx, 0, does));
        self.compile_expr(value);
        self.code.emit(OpCode::MakeRoleInit);
        let end = self.code.emit(OpCode::Jump(0));
        self.code.patch_jump(not_role);
        self.compile_expr(rhs);
        self.code.patch_jump(end);
    }
}
