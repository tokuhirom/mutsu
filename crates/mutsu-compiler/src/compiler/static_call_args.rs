//! Which call sites rakudo's optimizer checks against the callee's signature
//! at compile time (#10640). Rakudo raises the compile-time
//! `X::TypeCheck::Argument` ("Calling f(Str) will never work with declared
//! signature (Int $i)") only when it knows every argument's type statically;
//! any other binding failure is the run-time
//! `X::TypeCheck::Binding::Parameter`. mutsu binds at run time either way, so
//! the call site records which of the two shapes it is
//! (`OpCode::CallFunc::static_arg_types`) and the binder picks the exception
//! from it.
use super::*;

/// Methods without arguments whose answer is a new value that is no
/// `Iterable`, whatever container the invocant is in.
const FRESH_SCALAR_METHODS: [&str; 26] = [
    "chars", "codes", "uc", "lc", "tc", "fc", "flip", "trim", "chr", "ord", "elems", "sqrt",
    "floor", "ceiling", "round", "Str", "Int", "Num", "gist", "raku", "succ", "pred", "abs",
    "is-prime", "pop", "shift",
];

impl Compiler {
    /// Whether every argument of a call has a type known at compile time: a
    /// numeric/string/`Bool`/`Nil` literal, a type object, or a variable
    /// declared with a nominal type (`my Str $s; f($s)`). A named argument, a
    /// flattened one, or any computed expression (`f(-1)`, `f(1 + 1)`,
    /// `f(G.new)`, `f($untyped)`) makes the whole call a run-time one, as in
    /// rakudo (`raku -e 'sub f(Str $) {}; f(1 + 1)'` dies at run time with
    /// `X::TypeCheck::Binding::Parameter`, while `f(2)` is a compile error).
    ///
    /// `True` is a name, so a call with it is a run-time one too.
    ///
    /// Known gap: the parser folds `pi`/`e`/`tau` into numeric literals, so
    /// `f(pi)` is treated as static here where rakudo checks it at run time.
    ///
    /// A callee named through its package (`M::f("a")`) is looked up at run
    /// time, so nothing refuses that call before its bind does. Neither does
    /// anything refuse the use of an operator (`"a" op 2`, a call of
    /// `infix:<op>`: `new_infix_call`); the call written out is refused before
    /// the program runs.
    // Cost: O(n), n = arguments.
    pub(super) fn static_arg_types(
        &mut self,
        callee: Symbol,
        args: &[Expr],
    ) -> crate::opcode::StaticArgTypes {
        let types = if crate::qualified::is_qualified(callee)
            || callee.with_str(|name| name.starts_with("infix:<"))
        {
            crate::opcode::StaticArgTypes::NONE
        } else {
            self.static_types_of_args(args)
        };
        types
            .with_bare_args(self.bare_args(args))
            .with_type_name_arg(self.sole_arg_names_a_type(args))
    }

    /// Whether the call has one argument, a written type name.
    // Cost: O(d), d = nesting depth of the coercion types it is made of.
    pub(super) fn sole_arg_names_a_type(&self, args: &[Expr]) -> bool {
        let mut written = args
            .iter()
            .filter(|arg| !Self::is_callsite_line_marker(arg));
        written.next().is_some_and(|arg| self.names_a_type(arg)) && written.next().is_none()
    }

    /// Whether `expr` is a type written as one: a type's name, a
    /// parameterization (`Array[Int]`), a coercion type (`Int(Any)`), `Nil`.
    /// A parenthesized one is an expression, as in rakudo.
    // Cost: O(d), d = nesting depth of the coercion types it is made of.
    pub(super) fn names_a_type(&self, expr: &Expr) -> bool {
        match expr {
            Expr::Literal(v) if matches!(v.view(), crate::ast::LitView::Nil) => true,
            Expr::Index { target, .. } => {
                matches!(target.as_ref(), Expr::BareWord(_)) && self.bareword_names_type(target)
            }
            Expr::Call { name, args, .. } => {
                let is_type = name.with_str(|n| {
                    super::compile_inputs::is_user_declared_type(n)
                        || crate::known_types::is_known_type_constraint(n)
                });
                is_type
                    && (self.sole_arg_names_a_type(args)
                        || args.iter().all(Self::is_callsite_line_marker))
            }
            // `Int(::?CLASS)`
            Expr::Var(name) => matches!(name.as_str(), "?CLASS" | "?ROLE"),
            _ => self.bareword_names_type(expr),
        }
    }

    /// Which arguments of the call are [`Self::is_bare_value_arg`]. A
    /// flattened argument may be positional or named, so one that is not
    /// certainly bare speaks against both.
    // Cost: O(n), n = size of the arguments.
    fn bare_args(&self, args: &[Expr]) -> crate::opcode::BareArgs {
        let (mut positionals, mut nameds) = (0usize, 0usize);
        let mut bare = crate::opcode::BareArgs {
            positional: true,
            named: true,
        };
        for arg in args
            .iter()
            .filter(|arg| !Self::is_callsite_line_marker(arg))
        {
            match arg {
                Expr::Binary {
                    op: TokenKind::FatArrow,
                    ..
                } => {
                    nameds += 1;
                    bare.named &= self.is_bare_named_arg(arg);
                }
                Expr::Unary {
                    op: TokenKind::Pipe,
                    expr,
                    ..
                } => {
                    if matches!(expr.peel_parens(), Expr::ArrayLiteral(items) if items.is_empty()) {
                        // `|()` passes nothing.
                    } else if Self::is_bare_list_literal(expr) {
                        positionals += 1;
                    } else if Self::for_iterable_yields_bare_items(expr) {
                        // Its items may be Pairs, that is named arguments.
                        positionals += 1;
                        bare.named = false;
                    } else {
                        return crate::opcode::BareArgs::NONE;
                    }
                }
                Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Pair(_)) => {
                    nameds += 1;
                    bare.named = false;
                }
                _ => {
                    positionals += 1;
                    bare.positional &=
                        Self::is_bare_value_arg(arg) || self.may_be_bare_at_run_time(arg);
                }
            }
        }
        bare.positional &= positionals > 0;
        bare.named &= nameds > 0;
        bare
    }

    /// Whether the named argument `arg` (`key => value`) certainly passes a
    /// value that is in no container.
    // Cost: O(n), n = size of the value.
    pub(super) fn is_bare_named_arg(&self, arg: &Expr) -> bool {
        matches!(arg, Expr::Binary { op: TokenKind::FatArrow, right, .. }
            if Self::is_bare_value_arg(right) || self.reads_bare_binding(right))
    }

    /// Whether `expr` reads a scalar that is bound to a value rather than held
    /// in a container: a readonly parameter, the topic of a loop over values,
    /// `my $v := 5`; or names a constant. Such a value may still be `Iterable`, which decides
    /// nothing for a named argument.
    // Cost: O(d), d = the depth of the lexical scope chain.
    pub(super) fn reads_bare_binding(&self, mut expr: &Expr) -> bool {
        while let Expr::Grouped(inner) = expr {
            expr = inner;
        }
        match expr {
            Expr::Var(name) => self.is_readonly_scalar_param(name),
            Expr::BareWord(name) => self.compile_time_constant(name).is_some(),
            _ => false,
        }
    }

    /// Whether `source` certainly answers one value that is in no container.
    // Cost: O(n + d), n = size of `source`, d = the depth of the lexical
    // scope chain.
    pub(super) fn is_bare_source(&self, source: &Expr) -> bool {
        matches!(source.peel_parens(), Expr::Var(name) if self.bare_hidden_args.contains(name))
            || Self::is_bare_value_arg(source)
            || self.reads_scalar_constant(source)
    }

    /// Note whether the hidden lexical `name` is about to hold the value of
    /// `source`, an expression that certainly answers one in no container: the
    /// call that passes `name` on then passes a bare value. What a call
    /// answers does not count, as the lexical does not show its container.
    // Cost: O(n), n = size of `source`.
    pub(super) fn note_hidden_arg(&mut self, name: &str, source: &Expr) {
        if self.is_bare_source(source) {
            self.bare_hidden_args.insert(name.to_string());
        } else {
            self.bare_hidden_args.remove(name);
        }
    }

    /// Whether `expr` may answer a value in no container, which the bind
    /// decides from the value it gets (`all_bare_scalars`).
    // Cost: O(d), d = the depth of the lexical scope chain.
    fn may_be_bare_at_run_time(&self, mut expr: &Expr) -> bool {
        while let Expr::Grouped(inner) = expr {
            expr = inner;
        }
        match expr {
            Expr::Var(name) => {
                name == "_" && self.is_bare_topic() || self.bare_hidden_args.contains(name)
            }
            // A constant, a sigilless binding, a type or an enum value, or a
            // call without arguments.
            Expr::BareWord(_) | Expr::Call { .. } | Expr::CallOn { .. } => true,
            // The items of a `%h` loop are bare Pairs, but its elements are
            // containers.
            Expr::Index { target, .. } => {
                !matches!(target.peel_parens(), Expr::HashVar(_))
                    && Self::for_iterable_yields_bare_items(target)
            }
            // One without arguments may be the accessor of an `is rw`
            // attribute, which answers the container here
            // (`MarkRwArgRefContext`). The built-in methods listed hand out a
            // container that their value does not show.
            Expr::MethodCall {
                args,
                name,
                modifier: None,
                quoted,
                ..
            } => {
                !args.is_empty()
                    || !quoted
                        && !matches!(
                            name.as_str(),
                            "head"
                                | "tail"
                                | "first"
                                | "value"
                                | "self"
                                | "item"
                                | "VAR"
                                | "pull-one"
                                | "return-rw"
                        )
            }
            _ => false,
        }
    }

    /// Whether `expr` is a parenthesized list of [`Self::is_bare_value_arg`]s
    /// (`|(1, 2)`).
    // Cost: O(n), n = size of the list.
    fn is_bare_list_literal(mut expr: &Expr) -> bool {
        while let Expr::Grouped(inner) = expr {
            expr = inner;
        }
        matches!(expr, Expr::ArrayLiteral(items)
            if !items.is_empty() && items.iter().all(Self::is_bare_value_arg))
    }

    /// Whether `arg` names a constant that is one value: it has no container
    /// to tag the argument with.
    // Cost: O(d), d = the depth of the lexical scope chain.
    pub(super) fn reads_scalar_constant(&self, arg: &Expr) -> bool {
        matches!(arg, Expr::BareWord(name)
        if self.compile_time_constant(name).is_some_and(|v| {
            !matches!(
                v.view(),
                crate::value::ValueView::Array(..) | crate::value::ValueView::Hash(..)
            )
        }))
    }

    /// Record on the method or code-value call just emitted what it knows of
    /// its arguments' containers (`CompiledCode::mark_last_op_bare_args_site`).
    // Cost: O(n), n = size of the arguments.
    pub(super) fn mark_bare_args_site(&mut self, args: &[Expr]) {
        let bare = self.bare_args(args);
        self.code.mark_last_op_bare_args_site(bare);
    }

    /// [`Self::mark_bare_args_site`] for a call that does not ask an argument
    /// for its container, as the callee is not known (`$c."$name"($c.rw)`):
    /// a value the bind gets from an accessor may have been in one.
    // Cost: O(n), n = size of the arguments.
    pub(super) fn mark_bare_args_site_of_unknown_callee(&mut self, args: &[Expr]) {
        let mut bare = self.bare_args(args);
        bare.positional &= !args.iter().any(Self::may_hand_out_container);
        self.code.mark_last_op_bare_args_site(bare);
    }

    /// Whether `arg` certainly evaluates to a value that is in no container
    /// and is not `Iterable`: a literal, a type object of a core type, a
    /// string interpolation, the result of an arithmetic, string or
    /// comparison operator, of `++`/`--`, or of a method that answers a fresh
    /// scalar, and a choice between such values. `false` only means that it
    /// is not certain.
    // Cost: O(n), n = size of the operands a choice may answer.
    fn is_bare_value_arg(arg: &Expr) -> bool {
        // The expressions `arg` may answer, all of which must be bare.
        let mut answers = vec![arg];
        while let Some(expr) = answers.pop() {
            match expr {
                Expr::Grouped(inner) => answers.push(inner),
                Expr::Ternary {
                    then_expr,
                    else_expr,
                    ..
                } => answers.extend([then_expr.as_ref(), else_expr.as_ref()]),
                Expr::Binary {
                    left,
                    op: TokenKind::AndAnd | TokenKind::OrOr | TokenKind::SlashSlash,
                    right,
                    ..
                } => answers.extend([left.as_ref(), right.as_ref()]),
                _ if Self::answers_fresh_scalar(expr) => {}
                _ => return false,
            }
        }
        true
    }

    /// [`Self::is_bare_value_arg`] for an expression that is no choice
    /// between others.
    // Cost: O(1).
    fn answers_fresh_scalar(expr: &Expr) -> bool {
        match expr {
            Expr::Literal(v) | Expr::LiteralSrc(v, _) => matches!(
                v.view(),
                crate::ast::LitView::Int(_)
                    | crate::ast::LitView::BigInt(_)
                    | crate::ast::LitView::Num(_)
                    | crate::ast::LitView::Rat(..)
                    | crate::ast::LitView::Str(_)
                    | crate::ast::LitView::Bool(_)
                    | crate::ast::LitView::Nil
                    | crate::ast::LitView::Package(_)
            ),
            Expr::StringInterpolation(_) => true,
            Expr::BareWord(name) => {
                matches!(name.as_str(), "Any" | "Mu")
                    || !name.contains(':') && crate::known_types::is_known_type_constraint(name)
            }
            Expr::PostfixOp {
                op: TokenKind::PlusPlus | TokenKind::MinusMinus,
                ..
            } => true,
            Expr::Unary {
                op:
                    TokenKind::Plus
                    | TokenKind::Minus
                    | TokenKind::Tilde
                    | TokenKind::Question
                    | TokenKind::PlusPlus
                    | TokenKind::MinusMinus,
                ..
            } => true,
            Expr::MethodCall {
                name,
                args,
                modifier: None,
                quoted: false,
                ..
            } => args.is_empty() && name.with_str(|n| FRESH_SCALAR_METHODS.contains(&n)),
            Expr::Binary {
                op: TokenKind::Ident(name),
                ..
            } => matches!(name.as_str(), "max" | "min"),
            Expr::Binary { op, .. } => matches!(
                op,
                TokenKind::Plus
                    | TokenKind::Minus
                    | TokenKind::Star
                    | TokenKind::StarStar
                    | TokenKind::Slash
                    | TokenKind::Percent
                    | TokenKind::Tilde
                    | TokenKind::EqEq
                    | TokenKind::BangEq
                    | TokenKind::Lt
                    | TokenKind::Lte
                    | TokenKind::Gt
                    | TokenKind::Gte
            ),
            _ => false,
        }
    }

    /// See [`Self::static_arg_types`].
    fn static_types_of_args(&mut self, args: &[Expr]) -> crate::opcode::StaticArgTypes {
        use crate::opcode::StaticArgTypes;
        if !args.iter().all(|arg| self.is_static_typed_arg(arg)) {
            return StaticArgTypes::NONE;
        }
        // The declared type of each typed-variable argument rides on the site,
        // so a run-time binding failure can tell a variable declared with a
        // supertype of its parameter (rakudo leaves that to the binder, #19071).
        let declared: Vec<Value> = args
            .iter()
            .filter(|arg| !Self::is_callsite_line_marker(arg))
            .map(|arg| match arg {
                Expr::Var(name) => self
                    .local_types
                    .get(name)
                    .map_or(Value::NIL, |tc| Value::str(tc.clone())),
                _ => Value::NIL,
            })
            .collect();
        if declared.iter().all(Value::is_nil) {
            return StaticArgTypes::STATIC;
        }
        let idx = self.code.add_constant(Value::array(declared));
        StaticArgTypes::with_var_types(idx)
    }

    /// The parser's synthetic `__mutsu_test_callsite_line => N` argument.
    pub(super) fn is_callsite_line_marker(arg: &Expr) -> bool {
        Self::callsite_line_marker_const(arg).is_some()
    }

    fn is_static_typed_arg(&self, arg: &Expr) -> bool {
        match arg {
            Expr::Literal(v) => matches!(
                v.view(),
                crate::ast::LitView::Int(_)
                    | crate::ast::LitView::BigInt(_)
                    | crate::ast::LitView::Num(_)
                    | crate::ast::LitView::Rat(..)
                    | crate::ast::LitView::Str(_)
                    | crate::ast::LitView::Nil
            ),
            // A type object (`F`). A bareword is also how a no-paren
            // zero-argument sub call parses, so only a name the parser
            // registered as a type, or a core type, counts. A definite-type
            // object (`Str:D`) is a run-time check in rakudo.
            // A type object that is a supertype of its parameter's type
            // (`f(Cool)` for `Int $x`, or `Mu`) is still a static argument;
            // the binding-error wrapper declines to call such a site refuted
            // (`Interpreter::static_args_may_bind`, #10944).
            Expr::BareWord(name) => {
                !name.contains(':')
                    && (super::compile_inputs::is_user_declared_type(name)
                        || crate::known_types::is_known_type_constraint(name))
            }
            // The synthetic marker the parser appends to a parenthesized
            // zero-argument call (`f()`) is not an argument at all.
            Expr::Binary {
                left,
                op: TokenKind::FatArrow,
                ..
            } if matches!(left.as_ref(), Expr::Literal(v)
                if matches!(v.view(), crate::ast::LitView::Str(s)
                    if s == crate::parser::TEST_CALLSITE_LINE_KEY)) =>
            {
                true
            }
            Expr::Var(name) => self
                .local_types
                .get(name)
                .is_some_and(|tc| !tc.contains('(') && !tc.contains('[')),
            _ => false,
        }
    }
}

impl Compiler {
    /// The parser's synthetic callsite-line marker
    /// (`__mutsu_test_callsite_line => LINE`, `callsite_line_arg`) as the
    /// named Pair `MakeNamedArg` would build from it, or `None` for any other
    /// argument. Both halves are literals, so the Pair is a constant.
    // Cost: O(1).
    pub(super) fn callsite_line_marker_const(arg: &Expr) -> Option<Value> {
        let Expr::Binary {
            left,
            op: TokenKind::FatArrow,
            right,
            ..
        } = arg
        else {
            return None;
        };
        let (Expr::Literal(key), Expr::Literal(line)) = (left.as_ref(), right.as_ref()) else {
            return None;
        };
        let crate::ast::LitView::Str(key) = key.view() else {
            return None;
        };
        if key != crate::parser::TEST_CALLSITE_LINE_KEY
            || !matches!(line.view(), crate::ast::LitView::Int(_))
        {
            return None;
        }
        Some(Value::pair(
            key.to_string(),
            crate::value::Value::from(line.clone()),
        ))
    }
}

impl super::Compiler {
    /// The index of the op just emitted, when it is a `CallFunc`: the call
    /// whose result is the value the expression compiled last left on the
    /// stack.
    // Cost: O(1).
    pub(super) fn last_call_func_ip(&self) -> Option<usize> {
        let ip = self.code.ops.len().checked_sub(1)?;
        matches!(self.code.ops[ip], crate::opcode::OpCode::CallFunc { .. }).then_some(ip)
    }

    /// [`Self::last_call_func_ip`] for a positional argument just compiled:
    /// the argument compiler may follow the call with a `ContainerizePair`,
    /// which turns a bare Pair into a positional one and leaves every other
    /// value alone (a call owes its argument's Scalar only for a non-Pair
    /// result, `call_compiled_function_positional_light_impl`).
    // Cost: O(1).
    pub(super) fn arg_call_func_ip(&self) -> Option<usize> {
        use crate::opcode::OpCode;
        let mut ip = self.code.ops.len().checked_sub(1)?;
        if matches!(self.code.ops[ip], OpCode::ContainerizePair) {
            ip = ip.checked_sub(1)?;
        }
        matches!(self.code.ops[ip], OpCode::CallFunc { .. }).then_some(ip)
    }

    /// Whether `opcode` reads its operands only for their values: the
    /// arithmetic and numeric-comparison ops, which read a container operand
    /// through (`numeric_pair_through_cells`) and never hand it on.
    // Cost: O(1).
    pub(super) fn reads_operand_values_only(opcode: &crate::opcode::OpCode) -> bool {
        use crate::opcode::OpCode;
        matches!(
            opcode,
            OpCode::Add
                | OpCode::Sub
                | OpCode::Mul
                | OpCode::NumLt
                | OpCode::NumLe
                | OpCode::NumGt
                | OpCode::NumGe
                | OpCode::NumEq
                | OpCode::NumNe
        )
    }

    /// Mark the `CallFunc` at `ip` as a site whose result is read only for
    /// its value (`StaticArgTypes::with_value_only_result`, #20099).
    // Cost: O(1).
    pub(super) fn mark_call_result_value_only(&mut self, ip: usize) {
        if let crate::opcode::OpCode::CallFunc {
            static_arg_types, ..
        } = &mut self.code.ops[ip]
        {
            *static_arg_types = static_arg_types.with_value_only_result();
        }
    }
}

impl super::Compiler {
    /// Mark the `CallFunc` at `ip`, whose result a `Return` hands on, as an
    /// owed-result site (ADR-20111).
    // Cost: O(1).
    pub(super) fn mark_owed_return_site(&mut self, ip: usize) {
        if let crate::opcode::OpCode::CallFunc {
            static_arg_types, ..
        } = &mut self.code.ops[ip]
        {
            *static_arg_types = static_arg_types.with_owed_arg_result();
        }
    }

    /// ADR-20111: mark the `CallFunc` just emitted, with `arity` stack
    /// arguments, as the consumer of the call results among its positional
    /// arguments (`call_result_args`, each its position and the op index of
    /// the call producing it), and mark each producing call as an
    /// owed-argument site. A position past 31 is left unmarked: its producer
    /// then always makes the Scalar itself.
    // Cost: O(a), a = call-result arguments.
    pub(super) fn mark_owed_arg_sites(&mut self, call_result_args: &[(usize, usize)], arity: u32) {
        use crate::opcode::OpCode;
        let Some(consumer) = self.last_call_func_ip() else {
            return;
        };
        let mut mask = 0u32;
        for &(pos, ip) in call_result_args {
            if pos >= 32 || pos >= arity as usize {
                continue;
            }
            if let OpCode::CallFunc {
                static_arg_types, ..
            } = &mut self.code.ops[ip]
            {
                *static_arg_types = static_arg_types.with_owed_arg_result();
                mask |= 1 << pos;
            }
        }
        if mask == 0 {
            return;
        }
        if let OpCode::CallFunc {
            static_arg_types, ..
        } = &mut self.code.ops[consumer]
        {
            *static_arg_types = static_arg_types.with_owed_arg_consumer();
        }
        self.code.note_owed_arg_consumer(consumer, mask);
    }
}
