use super::*;

pub(in crate::parser) fn assign_stmt(input: &str) -> PResult<'_, Stmt> {
    let sigil = input.as_bytes().first().copied().unwrap_or(0);
    let is_sigiled = sigil == b'$' || sigil == b'@' || sigil == b'%' || sigil == b'&';
    // A term whose own name carries the sigil (`constant term:<$bar> = ...`)
    // is not a variable: leave its assignment to the expression grammar,
    // which reads `$bar` as that term (#9566).
    if is_sigiled
        && matches!(
            crate::parser::stmt::simple::match_user_declared_term_symbol(input),
            Some((_, _, false))
        )
    {
        return Err(PError::expected("assignment"));
    }

    // Try bare identifier assignment for sigilless variables: a = expr
    if !is_sigiled {
        if let Ok((after_ident, bare_name)) = ident(input) {
            if bare_name == "qx" || bare_name == "qqx" {
                return Err(PError::expected("assignment"));
            }
            // `pi = 3` writes to the value the term stands for, which the
            // expression grammar reads and the store refuses.
            if matches!(
                bare_name.as_str(),
                "pi" | "tau"
                    | "e"
                    | "i"
                    | "\u{3c0}"
                    | "\u{3c4}"
                    | "\u{1d452}"
                    | "True"
                    | "False"
                    | "Inf"
                    | "NaN"
                    | "now"
                    | "time"
                    | "rand"
            ) && !crate::parser::binds_term_name(&bare_name)
            {
                return Err(PError::expected("assignment"));
            }
            // The invocant is immutable, unless a parameter `\self` names a
            // container.
            if bare_name == "self"
                && !crate::parser::binds_term_name(&bare_name)
                && let (value, _) = ws(after_ident)?
                && let Some(value) = value.strip_prefix('=')
                && !value.starts_with(['=', '>', ':', '~'])
            {
                let (rest, expr) = parse_assign_expr_or_comma(ws(value)?.0)?;
                let target = Expr::BareWord(bare_name);
                let refused = crate::rakuast::literal_assign_ro_expr(target, expr);
                return parse_statement_modifier(rest, Stmt::Expr(refused));
            }
            // `f=3` writes to what the routine `f` answers.
            if after_ident.starts_with('=')
                && !crate::parser::binds_term_name(&bare_name)
                && crate::parser::primary::ident::listop_head::is_routine(&bare_name)
            {
                return Err(PError::expected("assignment"));
            }
            let (after_ws, _) = ws(after_ident)?;
            if (after_ws.starts_with('=') && !after_ws.starts_with("=="))
                || after_ws.starts_with("⚛=")
            {
                let atomic_rest = super::strip_atomic_store_assign(after_ws);
                let is_atomic = atomic_rest.is_some();
                let rest = atomic_rest.unwrap_or_else(|| &after_ws[1..]);
                let (rest, _) = ws(rest)?;
                let (rest, expr) = parse_assign_expr_or_comma(rest)?;
                let storage_name = bare_name.clone();
                if is_atomic {
                    let stmt = Stmt::Expr(crate::ast::atomic_op::store_var(storage_name, expr));
                    return parse_statement_modifier(rest, stmt);
                }
                let stmt = Stmt::Assign {
                    name: storage_name,
                    expr,
                    op: AssignOp::Assign,
                    target_is_sigilless: true,
                };
                return parse_statement_modifier(rest, stmt);
            }
        }
        return Err(PError::expected("assignment"));
    }

    // Pod and other `$=...` twigil variables are reads, not bare-`$`
    // anonymous-state assignment targets.  Leave them for the ordinary
    // expression parser; without this guard a naked `$=pod` statement is
    // parsed as an assignment to an anonymous state variable whose RHS is the
    // bareword `pod`.
    if sigil == b'$'
        && input
            .strip_prefix("$=")
            .is_some_and(|rest| crate::parser::primary::var::parse_ident_with_hyphens(rest).is_ok())
    {
        return Err(PError::expected("assignment"));
    }

    // `&[+=]($x, 1)` calls the routine of an operator; it assigns to no `&`.
    if input.starts_with("&[") {
        return Err(PError::expected("assignment"));
    }

    let prefix = match sigil {
        b'@' => "@",
        b'%' => "%",
        b'&' => "&",
        _ => "",
    };

    let (rest, var) = crate::parser::stmt::lexical_var_name(input)?;
    // `@.r ~= "x"` and `%.r ,= (a => 1)` assign to the attribute's accessor,
    // which the expression grammar reads; `var_name` stops at the sigil.
    if matches!(var.as_str(), "__ANON_ARRAY__" | "__ANON_HASH__")
        && rest
            .strip_prefix('.')
            .is_some_and(|name| name.starts_with(crate::parser::helpers::is_raku_identifier_start))
    {
        return Err(PError::expected("assignment expression"));
    }
    // A bare-`$` assignment target is an anonymous state variable. `var_name`
    // returns the collapsed `__ANON_STATE#` spelling (it also parses
    // declarations and signature params, which must keep it), but each SOURCE
    // occurrence is its own state in Raku — `$ ~= "z"` in one sub and `$ += 5`
    // in another must not share a cell. Mint the same unique per-occurrence
    // name the expression parser gives `$++`, which also carries the per-call
    // classification (see `mint_anon_state_name`).
    //
    // ONLY when the `$` itself is the assignment target, though: when a `.` /
    // subscript follows, the collapsed name is load-bearing — `$.tracker ~=
    // 'A'` parses as bare-`$` + method-compound-assign, and the VM resolves
    // the exact name `__ANON_STATE#` to `self` (the `$.foo` invocant
    // carrier); `$<x>` likewise keeps its historical target.
    let var = if sigil == b'$'
        && var == "__ANON_STATE#"
        && crate::parser::primary::var::bare_dollar_is_assign_target(rest)
    {
        crate::parser::primary::var::mint_anon_state_name()
    } else {
        var
    };
    // A bare `&` assignment target (`& = { .defined && .key eqv $key }`,
    // ArrayHash's `want`) is an anonymous state variable holding the code,
    // like a bare `$`; the value of the statement is what it was assigned.
    let (prefix, var) = if sigil == b'&'
        && var == "__ANON_CODE__"
        && crate::parser::primary::var::bare_dollar_is_assign_target(rest)
    {
        ("", crate::parser::primary::var::mint_anon_state_name())
    } else {
        (prefix, var)
    };
    let name = format!("{}{}", prefix, var);
    let after_var = rest;
    let (rest, _) = ws(rest)?;
    let var_expr = if sigil == b'@' {
        Expr::ArrayVar(var.clone())
    } else if sigil == b'%' {
        Expr::HashVar(var.clone())
    } else {
        Expr::Var(name.clone())
    };
    // The target is a term the `.AST` conversion renders, and this path reads
    // it without `primary`: note where it was written, so the equal terms
    // after it (`$n = $n.abs if $n.WHAT`) take their own ranges.
    crate::parser::primary::note_origin(input, after_var, &written_target(&var_expr));

    // Mutating method compound assignment: $x.m += expr
    if let Some(after_dot) = rest.strip_prefix('.')
        && !after_dot.starts_with('=')
    {
        let (after_name, method_name) = take_while1(after_dot, |c: char| {
            c.is_alphanumeric() || c == '_' || c == '-'
        })?;
        let method_name = method_name.to_string();
        let (after_name, _) = ws(after_name)?;
        if let Some((after_op, op)) = parse_compound_assign_op(after_name) {
            let (after_op, _) = ws(after_op)?;
            let (rest, rhs) = parse_assign_expr_or_comma(after_op)?;
            let source_target = Expr::MethodCall {
                target: Box::new(var_expr.clone()),
                name: Symbol::intern(&method_name),
                args: Vec::new(),
                modifier: None,
                quoted: false,
                sugar: false,
            };
            let stmt = super::written_compound_assignment_stmt(
                source_target,
                op,
                crate::ast::parsed::CompoundMeta::Plain,
                rhs,
            )?;
            return parse_statement_modifier(rest, stmt);
        }
    }

    // Meta-op assignment: @a [X+]= @b → @a = @a X+ @b
    // Also handles reduction assignment: $x [+]= 6 → $x += 6
    if let Some((after_eq, meta, op)) = parse_bracket_meta_assign_op(rest) {
        let bracket_depth = rest.chars().take_while(|ch| *ch == '[').count();
        let (after_eq, _) = ws(after_eq)?;
        let (rest, rhs) = parse_assign_expr_or_comma(after_eq)?;
        // For "reduce" meta (plain [op]=), reduce on two values is just the base op.
        if meta == "reduce"
            && let Some(compound_op) = CompoundAssignOp::from_op_name(&op)
        {
            // `$x [+]= 6` assigns as `$x += 6` does.
            let depth = u8::try_from(bracket_depth)
                .map_err(|_| PError::expected("a bracketed infix nested at most 255 levels"))?;
            let stmt = super::written_compound_assignment_stmt(
                var_expr,
                compound_op,
                crate::ast::parsed::CompoundMeta::Bracketed(depth),
                rhs,
            )?;
            return parse_statement_modifier(rest, stmt);
        }
        if meta == "reduce"
            && let Some(callable) = super::bracket::infix_callable(&op)
            && matches!(
                var_expr,
                Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_)
            )
        {
            // `$x [&g]= 2` is `$x = $x [&g] 2`.
            let call = crate::rakuast::function_meta::assigned_value(&callable, &var_expr, rhs);
            let assign = super::written_assignment(var_expr, call);
            return parse_statement_modifier(rest, Stmt::Expr(assign));
        }
        if meta == "reduce" {
            // `$a [&]= 2`: an infix with no compound form of its own applies
            // as a routine.
            let assign = super::written_routine_compound_assignment(var_expr, op, rhs)?;
            return parse_statement_modifier(rest, Stmt::Expr(assign));
        }
        if let Some(kind) = crate::ast::parsed::BracketedMeta::from_spelling(&meta) {
            let depth = u8::try_from(bracket_depth)
                .map_err(|_| PError::expected("a bracketed infix nested at most 255 levels"))?;
            let stmt = super::written_meta_assignment_stmt(var_expr, kind, depth, op, rhs)?;
            return parse_statement_modifier(rest, stmt);
        }
        return Err(PError::expected("bracketed metaoperator"));
    }

    // Meta-op assignment: @a X*= 10 → @a = @a X* 10
    if let Some((after_eq, meta, op)) = parse_meta_compound_assign_op(rest) {
        let (after_eq, _) = ws(after_eq)?;
        let (rest, rhs) = parse_assign_expr_or_comma(after_eq)?;
        // For scalar variables with Z-meta, fall back to plain compound assignment
        // since scalar Zip on single values is equivalent to the base operator.
        if meta == "Z"
            && sigil == b'$'
            && let Some(compound_op) = CompoundAssignOp::from_op_name(&op)
        {
            // A scalar's `Z+=` assigns as `+=` does.
            let stmt = super::written_compound_assignment_stmt(
                var_expr,
                compound_op,
                crate::ast::parsed::CompoundMeta::Zip,
                rhs,
            )?;
            return parse_statement_modifier(rest, stmt);
        }
        // `@a Z= rhs` (zip metaoperator on `=`) is element-wise assignment, not
        // `@a = (@a Z rhs)`; `@a X= rhs` crosses and stores. Only `X=` / `Z=`
        // (op `=`) are the typed assignment node -- `Z=>` / `Z+=` keep the
        // value-producing MetaOp path.
        if (meta == "Z" || meta == "X") && op == "=" {
            let kind = crate::ast::parsed::BracketedMeta::from_spelling(&meta)
                .ok_or_else(|| PError::expected("metaoperator"))?;
            let stmt = super::written_meta_assignment_stmt(var_expr, kind, 0, op, rhs)?;
            return parse_statement_modifier(rest, stmt);
        }
        // The reverse meta-operator assignment `$x R op= $y` assigns to its
        // RIGHT operand: `$y = $y op $x` (= `$x R op $y`). So `$x R~= $y` leaves
        // `$x` unchanged and sets `$y` to `$y ~ $x`, and `$x R op= <literal>`
        // dies with X::Assignment::RO because the literal is not a container.
        if meta == "R" {
            let assign = super::written_reverse_assignment(var_expr, &op, rhs)?;
            return parse_statement_modifier(rest, Stmt::Expr(assign));
        }
        // `@a X+= rhs` / `@a Z+= rhs` is the meta-operator applied to the
        // ASSIGNMENT infix `+=`, not to the plain infix `+` with an assignment
        // wrapped around it. Every right value accumulates into a left cell in
        // place, the left index slowest for `X`, and the left container keeps
        // its length. The old `@a = (@a X+ rhs)` lowering (which the comment at
        // the head of this block still described) instead produced the
        // flattened cross, growing a 2-element left container to 4:
        // `my @d = 1,2; @d X+= (10,20)` gave `[11, 21, 12, 22]` for rakudo's
        // `[31, 32]`.
        //
        // It was only ever right for `Z` at equal lengths, which is why `Z+=`
        // looked correct: `@a = (@a Z+ rhs)` drops the left's trailing cells,
        // so `my @c = 1,2,3; @c Z+= (10,20)` gave `[11, 22]` where rakudo keeps
        // the untouched `3`.
        //
        // The `op=` spelling of `MetaOp` is exactly what the bracket form
        // `@a X[+=] rhs` already produces, and the compiler lowers it to
        // `OpCode::MetaOpAssign`, which mutates the left cells and writes the
        // container back itself. So this is an expression statement and not a
        // `Stmt::Assign`: an outer assignment would store the per-op result Seq
        // over the container the opcode just mutated.
        //
        // A `%` left takes the same path: its values are pairs, so the
        // operator refuses them as in rakudo.
        if (meta == "X" || meta == "Z") && op != "=" {
            let expr = Expr::MetaOp {
                meta,
                op: format!("{op}="),
                left: Box::new(var_expr),
                right: Box::new(rhs),
            };
            return parse_statement_modifier(rest, Stmt::Expr(expr));
        }
        let expr = Expr::MetaOp {
            meta,
            op,
            left: Box::new(var_expr),
            right: Box::new(rhs),
        };
        let stmt = Stmt::Assign {
            name,
            expr,
            op: AssignOp::Assign,
            target_is_sigilless: false,
        };
        return parse_statement_modifier(rest, stmt);
    }

    // Set operator compound assignment: $s (|)= 5 → $s = $s (|) 5
    if let Some((stripped, spelling)) = parse_set_compound_assign_op(rest) {
        let (rest, _) = ws(stripped)?;
        let (rest, rhs) = parse_assign_expr_or_comma(rest).map_err(|err| PError {
            messages: merge_expected_messages(
                "expected right-hand expression after set compound assignment",
                &err.messages,
            ),
            remaining_len: err.remaining_len.or(Some(rest.len())),
            exception: err.exception,
        })?;
        let stmt = Stmt::Expr(super::written_set_assignment(var_expr, spelling, rhs));
        return parse_statement_modifier(rest, stmt);
    }

    if let Some((stripped, op)) = parse_compound_assign_op(rest) {
        let (rest, _) = ws(stripped)?;
        // The loose word-logicals bind looser than the compound assignment:
        // `$x += 5 and 6` is `($x += 5) and 6`. Parse the RHS no-word-logical and
        // re-attach a trailing tail below.
        // Unless the base operator is as loose as the comma (`,=`), a
        // compound assignment has item-assignment precedence: `$x += 1, 2` is
        // `($x += 1), 2`. That is a comma-list statement, which the
        // expression grammar builds (#9566) -- so decline here.
        if !matches!(op, CompoundAssignOp::Comma)
            && let Ok((after_item, _)) = crate::parser::expr::item_level_expr(rest)
            && let Ok((after_ws, _)) = ws(after_item)
            && after_ws.starts_with(',')
            && !after_ws.starts_with(",,")
        {
            return Err(PError::expected("assignment"));
        }
        let (rest, rhs) =
            parse_assign_expr_or_comma_no_word_logical(rest).map_err(|err| PError {
                messages: merge_expected_messages(
                    "expected right-hand expression after compound assignment",
                    &err.messages,
                ),
                remaining_len: err.remaining_len.or(Some(rest.len())),
                exception: err.exception,
            })?;
        // Use the sigil-appropriate lvalue expression so `%h ,= %g` / `@a ,= 3`
        // read the current container as a Hash/Array (not a scalar `Var("%h")`),
        // giving the comma operator the two containers to merge/append.
        // `//=` / `||=` / `&&=` on a plain scalar must not store when the short
        // circuit keeps the current value (see
        // `short_circuit_compound_assign_expr`).
        let plain = crate::ast::parsed::CompoundMeta::Plain;
        let assign = if matches!(op, CompoundAssignOp::Comma) {
            super::written_compound_assignment(var_expr, op, plain, rhs)?
        } else {
            try_wrap_list_infix_left_operand(rhs, SourceOf::Assignment, |rhs| {
                super::written_compound_assignment(var_expr, op, plain, rhs)
            })?
        };
        crate::parser::expr::precedence::check_self_referential_assign(
            input,
            Some(char::from(sigil)),
            op,
        )?;
        let (rest, expr) =
            crate::parser::stmt::word_logical_split::wrap_trailing_word_logical_expr(rest, assign)?;
        return parse_statement_modifier(rest, Stmt::Expr(expr));
    }
    if let Some((stripped, op_name)) = parse_custom_compound_assign_op(rest) {
        let (rest, _) = ws(stripped)?;
        let (rest, rhs) =
            parse_assign_expr_or_comma_no_word_logical(rest).map_err(|err| PError {
                messages: merge_expected_messages(
                    "expected right-hand expression after compound assignment",
                    &err.messages,
                ),
                remaining_len: err.remaining_len.or(Some(rest.len())),
                exception: err.exception,
            })?;
        let (rest, expr) =
            crate::parser::stmt::word_logical_split::wrap_trailing_word_logical_expr(
                rest,
                super::written_routine_compound_assignment(var_expr, op_name, rhs)?,
            )?;
        return parse_statement_modifier(rest, Stmt::Expr(expr));
    }

    // Mutating method call: $x.=method or $x .= method(args)
    if let Some(stripped) = rest.strip_prefix(".=") {
        let (stripped, _) = ws(stripped)?;
        let name_for_seed = name.clone();
        let var_expr = if sigil == b'@' {
            Expr::ArrayVar(var)
        } else if sigil == b'%' {
            Expr::HashVar(var)
        } else {
            Expr::Var(var)
        };
        // Check for quoted method name: .="method"() or .='method'()
        if let Some((r_after_quote, qname)) = parse_called_quoted_method_name(stripped)? {
            let (r_after_quote, _) = ws(r_after_quote)?;
            let (r_final, args) = if r_after_quote.starts_with('(') {
                let (r2, _) = parse_char(r_after_quote, '(')?;
                let (r2, _) = ws(r2)?;
                let (r2, a) = parse_call_arg_list(r2)?;
                let (r2, _) = ws(r2)?;
                let (r2, _) = parse_char(r2, ')')?;
                (r2, a)
            } else {
                (r_after_quote, vec![])
            };
            let method_expr = match qname {
                QuotedMethodName::Static(mname) => Expr::MethodCall {
                    target: Box::new(var_expr),
                    name: Symbol::intern(&mname),
                    args,
                    modifier: None,
                    quoted: true,
                    sugar: false,
                },
                QuotedMethodName::Dynamic(name_expr) => Expr::DynamicMethodCall {
                    target: Box::new(var_expr),
                    name_expr: Box::new(name_expr),
                    args,
                    modifier: None,
                    quoted: true,
                },
            };
            let (r_final, method_expr) = super::absorb_dotty_call_adverbs(r_final, method_expr)?;
            let (r_final, stmt) =
                dot_assign_with_postfix(r_final, dot_assign_stmt(name, method_expr))?;
            let (r_final, stmt) =
                crate::parser::stmt::word_logical_split::wrap_trailing_word_logical(
                    r_final,
                    stmt,
                    crate::parser::stmt::word_logical_split::seed_read_expr(&name_for_seed),
                )?;
            return parse_statement_modifier(r_final, stmt);
        }
        // `@a .= [1]`: a postcircumfix as the call (#22962).
        if stripped.starts_with(['[', '{', '<', '('])
            && !stripped.starts_with("<<")
            && !stripped.starts_with("<=")
        {
            let (r, expr) = crate::parser::expr::parse_dot_assign(stripped, var_expr)?;
            return parse_statement_modifier(r, Stmt::Expr(expr));
        }
        let (r, method_name) = take_while1(stripped, |c: char| {
            c.is_alphanumeric() || c == '_' || c == '-'
        })
        .map_err(|err| PError {
            messages: merge_expected_messages("expected method name after '.='", &err.messages),
            remaining_len: err.remaining_len.or(Some(stripped.len())),
            exception: err.exception,
        })?;
        // `$x .= Int::abs`: a qualified method name (#22962).
        let (r, method_name) = match r.strip_prefix("::") {
            Some(after) if after.starts_with(crate::parser::helpers::is_raku_identifier_start) => {
                let (r2, tail) =
                    crate::parser::primary::var::parse_qualified_ident_with_hyphens(after)?;
                (r2, format!("{method_name}::{tail}"))
            }
            _ => (r, method_name.to_string()),
        };
        let r_before_ws = r;
        let (r, _) = ws(r)?;
        let (r, args) = if r.starts_with('(') {
            let (r, _) = parse_char(r, '(')?;
            let (r, _) = ws(r)?;
            let (r, a) = parse_call_arg_list(r).map_err(|err| PError {
                messages: merge_expected_messages("expected method call arguments", &err.messages),
                remaining_len: err.remaining_len.or(Some(r.len())),
                exception: err.exception,
            })?;
            let (r, _) = ws(r)?;
            let (r, _) = parse_char(r, ')')?;
            (r, a)
        } else if r_before_ws.starts_with(':') && !r_before_ws.starts_with("::") {
            // Colon-arg syntax: .=method: arg, arg2 (no space before colon)
            crate::parser::stmt::assign::parse_colon_args(r_before_ws)?
        } else if r.starts_with(':') && !r.starts_with("::") {
            // Fake-infix adverb form: .=method :key<val> (space before colon)
            let mut args = Vec::new();
            let mut r_inner = r;
            while r_inner.starts_with(':') && !r_inner.starts_with("::") {
                if let Ok((r2, arg)) = crate::parser::primary::misc::colonpair_expr(r_inner) {
                    args.push(arg);
                    let (r3, _) = ws(r2)?;
                    r_inner = r3;
                } else {
                    break;
                }
            }
            (r_inner, args)
        } else {
            (r, Vec::new())
        };
        let r_after_call = if r_before_ws.trim_start().len() == r.len() {
            r_before_ws
        } else {
            r
        };
        // A chained `.=` (`$s .= uc .= flip`) must be handled by the expression
        // postfix loop, which threads each step's lvalue back through the next
        // `.=` (`do { $s = $s.uc; $s = $s.flip }`). The statement shortcut here
        // only lowers a single `.= method`, so bail to the expression-statement
        // fallback when another `.=` follows rather than mis-parsing the tail as a
        // bare topic `$_ .= ...`.
        {
            let (r_peek, _) = ws(r)?;
            if r_peek.starts_with(".=") {
                return Err(PError::expected("chained .= (handled as expression)"));
            }
            if crate::parser::stmt::simple_expr_stmt::infix_follows_call(r_after_call) {
                return Err(PError::expected("infix after .= (handled as expression)"));
            }
        }
        let expr = Expr::MethodCall {
            target: Box::new(var_expr),
            name: Symbol::intern(&method_name),
            args,
            modifier: None,
            quoted: false,
            sugar: false,
        };
        // The statement-level shortcut parses `.=method` directly so the
        // lvalue writeback stays visible to the compiler. Only that first
        // method is the mutator: a further postfix applies to the
        // assignment's result, as in rakudo (`$x .= uc.flip` stores `$x.uc`;
        // `$c .= new.add(2)` stores the new object, then calls `.add` on it).
        // `$_ .= meth`: the topic metaop is an `Expr::TopicDotAssign`
        // so it can reassign a read-only whole-container topic while a plain
        // `$_ = ...` still throws X::Assignment::RO.
        let (r, expr) = super::absorb_dotty_call_adverbs(r, expr)?;
        let stmt = dot_assign_with_postfix(r, dot_assign_stmt(name, expr))?;
        let (r, stmt) = stmt;
        // `$x .= new: ... andthen ...` is `($x .= new(...)) andthen ...`.
        let (r, stmt) = crate::parser::stmt::word_logical_split::wrap_trailing_word_logical(
            r,
            stmt,
            crate::parser::stmt::word_logical_split::seed_read_expr(&name_for_seed),
        )?;
        return parse_statement_modifier(r, stmt);
    }

    // Detect Perl 5 =~ braino: only when followed by space or m/ (not =~$var which is = ~$var)
    if rest.starts_with("=~") && !rest.starts_with("=~=") && !rest.starts_with("=:=") {
        let after = &rest[2..];
        if after.starts_with(' ')
            || after.starts_with('\t')
            || after.starts_with("m/")
            || after.starts_with("m ")
        {
            return Err(PError::obsolete_at(
                "=~ to do pattern matching",
                "~~",
                after,
            ));
        }
    }
    // Simple assignment
    if let Some((stripped, negate)) = super::strip_atomic_compound_assign(rest) {
        let (rest, _) = ws(stripped)?;
        let (rest, rhs) = parse_assign_expr_or_comma(rest).map_err(|err| PError {
            messages: merge_expected_messages(
                "expected right-hand expression after atomic compound assignment",
                &err.messages,
            ),
            remaining_len: err.remaining_len.or(Some(rest.len())),
            exception: err.exception,
        })?;
        let stmt = Stmt::Expr(super::atomic_compound_call(Expr::Var(name), rhs, negate));
        return parse_statement_modifier(rest, stmt);
    }

    // $/ = "string" or $/ = 'string' is rejected as a P5-ism
    // ($/ = Nil, $/ = 42, etc. are allowed)
    if name == "/"
        && rest.starts_with('=')
        && !rest.starts_with("==")
        && !rest.starts_with("=>")
        && !rest.starts_with("=:")
    {
        let rhs_rest = rest[1..].trim_start();
        if rhs_rest.starts_with('"') || rhs_rest.starts_with('\'') {
            return Err(PError::fatal(
                "X::Syntax::Perl5Var: Unsupported use of $/ variable; in Raku please use the filehandle's .nl-in attribute".to_string(),
            ));
        }
    }

    if (rest.starts_with('=') && !rest.starts_with("==") && !rest.starts_with("=>"))
        || rest.starts_with("⚛=")
    {
        let atomic_rest = super::strip_atomic_store_assign(rest);
        let is_atomic = atomic_rest.is_some();
        let rest = atomic_rest.unwrap_or_else(|| &rest[1..]);
        let (rest, _) = ws(rest)?;

        // Item assignment (`=`) to a scalar variable binds TIGHTER than the comma
        // operator: `$x = 1, 2` parses as `($x = 1), 2`, so only the first element
        // is assigned and the remaining elements form a (sink-context) list. The
        // parenthesized form `$x = (1, 2)` is a single grouped operand and is
        // assigned whole — and that distinction is *only* available here at parse
        // time, since both collapse to the same `ArrayLiteral` in the AST. List
        // assignment to an `@`/`%` container keeps the comma-absorbing RHS so
        // `@x = 1, 2, 3` assigns the whole list. Atomic `⚛=` is always a scalar
        // store and is handled below.
        if sigil == b'$' && !is_atomic {
            // Parse the RHS at a precedence that stops before the loose
            // word-logicals: `$x = 1 and 2` is `($x = 1) and 2` (they are looser
            // than item assignment). Any trailing `... and ...` is re-attached by
            // `wrap_trailing_word_logical` below.
            let (after_rhs, rhs) = expression_no_word_logical(rest).map_err(|err| PError {
                messages: merge_expected_messages(
                    "expected right-hand expression after '='",
                    &err.messages,
                ),
                remaining_len: err.remaining_len.or(Some(rest.len())),
                exception: err.exception,
            })?;
            let (after_rhs, rhs) = super::sink::with_block_argument(rest, after_rhs, rhs);
            let assign_expr = wrap_list_infix_left_operand(rhs, SourceOf::Assignment, |value| {
                super::written_assignment(written_target(&var_expr), value)
            });
            let (after_ws, _) = ws(after_rhs)?;
            if after_ws.starts_with(',') && !after_ws.starts_with(",,") {
                // `($x = rhs), <rest...>` — assign the first element, sink the rest.
                let mut items = vec![assign_expr];
                let mut spans = vec![(input, after_rhs)];
                let mut r = after_ws;
                while r.starts_with(',') && !r.starts_with(",,") {
                    let (r2, _) = parse_char(r, ',')?;
                    let (r2, _) = ws(r2)?;
                    if r2.is_empty() || r2.starts_with(';') || r2.starts_with(['}', ')', ']']) {
                        r = r2;
                        break;
                    }
                    let start = r2;
                    let (r2, next) = expression_no_word_logical(r2)?;
                    items.push(next);
                    spans.push((start, r2));
                    let (r2, _) = ws(r2)?;
                    r = r2;
                }
                crate::parser::primary::sunk_spans::note_list(&spans);
                let list = comma_items_expr(items);
                let (r, expr) =
                    crate::parser::stmt::word_logical_split::wrap_trailing_word_logical_expr(
                        r, list,
                    )?;
                return parse_statement_modifier(r, Stmt::Expr(expr));
            }
            let (after_rhs, expr) =
                crate::parser::stmt::word_logical_split::wrap_trailing_word_logical_expr(
                    after_rhs,
                    assign_expr,
                )?;
            return parse_statement_modifier(after_rhs, Stmt::Expr(expr));
        }

        let (rest, expr) =
            parse_assign_expr_or_comma_no_word_logical(rest).map_err(|err| PError {
                messages: merge_expected_messages(
                    "expected right-hand expression after '='",
                    &err.messages,
                ),
                remaining_len: err.remaining_len.or(Some(rest.len())),
                exception: err.exception,
            })?;
        if is_atomic {
            let stmt = Stmt::Expr(crate::ast::atomic_op::store_var(name, expr));
            return parse_statement_modifier(rest, stmt);
        }
        let (rest, stmt) = assignment_statement(rest, written_target(&var_expr), expr)?;
        return parse_statement_modifier(rest, stmt);
    }
    // Binding (:= or ::=)
    if let Some(stripped) = rest.strip_prefix("::=").or_else(|| rest.strip_prefix(":=")) {
        let (rest, _) = ws(stripped)?;
        // Use the assign-aware RHS parser (like every other branch here) so a
        // chained bind whose next lvalue is indexed — `$c := %h<k> := 5` — parses:
        // `try_parse_assign_expr` recognizes the trailing `%h<k> := 5` indexed
        // bind, which a plain expression parser would leave behind. (Fasta binds
        // `$current := %labels{.substr(1)} := my str @`.)
        // `:=` is item-assignment precedence, so a loose word-logical ends the
        // source and applies to the bind (`$x := 5 andthen 7`, #18938).
        let (rest, expr) =
            parse_assign_expr_or_comma_no_word_logical(rest).map_err(|err| PError {
                messages: merge_expected_messages(
                    "expected right-hand expression after ':='",
                    &err.messages,
                ),
                remaining_len: err.remaining_len.or(Some(rest.len())),
                exception: err.exception,
            })?;
        let seed = crate::parser::stmt::word_logical_split::seed_read_expr(&name);
        let stmt = Stmt::Assign {
            name,
            expr,
            op: AssignOp::Bind,
            target_is_sigilless: false,
        };
        let (rest, stmt) =
            crate::parser::stmt::word_logical_split::wrap_trailing_word_logical(rest, stmt, seed)?;
        return parse_statement_modifier(rest, stmt);
    }

    Err(PError::expected("assignment"))
}

/// The variable an assignment statement names, as the expression grammar
/// reads it: `&f` is a code variable.
// Cost: O(|name|).
fn written_target(var_expr: &Expr) -> Expr {
    match var_expr {
        Expr::Var(name) if name.starts_with('&') => Expr::CodeVar(name[1..].to_string()),
        other => other.clone(),
    }
}

/// Whether `source`, read after the `=` of an item assignment, ends in an infix
/// looser than that assignment: a zip or cross, a sequence (`1 ... 5`) or a
/// `minmax`. Parentheses are kept as `Expr::Grouped`, so an operator inside them
/// is not one.
// Cost: O(1).
fn is_list_infix_source(source: &Expr) -> bool {
    match source {
        // `$r = @a X+= 3`: an assignment operator, as tight as the `=`.
        Expr::MetaOp { meta, op, .. } => {
            matches!(meta.as_str(), "X" | "Z" | "S")
                && !crate::rakuast::function_meta::is_assignment_op(op)
        }
        Expr::InfixFunc { name, .. } => {
            name == "minmax" || matches!(name.trim_matches('^'), "..." | "…")
        }
        // `1 ^... 5` is the sequence without its first element.
        // Any other call around one is a statement prefix (`lazy 1 ... 5`).
        Expr::MethodCall { target, name, .. } => name.as_str() == "skip" && is_sequence(target),
        Expr::Spelled(spelled) => {
            matches!(
                spelled.spelling,
                crate::ast::spelled::Spelling::LeftExclusiveSequence(_)
            )
        }
        _ => is_sequence(source),
    }
}

/// What reads the source of an item assignment.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(in crate::parser) enum SourceOf {
    /// The `=` operator: a left-associative infix of its level ends the source.
    Assignment,
    /// The initializer of a declaration: it takes the infixes of that level.
    Initializer,
}

impl SourceOf {
    /// [`is_list_infix_source`], or an infix declared looser than the `=`
    /// (`$x = 1 xy 2` is `($x = 1) xy 2`).
    // Cost: O(s), s = enclosing parser scopes, for a call of a declared infix.
    pub(in crate::parser) fn ends_in(self, source: &Expr) -> bool {
        use crate::parser::stmt::simple::{
            PREC_ITEM_ASSIGNMENT, lookup_custom_infix_precedence, lookup_user_infix_assoc,
        };
        let Expr::InfixFunc { name, .. } = source else {
            return is_list_infix_source(source);
        };
        is_list_infix_source(source)
            || lookup_custom_infix_precedence(name).is_some_and(|level| {
                level < PREC_ITEM_ASSIGNMENT
                    || level == PREC_ITEM_ASSIGNMENT
                        && self == SourceOf::Assignment
                        && lookup_user_infix_assoc(name).as_deref() != Some("right")
            })
    }
}

/// Whether `expr` is a `...` or `...^`, written without parentheses.
// Cost: O(1).
fn is_sequence(expr: &Expr) -> bool {
    matches!(
        expr,
        Expr::Binary {
            op: TokenKind::DotDotDot | TokenKind::DotDotDotCaret,
            ..
        }
    )
}

/// List infixes bind looser than item assignment: `$s = 1 ... 5` is
/// `($s = 1) ... 5`. Place the assignment at the left edge of that infix chain,
/// without crossing a parenthesis.
// Cost: O(d), d = list infixes down the left edge.
pub(in crate::parser) fn wrap_list_infix_left_operand(
    source: Expr,
    of: SourceOf,
    wrap: impl FnOnce(Expr) -> Expr,
) -> Expr {
    let wrapped: Result<Expr, std::convert::Infallible> =
        try_wrap_list_infix_left_operand(source, of, |value| Ok(wrap(value)));
    match wrapped {
        Ok(expr) => expr,
    }
}

/// [`wrap_list_infix_left_operand`] for an assignment that may be refused.
// Cost: O(d), d = list infixes down the left edge.
pub(in crate::parser) fn try_wrap_list_infix_left_operand<E>(
    mut source: Expr,
    of: SourceOf,
    wrap: impl FnOnce(Expr) -> Result<Expr, E>,
) -> Result<Expr, E> {
    let operand = leftmost_list_infix_operand(&mut source, of);
    let value = std::mem::replace(operand, Expr::Literal(crate::ast::Literal::NIL));
    *operand = wrap(value)?;
    Ok(source)
}

/// The operand at the left edge of a chain of list infixes; `source` itself
/// when it is none.
// Cost: O(d), d = list infixes down the left edge.
fn leftmost_list_infix_operand(source: &mut Expr, of: SourceOf) -> &mut Expr {
    let mut operand = source;
    while of.ends_in(operand) {
        operand = match operand {
            Expr::MetaOp { left, .. }
            | Expr::InfixFunc { left, .. }
            | Expr::Binary { left, .. } => left,
            Expr::MethodCall { target, .. } => target,
            Expr::Spelled(spelled) => &mut spelled.expr,
            other => return other,
        };
    }
    operand
}

/// The list of the comma-separated `items`, each parsed on its own. A list infix
/// is looser than the comma, so one in an item takes every item before it as its
/// left operand and every one after it as its right (`1, 2 ... 5, 9`).
// Cost: O(n), n = items.
pub(in crate::parser) fn comma_items_expr(items: Vec<Expr>) -> Expr {
    fn operand(mut items: Vec<Expr>) -> Expr {
        match items.len() {
            1 => items.remove(0),
            _ => Expr::ArrayLiteral(items),
        }
    }
    if !items.iter().any(is_list_infix_source) {
        return Expr::ArrayLiteral(items);
    }
    let mut infix: Option<Expr> = None;
    let mut pending: Vec<Expr> = Vec::new();
    for mut item in items {
        if !is_list_infix_source(&item) {
            pending.push(item);
            continue;
        }
        let first = leftmost_list_infix_operand(&mut item, SourceOf::Initializer);
        pending.push(std::mem::replace(
            first,
            Expr::Literal(crate::ast::Literal::NIL),
        ));
        let left = operand(std::mem::take(&mut pending));
        *first = match infix.take() {
            None => left,
            Some(whole) => with_right_operand(whole, left),
        };
        pending.push(take_right_operand(&mut item));
        infix = Some(item);
    }
    match infix {
        Some(whole) => with_right_operand(whole, operand(pending)),
        None => Expr::ArrayLiteral(pending),
    }
}

/// The right operand of a list infix [`is_list_infix_source`] accepts, or
/// `source` itself when it is none.
// Cost: O(1).
fn list_infix_right_operand(source: &mut Expr) -> &mut Expr {
    let mut infix = source;
    loop {
        infix = match infix {
            Expr::MethodCall { target, .. } => target,
            Expr::Spelled(spelled) => &mut spelled.expr,
            Expr::MetaOp { right, .. } | Expr::Binary { right, .. } => return right,
            Expr::InfixFunc { right, .. } => {
                if right.is_empty() {
                    right.push(Expr::Literal(crate::ast::Literal::NIL));
                }
                let last = right.len() - 1;
                return &mut right[last];
            }
            other => return other,
        };
    }
}

// Cost: O(1).
fn take_right_operand(source: &mut Expr) -> Expr {
    std::mem::replace(
        list_infix_right_operand(source),
        Expr::Literal(crate::ast::Literal::NIL),
    )
}

// Cost: O(1).
fn with_right_operand(mut source: Expr, right: Expr) -> Expr {
    *list_infix_right_operand(&mut source) = right;
    source
}

/// What an attribute's `= source` initializes it with: the part before the
/// first list infix (`has $.x = 1 ... 5`).
// Cost: O(d), d = list infixes down the left edge.
pub(in crate::parser) fn item_initializer(mut source: Expr) -> Expr {
    std::mem::replace(
        leftmost_list_infix_operand(&mut source, SourceOf::Initializer),
        Expr::Literal(crate::ast::Literal::NIL),
    )
}

/// `TARGET = SOURCE` as a statement, with a loose word-logical tail
/// (`$x = 1 and say 2`). A `.AST` parse keeps it as the one expression
/// rakudo has, `ApplyInfix(assignment, and, …)`; any other parse runs the
/// assignment as a statement and the tail over a re-read of `seed`.
// Cost: O(n), n = size of the target, source and tail.
fn assignment_statement(rest: &str, target: Expr, source: Expr) -> PResult<'_, Stmt> {
    let (rest, expr) = crate::parser::stmt::word_logical_split::wrap_trailing_word_logical_expr(
        rest,
        super::written_assignment(target, source),
    )?;
    Ok((rest, Stmt::Expr(expr)))
}

/// The statement `NAME .= meth`: the topic form for `$_`, otherwise the same
/// marked `.=` expansion the expression form builds, so the RakuAST conversion
/// sees one shape whichever way the parser reached it.
/// Continue the postfix chain after a statement-level `.=` over the
/// assignment's result (`$x .= meth.more` is `($x .= meth).more`).
// Cost: O(n), n = length of the postfix chain parsed.
fn dot_assign_with_postfix(input: &str, stmt: Stmt) -> PResult<'_, Stmt> {
    let Stmt::Expr(assign) = stmt else {
        return Ok((input, stmt));
    };
    let (rest, expr) = crate::parser::expr::postfix_expr_continue(input, assign)?;
    Ok((rest, Stmt::Expr(expr)))
}

fn dot_assign_stmt(name: String, method_call: Expr) -> Stmt {
    Stmt::Expr(super::written_dotty_assignment(
        crate::rakuast::dotty_assign::dot_assign_target(&name),
        method_call,
    ))
}
