use super::super::super::expr::{expression, expression_no_word_logical};
use super::super::super::helpers::ws;
use super::super::super::parse_result::{PError, PResult, merge_expected_messages, parse_char};
use super::super::assign::SourceOf;
use super::super::assign::parse_assign_expr_or_comma_no_word_logical;
use super::super::keyword;
use super::helpers::shaped_array_new_with_data_expr;
use super::my_decl::MyDeclState;
use super::{
    consume_scalar_decl_trailing_comma, default_decl_expr, parse_assign_expr_or_comma,
    parse_comma_chained_decls, parse_statement_modifier, rewrite_decl_assignment_or_chain,
    will_decl,
};
use crate::ast::{AssignOp, Expr, Stmt};
use crate::symbol::Symbol;

/// Handle the assignment/binding/default portion of a `my`/`our`/`state`
/// variable declaration, after the variable name, type constraint, and
/// traits have been parsed. `declared` is the source from the name on.
pub(super) fn my_decl_assign_or_default<'a>(
    input: &'a str,
    declared: &str,
    s: MyDeclState,
) -> PResult<'a, Stmt> {
    let rest = input;

    // Keep a declaration feed intact until compiler lowering, like `==> my @a`.
    if let Some(rest) = rest
        .strip_prefix("<==")
        .or_else(|| rest.strip_prefix("<<=="))
    {
        let (rest, _) = ws(rest)?;
        let (rest, source) = parse_assign_expr_or_comma(rest)?;
        let expr = default_decl_expr(
            s.is_array,
            s.is_hash,
            s.shape_dims.as_deref(),
            s.type_constraint.as_deref(),
        );
        let stmt = Stmt::VarDecl {
            anonymous: s.anonymous,
            name: s.name,
            expr,
            type_constraint: s.type_constraint,
            is_state: s.is_state,
            is_our: s.is_our,
            is_dynamic: s.has_dynamic_trait,
            is_export: s.has_export_trait,
            export_tags: s.export_tags,
            custom_traits: s.custom_traits,
            marks: s.marks,
            has_initializer: false,
            constant: None,
            bind: None,
            where_constraint: s.where_constraint,
        };
        let stmt = Stmt::Expr(Expr::Feed {
            source: Box::new(source),
            sink: Box::new(Expr::DoStmt(Box::new(stmt))),
            append: input.starts_with("<<=="),
            left_is_source: false,
        });
        if s.apply_modifier {
            return parse_statement_modifier(rest, stmt);
        }
        return Ok((rest, stmt));
    }

    // Compound assignment
    if let Some((stripped, op)) = super::super::assign::parse_compound_assign_op(rest) {
        let op = op.symbol().trim_end_matches('=').to_string();
        return handle_compound_assign(stripped, s, DeclCompoundOp::Infix(op));
    }
    // `my @a Z= rhs` — a zip metaoperator assignment right after a declaration.
    // Declare `@a` (with its shaped/default init) in a scopeless block, then
    // element-wise-assign `rhs` into it via `__mutsu_zip_assign`. This is the
    // only way to flat-fill a shaped array (`my int @a[2;3] Z= 0..5`), since
    // plain `=` to a shaped array is `X::Assignment::ToShaped`. Only `Z=`
    // (op `=`) is handled here; `Z=>`/`Z+=` fall through to the value paths.
    // Checked BEFORE `parse_custom_compound_assign_op`, which would otherwise
    // treat the leading `Z` as a user-defined `Z=` operator.
    if let Some((stripped, meta, op)) = super::super::assign::parse_meta_compound_assign_op(rest)
        && meta == "Z"
        && op == "="
    {
        return handle_compound_assign(stripped, s, DeclCompoundOp::ZipAssign);
    }
    // `my $s ∪= 2` / `my $s (|)= 2`: a set operator's assignment form on a
    // fresh declaration (#22991).
    if let Some((stripped, op_name)) = set_compound_assign_op(rest) {
        return handle_compound_assign(stripped, s, DeclCompoundOp::Infix(op_name));
    }
    if let Some((stripped, op_name)) = super::super::assign::parse_custom_compound_assign_op(rest) {
        return handle_compound_assign(stripped, s, DeclCompoundOp::Infix(op_name));
    }

    // Assignment
    if let Some(after) = super::super::assign::after_item_assign(rest) {
        return handle_simple_assign(after, s, true);
    }
    if rest.starts_with('=') && !rest.starts_with("==") && !rest.starts_with("=>") {
        return handle_simple_assign(&rest[1..], s, false);
    }

    // `my $qu ⚛= $!queue-unblock;` (Async::Workers) — an atomic store used as a
    // declaration's initializer. On a variable the declaration is only now
    // bringing into existence there is nothing to be atomic against: no other
    // thread can hold a reference to it yet, so this is an ordinary
    // initialization and rakudo treats it as one. Later `⚛` operations on the
    // name still go through the atomic machinery, exactly as they do after a
    // plain `my atomicint $i = 5`.
    if let Some(stripped) = rest.strip_prefix("⚛=") {
        return handle_simple_assign(stripped, s, false);
    }

    // Method-call-assign .= in declaration: my Type $var .= method(args)
    if let Some(stripped) = rest.strip_prefix(".=") {
        return handle_method_call_assign(stripped, s);
    }

    // Dotted postcircumfix on the just-declared variable:
    // `my @a.[2] = 42` / `my @a.{k} = v` is `(my @a).[2] = 42` — it just calls
    // `postcircumfix:<[ ]>`, no shaped array is created. Declare the variable and
    // apply the subscript (assignment) in a scopeless SyntheticBlock so the
    // declaration lands in the enclosing scope. Handles the unspace form too
    // (`my @a\  .[2]`).
    {
        let after_unspace = rest.strip_prefix('\\').map(str::trim_start).unwrap_or(rest);
        if after_unspace.starts_with(".[")
            || after_unspace.starts_with(".{")
            || after_unspace.starts_with(".<")
        {
            let base = declared_var_expr(&s.name);
            let (r2, lhs) = super::super::super::expr::postfix_expr_continue(rest, base)?;
            let (r2, _) = ws(r2)?;
            let decl_expr = default_decl_expr(
                s.is_array,
                s.is_hash,
                s.shape_dims.as_deref(),
                s.type_constraint.as_deref(),
            );
            let decl = Stmt::VarDecl {
                anonymous: s.anonymous,
                name: s.name.clone(),
                expr: decl_expr,
                type_constraint: s.type_constraint.clone(),
                is_state: s.is_state,
                is_our: s.is_our,
                is_dynamic: s.has_dynamic_trait,
                is_export: s.has_export_trait,
                export_tags: s.export_tags.clone(),
                custom_traits: s.custom_traits.clone(),
                marks: s.marks.clone(),
                has_initializer: false,
                constant: None,
                bind: None,
                where_constraint: s.where_constraint.clone(),
            };
            let (r3, tail_expr) =
                if r2.starts_with('=') && !r2.starts_with("==") && !r2.starts_with("=>") {
                    let (r, _) = ws(&r2[1..])?;
                    let (r, rhs) = parse_assign_expr_or_comma(r)?;
                    (r, crate::parser::stmt::assign::written_assignment(lhs, rhs))
                } else {
                    (r2, lhs)
                };
            let block = crate::parser::stmt::word_logical_split::tail_stmt(decl, tail_expr);
            if s.apply_modifier {
                return parse_statement_modifier(r3, block);
            }
            return Ok((r3, block));
        }
        // Bare dotted method call directly on the just-declared variable:
        // `my Data::Generators::ResourceAccess $resources.instance;` calls
        // `.instance` on `$resources` (an undefined instance of the declared
        // type, since there is no initializer) and discards the result —
        // confirmed against `raku` directly, including for an untyped `my $x
        // .say;` (still `$x`, not the ambient `$_`). Without this arm, `rest`
        // is left untouched after the bare declaration and the leftover
        // `.instance` is independently parsed as a leading-dot call on the
        // *topic* by the general statement parser, which only coincidentally
        // "worked" when something else nearby happened to leave the topic
        // holding a compatible value.
        else if let Some(after_dot) = after_unspace.strip_prefix('.')
            && after_dot
                .chars()
                .next()
                .is_some_and(|c| c.is_alphabetic() || c == '_')
        {
            let base = declared_var_expr(&s.name);
            let (r2, call_expr) =
                super::super::super::expr::postfix_expr_continue(after_unspace, base)?;
            let decl_expr = default_decl_expr(
                s.is_array,
                s.is_hash,
                s.shape_dims.as_deref(),
                s.type_constraint.as_deref(),
            );
            let decl = Stmt::VarDecl {
                anonymous: s.anonymous,
                name: s.name.clone(),
                expr: decl_expr,
                type_constraint: s.type_constraint.clone(),
                is_state: s.is_state,
                is_our: s.is_our,
                is_dynamic: s.has_dynamic_trait,
                is_export: s.has_export_trait,
                export_tags: s.export_tags.clone(),
                custom_traits: s.custom_traits.clone(),
                marks: s.marks.clone(),
                has_initializer: false,
                constant: None,
                bind: None,
                where_constraint: s.where_constraint.clone(),
            };
            let block = crate::parser::stmt::word_logical_split::tail_stmt(decl, call_expr);
            if s.apply_modifier {
                return parse_statement_modifier(r2, block);
            }
            return Ok((r2, block));
        }
    }

    // Binding := or ::=
    if let Some(stripped) = rest.strip_prefix("::=").or_else(|| rest.strip_prefix(":=")) {
        // A shape builds the array, which a bind would replace.
        if s.shape_dims.is_some() {
            return Err(PError::no_bind_target(declared));
        }
        return handle_binding(stripped, s);
    }

    // No assignment — default value. A bare declaration may carry a postfix
    // statement modifier (`my $x if 0`, `my $x for @a`), so route through
    // `parse_statement_modifier` in statement context — it both attaches any
    // modifier and consumes the terminating `;`. In EXPRESSION context (e.g. a
    // feed sink `(1,2,3) ==> my @o; say @o`) the `;` terminates the *enclosing*
    // statement and must be left for it; eating it here swallows the following
    // statement into the expression (`say` then parses as an infix word on the
    // feed), so leave `rest` untouched there.
    super::definite_init::require_initializer(&s, declared)?;
    let expr = default_decl_expr(
        s.is_array,
        s.is_hash,
        s.shape_dims.as_deref(),
        super::seed_type(s.type_constraint.as_deref(), &s.custom_traits),
    );
    let stmt = Stmt::VarDecl {
        anonymous: s.anonymous,
        name: s.name.clone(),
        expr,
        type_constraint: s.type_constraint,
        is_state: s.is_state,
        is_our: s.is_our,
        is_dynamic: s.has_dynamic_trait,
        is_export: s.has_export_trait,
        export_tags: s.export_tags,
        custom_traits: s.custom_traits,
        marks: s.marks,
        has_initializer: false,
        constant: None,
        bind: None,
        where_constraint: s.where_constraint.clone(),
    };
    // A bare declaration may carry a `does`/`but` role mixin applied to the
    // freshly-declared container: `my @a does R1`, `my $x but Role`. Desugar to
    // the declaration followed by the in-place mixin expression on the variable
    // (the same `$var does Role` operator that works on an already-declared
    // variable). Without this, `does`/`but` here parses as a stray statement-
    // level `DoesDecl`, which is a no-op outside a class body.
    {
        let (after_ws, _) = ws(rest)?;
        let mixin = if let Some(r) = keyword("does", after_ws) {
            Some(("does", r))
        } else {
            keyword("but", after_ws).map(|r| ("but", r))
        };
        if let Some((op, r)) = mixin {
            if op == "does" {
                super::malformed_declarator::require_role_name(r)?;
            }
            let (r, _) = ws(r)?;
            // The role operand binds tighter than assignment: parse it at the
            // structural level so `R[Str] = <init>` is not swallowed as an
            // index-assign on `R`, then split the initializer back out.
            if let Ok((r2, role_operand)) = crate::parser::expr::structural_operand(r) {
                let role_rest = r2;
                let (r2, init_stmt) = {
                    let (after, _) = ws(r2)?;
                    let op = if after.starts_with(":=") {
                        Some((AssignOp::Bind, 2))
                    } else if after.starts_with('=')
                        && !after.starts_with("==")
                        && !after.starts_with("=>")
                    {
                        Some((AssignOp::Assign, 1))
                    } else {
                        None
                    };
                    match op {
                        Some((op, n)) => {
                            let (after, _) = ws(&after[n..])?;
                            let (after, init) = parse_assign_expr_or_comma_no_word_logical(after)?;
                            let assign = Stmt::Assign {
                                name: s.name.clone(),
                                expr: init,
                                op,
                                target_is_sigilless: false,
                            };
                            (after, Some(assign))
                        }
                        None => (r2, None),
                    }
                };
                let stmt = will_decl(stmt, &s.name, s.will_phasers)
                    .map_err(|message| PError::fatal_at(message, input))?;
                // Assign the initializer BEFORE mixing the role in: the `does`
                // desugar mixes the role into the value currently held by the
                // variable and writes it back, so a later assignment would drop
                // the mixin. Filling first, then mixing, keeps `Array+{R}`.
                let plain_init = match &init_stmt {
                    None => Some(None),
                    Some(Stmt::Assign {
                        expr,
                        op: AssignOp::Assign,
                        ..
                    }) => Some(Some(expr.clone())),
                    Some(_) => None,
                };
                let block = match (stmt, plain_init) {
                    (decl @ Stmt::VarDecl { .. }, Some(init))
                        if op == "does"
                            && crate::parser::stmt::simple::has_trait_handler(
                                crate::ast::var_does::HANDLER,
                            ) =>
                    {
                        let written = r[..r.len() - role_rest.len()].trim_end();
                        crate::ast::var_does::as_trait(decl, written, role_operand, init)
                    }
                    (decl @ Stmt::VarDecl { .. }, Some(init)) if op == "does" => {
                        crate::parser::stmt::control::parsed_block::finish(
                            crate::ast::parsed::ParsedStmt::DoesDecl {
                                decl: Box::new(decl),
                                role: role_operand,
                                init,
                            },
                        )
                        .map_err(PError::from_runtime)?
                    }
                    // `my $v but True` is `(my $v) but True`: one expression
                    // whose left operand is the declaration (#22962).
                    (stmt @ Stmt::VarDecl { .. }, Some(None)) if op == "but" => {
                        let seed = crate::parser::stmt::word_logical_split::seed_read_expr(&s.name);
                        crate::parser::stmt::word_logical_split::tail_stmt(
                            stmt,
                            Expr::Binary {
                                left: Box::new(seed),
                                op: crate::token_kind::TokenKind::Ident("but".to_string()),
                                right: Box::new(role_operand),
                                form: Default::default(),
                            },
                        )
                    }
                    (stmt, _) => {
                        crate::ast::var_does::expand(&s.name, stmt, op, role_operand, init_stmt)
                    }
                };
                if s.apply_modifier {
                    return parse_statement_modifier(r2, block);
                }
                return Ok((r2, block));
            }
        }
    }
    let stmt = will_decl(stmt, &s.name, s.will_phasers)
        .map_err(|message| PError::fatal_at(message, input))?;
    if s.apply_modifier {
        // A bare declaration followed by a loose word-logical (`my %h andthen
        // do { ... }`, `my $x orelse fail`): the word-logicals are looser than
        // the declarator, so this is `(my %h) andthen ...`. Re-attach the tail
        // seeded by a re-read of the fresh variable, exactly as the `=`
        // initializer path does (Net::HTTP's Transport.rakumod). Expression
        // context leaves the tail to the enclosing expression parser.
        let seed = crate::parser::stmt::word_logical_split::seed_read_expr(&s.name);
        let (rest, stmt) =
            crate::parser::stmt::word_logical_split::wrap_trailing_word_logical(rest, stmt, seed)?;
        return parse_statement_modifier(rest, stmt);
    }
    Ok((rest, stmt))
}

/// A set operator's assignment form (`∪=`, `(|)=`, ...) at the head of
/// `input`: the rest after the `=` and the operator's spelling.
// Cost: O(k), k = number of set operators.
fn set_compound_assign_op(input: &str) -> Option<(&str, String)> {
    crate::rakuast::compound::set::SET_COMPOUND_OPS
        .iter()
        .find_map(|(spelling, ..)| {
            let rest = input.strip_prefix(spelling)?.strip_prefix('=')?;
            (!rest.starts_with(['=', '>'])).then(|| (rest, (*spelling).to_string()))
        })
}

/// The operator of a declaration's compound assignment.
enum DeclCompoundOp {
    /// The base infix as written (`+`, `//`, a word or user infix such as
    /// `foo`): the declaration compound node (`ParsedStmt::DeclCompound`).
    Infix(String),
    /// `my @a Z= rhs`: element-wise assignment into the fresh container.
    ZipAssign,
}

/// Handle compound assignment operators (e.g. `my $x += expr`).
///
/// `my $x += 1, 2` is `(my $x += 1), 2`: a compound assignment has the
/// precedence of an item assignment, whatever the declared variable's sigil.
/// Only `,=` and `Z=` take the whole list.
// Cost: O(n), n = length of the source and of what follows it in the statement.
fn handle_compound_assign(stripped: &str, s: MyDeclState, op: DeclCompoundOp) -> PResult<'_, Stmt> {
    let takes_list = match &op {
        DeclCompoundOp::Infix(op) => op == ",",
        DeclCompoundOp::ZipAssign => true,
    };
    let (source, _) = ws(stripped)?;
    // The source stops before a loose word-logical, as a plain `=` does:
    // `my $x += 0 or die` is `(my $x += 0) or die`.
    let parsed = if takes_list {
        parse_assign_expr_or_comma_no_word_logical(source)
    } else {
        expression_no_word_logical(source)
            .map(|(rest, rhs)| crate::parser::stmt::assign::with_block_argument(source, rest, rhs))
    };
    let (rest, rhs) = parsed.map_err(|err| PError {
        messages: merge_expected_messages(
            "expected right-hand expression after compound assignment",
            &err.messages,
        ),
        remaining_len: err.remaining_len.or(Some(stripped.len())),
        exception: err.exception,
    })?;
    let decl_stmt = Stmt::VarDecl {
        anonymous: s.anonymous,
        name: s.name.clone(),
        expr: default_decl_expr(
            s.is_array,
            s.is_hash,
            s.shape_dims.as_deref(),
            super::seed_type(s.type_constraint.as_deref(), &s.custom_traits),
        ),
        type_constraint: s.type_constraint.clone(),
        is_state: s.is_state,
        is_our: s.is_our,
        is_dynamic: s.has_dynamic_trait,
        is_export: s.has_export_trait,
        export_tags: s.export_tags.clone(),
        custom_traits: s.custom_traits.clone(),
        marks: s.marks.clone(),
        has_initializer: false,
        constant: None,
        bind: None,
        where_constraint: s.where_constraint.clone(),
    };
    let op = match op {
        DeclCompoundOp::Infix(op) => op,
        DeclCompoundOp::ZipAssign => crate::rakuast::ZIP_ASSIGN.to_string(),
    };
    let declared = |source: Expr| {
        crate::parser::stmt::control::parsed_block::finish(
            crate::ast::parsed::ParsedStmt::DeclCompound {
                decl: Box::new(decl_stmt.clone()),
                op: op.clone(),
                source,
            },
        )
        .map_err(PError::from_runtime)
    };
    // `my $x += 1 ... 5` is `(my $x += 1) ... 5`.
    let stmt = if !takes_list && SourceOf::Assignment.ends_in(&rhs) {
        Stmt::Expr(super::super::assign::try_wrap_list_infix_left_operand(
            rhs,
            SourceOf::Assignment,
            |source| declared(source).map(|stmt| Expr::DoStmt(Box::new(stmt))),
        )?)
    } else {
        declared(rhs)?
    };
    if s.apply_modifier {
        use crate::parser::stmt::word_logical_split::{
            seed_read_expr, wrap_trailing_word_logical, wrap_trailing_word_logical_expr,
        };
        let (rest, stmt) = match stmt {
            Stmt::Expr(infix) => {
                let (rest, infix) = wrap_trailing_word_logical_expr(rest, infix)?;
                (rest, Stmt::Expr(infix))
            }
            stmt => wrap_trailing_word_logical(rest, stmt, seed_read_expr(&s.name))?,
        };
        if takes_list {
            return parse_statement_modifier(rest, stmt);
        }
        let (rest, stmt) = parse_comma_chained_decls(rest, stmt, true)?;
        let (rest, stmt) = consume_scalar_decl_trailing_comma(rest, stmt)?;
        return parse_statement_modifier(rest, stmt);
    }
    Ok((rest, stmt))
}

/// Handle simple assignment (`=`).
/// A declaration whose `=` is followed by *nothing readable* is
/// `X::Syntax::Malformed`, `what => 'initializer'` — raku's "Malformed
/// initializer" for `my $x = `. The `=` is the commit point: past it there is no
/// other reading of the text, so the error is *fatal* rather than a soft one
/// that lets the whole declaration alternative backtrack. Left soft, it reached
/// the parser's generic "Confused." and lost the class
/// (`roast/S04-statements/terminator.t`).
///
/// "Nothing readable" is the load-bearing part, and only `rhs_input` can tell us
/// so. An RHS that parsed *some* of itself before failing has already produced
/// the better diagnosis, and rakudo reports that one instead — `my @a = 1, => 2`
/// is `X::Syntax::InfixInTermPosition` and `my $foo = { given $bar { when Real
/// { 1 } ... } }` is plain `X::Syntax::Confused`, both of which this masked
/// when it converted every failure (`roast/S32-exceptions/misc2.t`,
/// `roast/S03-operators/ternary.t`). A fatal or already-classified error is
/// likewise left alone.
pub(super) fn malformed_initializer(err: PError, rhs_input: &str) -> PError {
    unreadable_value("initializer", err, rhs_input)
}

/// [`malformed_initializer`] for the value `what` names: `binding` after `:=`.
// Cost: O(1).
pub(super) fn unreadable_value(what: &str, err: PError, rhs_input: &str) -> PError {
    let failed_immediately = err.remaining_len.is_none_or(|len| len >= rhs_input.len());
    if err.exception.is_some() || err.is_fatal() || !failed_immediately {
        return err;
    }
    PError::malformed(what, rhs_input)
}

fn handle_simple_assign(input: &str, s: MyDeclState, item: bool) -> PResult<'_, Stmt> {
    let (rest, _) = ws(input)?;
    // Save flags before `s` is partially moved.
    // `my &f = A, B` assigns the list, as for an array.
    let is_scalar = item || !s.is_array && !s.is_hash && !s.name.starts_with('&');
    let var_name_for_leave = s.name.clone();
    // Scalar declarations stop at comma; array/hash consume the full comma list.
    // The RHS is parsed at a precedence that stops before the loose
    // word-logicals (`and`/`or`/`andthen`/...): in Raku they are looser than the
    // declaration's `=`, so `my $x = 1 and 2` is `(my $x = 1) and 2`.
    let rhs_input = rest;
    let (rest, expr) = if !is_scalar {
        parse_assign_expr_or_comma_no_word_logical(rest)
            .map_err(|e| malformed_initializer(e, rhs_input))?
    } else {
        let (rest, expr) =
            crate::parser::expr::precedence::brace_goal::with_comma_goal(true, || {
                expression_no_word_logical(rest)
            })
            .map_err(|e| malformed_initializer(e, rhs_input))?;
        crate::parser::stmt::assign::with_block_argument(rhs_input, rest, expr)
    };
    // Detect "two terms in a row" in an initializer (`my $x = 1 1`, `my @a = 1
    // 1`, `my %h = a=>1 2`): a pure-value RHS immediately followed on the same
    // line by another unambiguous term with no infix operator between them.
    // Mirrors the bare-statement check in `simple_expr_stmt/core.rs`; the
    // legitimate continuations here are the same base set (statement end,
    // block/paren/bracket close, a trailing comma list, a statement modifier)
    // — an initializer has no `where`/trait continuation of its own once past
    // the RHS (raku itself rejects `my $x = 1 where * > 0` the same way).
    {
        let rest_before_ws = rest;
        let (rest_trimmed, _) = ws(rest)?;
        let gap = &rest_before_ws[..rest_before_ws.len() - rest_trimmed.len()];
        let separated_by_newline = gap.contains('\n') || gap.contains('\r');
        if !separated_by_newline
            && crate::parser::term_boundary::is_pure_value_expr(&expr)
            && !rest_trimmed.is_empty()
            && !rest_trimmed.starts_with(';')
            && !rest_trimmed.starts_with('}')
            && !rest_trimmed.starts_with(')')
            && !rest_trimmed.starts_with(']')
            && !rest_trimmed.starts_with(',')
            && !crate::parser::stmt::modifier::is_stmt_modifier_keyword(rest_trimmed)
            && crate::parser::term_boundary::starts_with_unambiguous_term(rest_trimmed)
        {
            return Err(PError::fatal_at(
                "Confused. Two terms in a row".to_string(),
                rest_trimmed,
            ));
        }
    }
    // Capture a trailing word-logical tail, seeded by a re-read of the declared
    // variable. It is re-attached below as a scopeless `SyntheticBlock` second
    // statement: `my $x = 1 and 2` runs `my $x = 1`, then `$x and 2`. A
    // declaration inside an expression is the left operand itself: the
    // expression reads the tail (`if (my $x = 0 or 5) { $x }`).
    let ends_in_list_infix = is_scalar && SourceOf::Initializer.ends_in(&expr);
    let (rest, post_andthen) = {
        let (rws, _) = ws(rest)?;
        // After `my $x = 1 ... 5` the left operand is that whole sequence.
        if ends_in_list_infix {
            (rest, None)
        } else if s.apply_modifier && crate::parser::expr::starts_with_loose_word_logical(rws) {
            let seed = crate::parser::stmt::word_logical_split::seed_read_expr(&s.name);
            let (r, tail) = crate::parser::expr::word_logical_tail_pub(rws, seed)?;
            (r, Some(tail))
        } else {
            (rest, None)
        }
    };
    let expr = match expr {
        expr if ends_in_list_infix => {
            let stmt = Stmt::Expr(super::super::assign::wrap_list_infix_left_operand(
                expr,
                SourceOf::Initializer,
                |value| {
                    Expr::DoStmt(Box::new(Stmt::VarDecl {
                        anonymous: s.anonymous,
                        name: s.name.clone(),
                        expr: value,
                        type_constraint: s.type_constraint.clone(),
                        is_state: s.is_state,
                        is_our: s.is_our,
                        is_dynamic: s.has_dynamic_trait,
                        is_export: s.has_export_trait,
                        export_tags: s.export_tags.clone(),
                        custom_traits: s.custom_traits.clone(),
                        marks: s.marks.clone(),
                        has_initializer: true,
                        constant: None,
                        bind: None,
                        where_constraint: s.where_constraint.clone(),
                    }))
                },
            ));
            let stmt = will_decl(stmt, &var_name_for_leave, s.will_phasers)
                .map_err(|message| PError::fatal_at(message, input))?;
            let (rest, stmt) = parse_comma_chained_decls(rest, stmt, s.apply_modifier)?;
            let (rest, stmt) = if s.apply_modifier {
                consume_scalar_decl_trailing_comma(rest, stmt)?
            } else {
                (rest, stmt)
            };
            if s.apply_modifier {
                let (rest, stmt) = match stmt {
                    Stmt::Expr(infix) => {
                        let (rest, infix) =
                            crate::parser::stmt::word_logical_split::wrap_trailing_word_logical_expr(
                                rest, infix,
                            )?;
                        (rest, Stmt::Expr(infix))
                    }
                    other => (rest, other),
                };
                return parse_statement_modifier(rest, stmt);
            }
            return Ok((rest, stmt));
        }
        other => other,
    };
    let is_shaped_decl = s.shape_dims.is_some();
    let expr = if let Some(dims) = s.shape_dims {
        shaped_array_new_with_data_expr(dims, expr)
    } else {
        expr
    };
    let custom_traits = s.custom_traits.clone();
    // A shaped declaration (`my @a[5] = ...`) keeps its declared shape; mark it so
    // SetLocal does not strip the shape the way a value-copy (`my @u = @shaped`)
    // does.
    let mut marks = s.marks.clone();
    marks.shaped = is_shaped_decl;
    let base_stmt = Stmt::VarDecl {
        anonymous: s.anonymous,
        name: s.name.clone(),
        expr: expr.clone(),
        type_constraint: s.type_constraint.clone(),
        is_state: s.is_state,
        is_our: s.is_our,
        is_dynamic: s.has_dynamic_trait,
        is_export: s.has_export_trait,
        export_tags: s.export_tags.clone(),
        custom_traits,
        marks,
        has_initializer: true,
        constant: None,
        bind: None,
        where_constraint: s.where_constraint.clone(),
    };
    if let Some(stmt) = rewrite_decl_assignment_or_chain(expr.clone(), base_stmt) {
        let stmt = will_decl(stmt, &var_name_for_leave, s.will_phasers.clone())
            .map_err(|message| PError::fatal_at(message, input))?;
        let (rest, stmt) = parse_comma_chained_decls(rest, stmt, s.apply_modifier)?;
        // For scalar declarations, consume trailing sink expressions (e.g. `my $c = 1, 2, 3;`)
        // Only in statement context (apply_modifier=true). In expression context (e.g.,
        // `(my $x=42,1)`) the comma should be left for the enclosing expression to form a list.
        let (rest, stmt) = if is_scalar && s.apply_modifier {
            consume_scalar_decl_trailing_comma(rest, stmt)?
        } else {
            (rest, stmt)
        };
        let stmt = if let Some(tail) = post_andthen.clone() {
            crate::parser::stmt::word_logical_split::tail_stmt(stmt, tail)
        } else {
            stmt
        };
        if s.apply_modifier {
            return parse_statement_modifier(rest, stmt);
        }
        return Ok((rest, stmt));
    }
    let custom_traits = s.custom_traits.clone();
    let mut marks = s.marks.clone();
    marks.shaped = is_shaped_decl;
    let stmt = Stmt::VarDecl {
        anonymous: s.anonymous,
        name: s.name.clone(),
        expr,
        type_constraint: s.type_constraint,
        is_state: s.is_state,
        is_our: s.is_our,
        is_dynamic: s.has_dynamic_trait,
        is_export: s.has_export_trait,
        export_tags: s.export_tags.clone(),
        custom_traits,
        marks,
        has_initializer: true,
        constant: None,
        bind: None,
        where_constraint: s.where_constraint.clone(),
    };
    let stmt = will_decl(stmt, &var_name_for_leave, s.will_phasers.clone())
        .map_err(|message| PError::fatal_at(message, input))?;
    let (rest, stmt) = parse_comma_chained_decls(rest, stmt, s.apply_modifier)?;
    // For scalar declarations, consume trailing sink expressions (e.g. `my $c = 1, 2, 3;`)
    // Only in statement context (apply_modifier=true). In expression context (e.g.,
    // `(my $x=42,1)`) the comma should be left for the enclosing expression to form a list.
    let (rest, stmt) = if is_scalar && s.apply_modifier {
        consume_scalar_decl_trailing_comma(rest, stmt)?
    } else {
        (rest, stmt)
    };
    let stmt = if let Some(tail) = post_andthen {
        crate::parser::stmt::word_logical_split::tail_stmt(stmt, tail)
    } else {
        stmt
    };
    if s.apply_modifier {
        return parse_statement_modifier(rest, stmt);
    }
    Ok((rest, stmt))
}

/// Whether an infix other than a comma or a feed continues the expression after
/// the call of a `.=` declaration.
// Cost: O(w), w = the whitespace before the next token.
fn infix_follows_method_assign(rest: &str) -> Result<bool, PError> {
    let (after, _) = ws(rest)?;
    Ok(crate::parser::expr::starts_with_loose_word_logical(after)
        || crate::parser::stmt::simple_expr_stmt::infix_follows_call(rest)
            && !crate::parser::expr::starts_with_feed(after))
}

/// Handle method-call-assign `.=` in declaration: `my Type $var .= method(args)`
fn handle_method_call_assign(input: &str, s: MyDeclState) -> PResult<'_, Stmt> {
    let (rest, _) = ws(input)?;
    // Indirect form `my $x .= $callable` (`.$callable`: the method name is a
    // Callable or type object held in a variable).
    // A quoted method name (`my MMIOT $m .= "$meth"($arg)`, #20461), as the
    // postfix `."name"(...)` takes it: a plain one names the method, an
    // interpolating one is a dynamic name.
    let quoted = crate::parser::expr::parse_called_quoted_method_name(rest)?;
    let is_quoted = quoted.is_some();
    let (rest, dynamic_name, method_name) = if let Some((r, name)) = quoted {
        match name {
            crate::parser::expr::QuotedMethodName::Static(n) => (r, None, n),
            crate::parser::expr::QuotedMethodName::Dynamic(e) => (r, Some(e), String::new()),
        }
    } else if let Some(after_sigil) = rest.strip_prefix('$')
        && after_sigil.starts_with(|c: char| c.is_alphabetic() || c == '_')
    {
        let (r, var) = super::take_while1(after_sigil, |c: char| {
            c.is_alphanumeric() || c == '_' || c == '-'
        })?;
        (r, Some(Expr::Var(var.to_string())), String::new())
    } else if let Some(after_amp) = rest.strip_prefix('&')
        && after_amp.starts_with(|c: char| c.is_alphabetic() || c == '_')
    {
        // `my %opts .= &get-opts` calls a routine as a method on the fresh
        // variable (`%opts = %opts.&get-opts`), as the statement form does.
        let (r, var) = super::take_while1(after_amp, |c: char| {
            c.is_alphanumeric() || c == '_' || c == '-'
        })?;
        (r, Some(Expr::CodeVar(var.to_string())), String::new())
    } else {
        let (r, name) =
            super::take_while1(rest, |c: char| c.is_alphanumeric() || c == '_' || c == '-')?;
        (r, None, name.to_string())
    };
    // Strip whitespace before checking for args
    let (rest_ws, _) = ws(rest)?;
    // A quoted method name takes parenthesized arguments, as on a postfix
    // `."name"(...)` (rakudo: "Quoted method name requires parenthesized
    // arguments").
    if is_quoted && !rest.starts_with('(') {
        return Err(PError::expected(
            "parenthesized arguments after quoted method name",
        ));
    }
    // Parse optional args (parenthesized, colon-form, or fake-infix adverbs)
    let (rest, args) = if rest_ws.starts_with('(') {
        let (r, _) = parse_char(rest_ws, '(')?;
        let (r, _) = ws(r)?;
        let (r, args) = super::super::super::primary::parse_call_arg_list(r)?;
        let (r, _) = ws(r)?;
        let (r, _) = parse_char(r, ')')?;
        (r, args)
    } else if rest.starts_with(':') && !rest.starts_with("::") {
        // Colon invocant form (no space before ':'): .=method: arg
        crate::parser::stmt::assign::parse_colon_args(rest)?
    } else if rest_ws.starts_with(':') && !rest_ws.starts_with("::") {
        // Fake-infix adverb form (space before ':'): .=method :key<val> :key2<val2>
        super::helpers::parse_fake_infix_adverbs(rest_ws)?
    } else {
        (rest_ws, Vec::new())
    };
    let target_expr = crate::ast::method_assign_decl::invocant(
        &s.name,
        s.type_constraint.as_deref(),
        crate::parser::current_language_version_starts_with("6.c"),
    );
    // The untyped form's self-read is the `.=` invocant, not a use of the
    // variable in its own initializer: exempt it from that check
    // (`outer_redecl`, X::Syntax::Variable::Initializer).
    // Untyped scalar names carry no sigil, so `BareWord` above would name a type;
    // the indirect form needs the variable itself as invocant.
    let target_expr = match (&dynamic_name, &target_expr) {
        (Some(_), Expr::BareWord(n)) if s.type_constraint.is_none() && *n == s.name => {
            Expr::Var(s.name.clone())
        }
        _ => target_expr,
    };
    let custom_traits = s.custom_traits.clone();
    let mut marks = s.marks.clone();
    marks.method_assign_decl = !matches!(target_expr, Expr::BareWord(_));
    // A typed call (`my Foo $u .= new`) is a real initializer, not the
    // declaration's default value: the RakuAST boundary must render it (it
    // rendered a bare `my Foo $u` before). The untyped form already carries
    // `VarMarks::method_assign_decl`; a shaped one (`my @c[2;2] .= new(...)`) keeps
    // the unmarked shape so the compiler builds the shaped container first.
    let has_initializer = matches!(target_expr, Expr::BareWord(_)) && s.shape_dims.is_none();
    let source_callee = dynamic_name.clone();
    let source_args = args.clone();
    let expr = match dynamic_name {
        Some(name_expr) => Expr::DynamicMethodCall {
            target: Box::new(target_expr),
            name_expr: Box::new(name_expr),
            args,
            modifier: None,
            quoted: is_quoted,
        },
        None => Expr::MethodCall {
            target: Box::new(target_expr),
            name: Symbol::intern(&method_name),
            args,
            modifier: None,
            quoted: is_quoted,
            sugar: false,
        },
    };
    // A postfix chain after the call (`my $x .= $m.actions.new`,
    // `my DateTime $d .= new($s).later: :days(2)`) applies to the declared
    // variable's new value and is sunk, as in Rakudo: `.=` binds tighter than
    // the chain, so the variable keeps the `.=` result.
    // In an expression the declaration is a term, and the chain its postfixes.
    let chain_base = (s.apply_modifier && rest.starts_with('.') && !rest.starts_with(".."))
        .then(|| Expr::Var(s.name.clone()))
        .filter(|_| !s.name.starts_with(['@', '%', '&']));
    let (after_ws, _) = ws(rest)?;
    let has_trailing_comma = after_ws.starts_with(',') && !after_ws.starts_with(",,");
    let (rest, chain) = match chain_base {
        Some(base) => {
            let (r, chained) = super::super::super::expr::postfix_expr_continue(rest, base)?;
            (r, Some(chained))
        }
        None => (rest, None),
    };
    // An infix after the call applies to the declared variable
    // (`my $d .= new(1) or die`, `my @a .= new && f`): the expression parser
    // reads the declaration as a term, as it does inside parentheses.
    if s.apply_modifier && infix_follows_method_assign(rest)? {
        return Err(PError::expected(
            "statement (infix operator on declarator requires expression context)",
        ));
    }
    let stmt = if s.apply_modifier && !has_trailing_comma {
        crate::parser::stmt::control::parsed_block::finish_total(
            crate::ast::parsed::ParsedStmt::MethodAssignDecl(Box::new(
                crate::ast::method_assign_decl::MethodAssignDecl {
                    name: s.name,
                    anonymous: s.anonymous,
                    type_constraint: s.type_constraint,
                    is_state: s.is_state,
                    is_our: s.is_our,
                    is_dynamic: s.has_dynamic_trait,
                    is_export: s.has_export_trait,
                    export_tags: s.export_tags,
                    custom_traits: s.custom_traits,
                    marks: s.marks,
                    where_constraint: s.where_constraint,
                    method: Symbol::intern(&method_name),
                    callee: source_callee.map(Box::new),
                    quoted: is_quoted,
                    args: source_args,
                    chain: chain.clone().map(Box::new),
                    shape: s.shape_dims.clone(),
                    is_v6c: crate::parser::current_language_version_starts_with("6.c"),
                },
            )),
        )
    } else {
        // Without the statement-level source-form record (an expression-position
        // declaration, or a list continuing it) the `.=` initializer keeps its
        // spelling in a transparent `Expr::CompoundAssign` marker; the
        // RakuAST boundary reads it back as `Initializer::CallAssign` (#11431).
        let expr = if s.shape_dims.is_none() {
            let target = match &expr {
                Expr::MethodCall { target, .. } | Expr::DynamicMethodCall { target, .. } => {
                    target.as_ref().clone()
                }
                _ => Expr::BareWord(String::new()),
            };
            Expr::CompoundAssign {
                target: Box::new(target),
                op: crate::ast::method_assign_decl::DECL_INITIALIZER_OP.to_string(),
                rhs: Box::new(expr.clone()),
                expanded: Box::new(expr),
            }
        } else {
            expr
        };
        Stmt::VarDecl {
            anonymous: s.anonymous,
            name: s.name,
            expr,
            type_constraint: s.type_constraint,
            is_state: s.is_state,
            is_our: s.is_our,
            is_dynamic: s.has_dynamic_trait,
            is_export: s.has_export_trait,
            export_tags: s.export_tags.clone(),
            custom_traits,
            marks,
            has_initializer,
            constant: None,
            bind: None,
            where_constraint: s.where_constraint.clone(),
        }
    };
    if chain.is_some() {
        if s.apply_modifier {
            return parse_statement_modifier(rest, stmt);
        }
        return Ok((rest, stmt));
    }
    // Handle trailing comma list
    let (rest, _) = ws(rest)?;
    if rest.starts_with(',') && !rest.starts_with(",,") {
        let (r, _) = parse_char(rest, ',')?;
        let (r, _) = ws(r)?;
        let mut sink_stmts = vec![stmt];
        if !r.starts_with([';', '}', ')', ']']) && !r.is_empty() {
            let (mut r_inner, first_sink) = expression(r)?;
            sink_stmts.push(Stmt::Expr(first_sink));
            loop {
                let (r2, _) = ws(r_inner)?;
                if !r2.starts_with(',') || r2.starts_with(",,") {
                    r_inner = r2;
                    break;
                }
                let (r2, _) = parse_char(r2, ',')?;
                let (r2, _) = ws(r2)?;
                if r2.starts_with([';', '}', ')', ']']) || r2.is_empty() {
                    r_inner = r2;
                    break;
                }
                let (r2, next_sink) = expression(r2)?;
                sink_stmts.push(Stmt::Expr(next_sink));
                r_inner = r2;
            }
            let combined = sunk_list(sink_stmts);
            if s.apply_modifier {
                return parse_statement_modifier(r_inner, combined);
            }
            return Ok((r_inner, combined));
        }
        let combined = sunk_list(sink_stmts);
        if s.apply_modifier {
            return parse_statement_modifier(r, combined);
        }
        return Ok((r, combined));
    }
    if s.apply_modifier {
        return parse_statement_modifier(rest, stmt);
    }
    Ok((rest, stmt))
}

/// A declaration followed by sunk list items (`my $x = 1, 2`): one scopeless
/// block, except a `.=` declaration (`my Int $c .= new(), 5`), which RakuAST
/// reads as one comma application and the parser keeps as such.
// Cost: O(n), n = size of the statements.
fn sunk_list(mut stmts: Vec<Stmt>) -> Stmt {
    let call_assign_head = matches!(
        stmts.first(),
        Some(Stmt::VarDecl { expr: Expr::CompoundAssign { op, .. }, .. })
            if op == crate::ast::method_assign_decl::DECL_INITIALIZER_OP
    );
    if !call_assign_head
        || stmts.len() < 2
        || !stmts[1..].iter().all(|s| matches!(s, Stmt::Expr(_)))
    {
        return crate::parser::stmt::control::parsed_block::finish_total(
            crate::ast::parsed::ParsedStmt::CommaDecls(stmts),
        );
    }
    let items = stmts
        .drain(1..)
        .filter_map(|s| match s {
            Stmt::Expr(item) => Some(item),
            _ => None,
        })
        .collect();
    let head = Box::new(stmts.remove(0));
    crate::parser::stmt::control::parsed_block::finish_total(
        crate::ast::parsed::ParsedStmt::CallAssignList { head, items },
    )
}

/// Handle binding `:=` or `::=`.
fn handle_binding(input: &str, s: MyDeclState) -> PResult<'_, Stmt> {
    let (rest, _) = ws(input)?;
    // `:=` is item-assignment precedence: a loose word-logical ends the
    // initializer. A statement re-attaches the tail below
    // (`my $x := 1 orelse 2` is `(my $x := 1) orelse 2`, #18938).
    let (mut rest, mut expr) = parse_assign_expr_or_comma_no_word_logical(rest)?;
    let (tail, _) = ws(rest)?;
    if let Expr::BareWord(name) = &expr
        && !tail.is_empty()
        && !tail.starts_with(';')
        && !tail.starts_with('}')
        && let Ok((r_after, arg_expr)) = parse_assign_expr_or_comma(tail)
    {
        expr = Expr::Call {
            name: Symbol::intern(name),
            args: vec![arg_expr],
            listop: false,
        };
        rest = r_after;
    }
    let bound_name = s.name.clone();
    // `my %h := %$m` (Slice 2c, hash form): the parser desugars `%$m` (hash-context
    // deref of a scalar `$m` holding a hash by reference) into a `.hash` MethodCall,
    // which materializes a *copy* and so loses the binding's sharing semantics. When
    // the bind target is a hash and the source is a plain `%$var` deref, rewrite it
    // to `HashVar(var)` so it takes the same `:=` cell-sharing path the array form
    // (`@a := @$n`, parsed as `ArrayVar`) already uses (mirrors #3268). Only the
    // plain-scalar case is rewritten; `%$/`, `%$_`, etc. keep their `.hash`
    // coercion since they are not value-aliases of a user container. A written
    // `$o.hash` call (not the `%$o` spelling) calls the method, which a class
    // may define itself (#22157).
    if bound_name.starts_with('%')
        && let Expr::MethodCall {
            target,
            name,
            args,
            modifier: None,
            sugar: true,
            ..
        } = &expr
        && name.resolve() == "hash"
        && args.is_empty()
        && let Expr::Var(var_name) = target.as_ref()
        // TODO: `my %args := %$args` (the scalar and the hash share a name)
        // keeps the `.hash` copy: the rewritten `HashVar(args)` is spelled like
        // the hash being declared, so the declaration scan would take it for
        // `my %args := %args` ("initialize itself"). The right fix is a
        // distinct node for the scalar deref, which also lets this bind alias.
        && bound_name.get(1..) != Some(var_name.as_str())
    {
        expr = Expr::HashVar(var_name.clone());
    }
    // A `$` scalar bound (`:=`) to a value is NOT a Scalar container, so
    // `@a = $bound` must flatten a Positional value rather than itemize it.
    // Mark the VarDecl with an internal trait the compiler reads to emit
    // MarkScalarBindContext (instead of wrapping in a SyntheticBlock, which
    // would change the value when the bind is used as an expression).
    let is_scalar_bind = crate::ast::bind_decl::is_scalar_bind_name(&bound_name);
    // A natively-typed variable (`my int $x`, `my num $n`, `my str $s`) is not a
    // container, so it cannot be bound with `:=` — Raku raises X::Bind::NativeType.
    if is_scalar_bind
        && let Some(tc) = s.type_constraint.as_deref()
        && crate::native_types::is_native_array_element_type(tc)
    {
        let display = format!("${}", bound_name);
        let msg = format!(
            "Cannot bind to natively typed variable '{}'; use assignment instead",
            display
        );
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert("name", crate::ast::compile_error::ErrAttr::str(display));
        attrs.insert(
            "message",
            crate::ast::compile_error::ErrAttr::str(msg.clone()),
        );
        let ex = crate::ast::compile_error::CompileError::make_instance(
            Symbol::intern("X::Bind::NativeType"),
            attrs,
        );
        return Err(PError::fatal_with_exception(msg, Box::new(ex)));
    }
    let custom_traits = s.custom_traits.clone();
    // The bookkeeping around the declaration (`VarMarks::bound`, `MarkReadonly`, the
    // bound-array records) is added by the lowering of the node
    // (`ast::bind_decl::expand`), shared with the RakuAST lowerer.
    let stmt = crate::parser::stmt::control::parsed_block::finish(
        crate::ast::parsed::ParsedStmt::BindDecl(Box::new(Stmt::VarDecl {
            anonymous: s.anonymous,
            name: s.name,
            expr,
            type_constraint: s.type_constraint,
            is_state: s.is_state,
            is_our: s.is_our,
            is_dynamic: s.has_dynamic_trait,
            is_export: s.has_export_trait,
            export_tags: s.export_tags.clone(),
            custom_traits,
            marks: s.marks.clone(),
            has_initializer: false,
            constant: None,
            bind: is_scalar_bind.then_some(crate::ast::bind_decl::BindKind::Scalar),
            where_constraint: s.where_constraint.clone(),
        })),
    )
    .map_err(PError::from_runtime)?;
    if s.apply_modifier {
        let seed = crate::parser::stmt::word_logical_split::seed_read_expr(&bound_name);
        let (rest, stmt) =
            crate::parser::stmt::word_logical_split::wrap_trailing_word_logical(rest, stmt, seed)?;
        return parse_statement_modifier(rest, stmt);
    }
    Ok((rest, stmt))
}

/// The expression that reads the variable a declaration named `name` (the
/// parser's spelling: `x`, `@a`, `%h`, `&f`) declares, as the parser builds it
/// for the same variable written on its own.
// Cost: O(k), k = length of the name.
fn declared_var_expr(name: &str) -> Expr {
    match name.split_at_checked(1) {
        Some(("@", rest)) => Expr::ArrayVar(rest.to_string()),
        Some(("%", rest)) => Expr::HashVar(rest.to_string()),
        Some(("&", rest)) => Expr::CodeVar(rest.to_string()),
        _ => Expr::Var(name.to_string()),
    }
}
