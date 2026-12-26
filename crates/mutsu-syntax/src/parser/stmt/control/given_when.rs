use super::*;

/// Parse `given`/`when`/`default`.
pub fn given_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("given", input).ok_or_else(|| PError::expected("given statement"))?;
    let (rest, _) = ws1(rest)?;
    let (rest, topic) = block_header(rest, parse_comma_or_expr)?;
    let (rest, _) = ws(rest)?;
    // Check for pointy block: given EXPR -> $param { ... }
    let start = rest;
    let (rest, params) = pointy_topic_params(rest)?;
    let (rest, block) = super::parsed_block::parsed_block(start, rest, params)?;
    let stmt = super::parsed_block::finish(crate::ast::parsed::ParsedStmt::Given { topic, block })
        .map_err(PError::from_runtime)?;
    Ok((rest, stmt))
}

/// The `-> $param` / `<-> $param` of a topic block (`given EXPR -> $v { }`,
/// `when EXPR -> $v { }`), or no parameters.
fn pointy_topic_params(rest: &str) -> PResult<'_, crate::ast::parsed::BlockParams> {
    // `<->` makes the parameter `is rw` (#20643).
    let (rw_block, arrow) = match rest.strip_prefix("<->") {
        Some(r) => (true, Some(r)),
        None => (false, rest.strip_prefix("->")),
    };
    let Some(r) = arrow else {
        return Ok((rest, crate::ast::parsed::BlockParams::None));
    };
    let (r, _) = ws(r)?;
    // `given 1 -> { }`: no parameters, so the call with the topic dies at run
    // time, as on rakudo (#22962).
    if r.starts_with('{') {
        return Ok((r, crate::ast::parsed::BlockParams::List(Vec::new())));
    }
    let (r, pd) = parse_pointy_param(r)?;
    let pd = super::conditionals::rw_block_param(pd, rw_block);
    let (r, _) = ws(r)?;
    // `given 1 -> $x, $y? { }`: the block is called with the topic alone, so
    // the later parameters are optional ones (rakudo binds them at run time).
    if r.starts_with(',') {
        let (r, (_, _, _, defs, _, _)) = super::parse_for_params(rest)?;
        let defs = defs
            .into_iter()
            .map(|pd| super::conditionals::rw_block_param(pd, rw_block))
            .collect();
        let (r, _) = ws(r)?;
        return Ok((r, crate::ast::parsed::BlockParams::List(defs)));
    }
    // `given 1 -> $x --> Int { }`: the return type, as on `if`, is not kept.
    let r = match r.strip_prefix("-->") {
        Some(after) => {
            let (after, _) = super::super::parse_return_type_annotation_pub(after)?;
            ws(after)?.0
        }
        None => r,
    };
    let params = crate::ast::parsed::BlockParams::Topic {
        name: Some(pd.name.clone()),
        def: Some(Box::new(pd)),
    };
    Ok((r, params))
}

pub fn when_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("when", input).ok_or_else(|| PError::expected("when statement"))?;
    let (rest, _) = ws1(rest)?;
    // A `when` matcher is a full comma expression. This is the same parsing
    // rule used by `if` conditions, and is required for element-wise
    // smartmatching of list topics (`when * == 1, * { ... }`).
    let (rest, cond) = super::conditionals::conditional_expr(rest)?;
    let (rest, _) = ws(rest)?;
    // An undeclared bareword in term position immediately followed by a block is
    // treated by raku as a function call that gobbles the block (e.g.
    // `when X::Y {}` parses as `when X::Y({...})`), which then leaves the `when`
    // without its required block. This produces an X::Syntax::BlockGobbled sorrow
    // plus an X::Syntax::Missing(block) panic, bundled in an X::Comp::Group.
    //
    // raku diagnoses this for *any* undeclared name because its parser has
    // already executed every `use` at BEGIN time — declaration order matters
    // there too (`when Foo {}; class Foo {}` is the same error). mutsu's
    // parse-time symbol table is a close approximation: `register_module_exports`
    // scans each `use`d module's source for the types it declares, transitively
    // and memoized, so imported names are known here as well. The one thing that
    // approximation cannot cover is a module the parser could not resolve to a
    // file (an `inst#` installed repository, a runtime `require`, a module
    // missing from this environment) — `type_index_is_complete` reports that,
    // and while it is false the diagnosis stays restricted to the reserved
    // `X::`/`CX::` exception namespaces, whose members are either known builtin
    // exceptions or genuinely undeclared.
    if rest.starts_with('{')
        && let Expr::BareWord(name) = &cond
        && (crate::parser::stmt::simple::type_index_is_complete()
            || name.starts_with("X::")
            || name.starts_with("CX::"))
        && !bareword_names_known_term(name)
    {
        return Err(gobbled_block_error(name, rest.len()));
    }
    // `when Int -> $v { }`: rakudo calls a pointy `when` block with no
    // arguments, so a required parameter fails to bind at run time ("Too few
    // positionals passed"). The block is that pointy block, called.
    let (rest, block) = if rest.starts_with("->") || rest.starts_with("<->") {
        let start = rest;
        let (rest, pointy) = crate::parser::primary::primary(start)?;
        let body = vec![Stmt::Expr(Expr::CallOn {
            target: Box::new(pointy),
            args: Vec::new(),
        })];
        let spans = super::parsed_block::block_spans(start, start, rest, &body);
        let block = crate::ast::parsed::ParsedBlock {
            span: spans.span,
            list: spans.list,
            blockoid: spans.blockoid,
            params: crate::ast::parsed::BlockParams::None,
            body,
        };
        (rest, block)
    } else {
        super::parsed_block::parsed_block(rest, rest, crate::ast::parsed::BlockParams::None)?
    };
    let stmt = super::parsed_block::finish(crate::ast::parsed::ParsedStmt::When {
        condition: cond,
        block,
    })
    .map_err(PError::from_runtime)?;
    Ok((rest, stmt))
}

/// Whether a bareword `when` matcher names something the parser already knows,
/// and so cannot be a routine call that gobbled the block.
fn bareword_names_known_term(name: &str) -> bool {
    use crate::parser::stmt::simple;
    // `self` is the current method invocant, and `X` is the CORE exception
    // package. Both are complete terms, never routine calls that gobble a block.
    if name == "self" || name == "X" {
        return true;
    }
    // `nqp::const::NAME` is a compile-time integer constant (see
    // `compiler::nqp_forms::nqp_const_value`), a complete term.
    if name.starts_with("nqp::const::") {
        return true;
    }
    // A RakuAST model class is a CORE type object (`when RakuAST::Infix { }`),
    // abstract ones such as `RakuAST::Literal` included.
    if name.starts_with("RakuAST::")
        && (crate::core_type_names::contains(name)
            || crate::rakuast::is_registered_type_object(name))
    {
        return true;
    }
    // A type smiley (`when Map:D { }`, `when Channel:U { }`) can only attach to
    // a type name, so the name is never a routine call whatever the base is —
    // an undeclared base is a different diagnostic ("Type ... is not declared").
    if name.ends_with(":D") || name.ends_with(":U") || name.ends_with(":_") {
        return true;
    }
    if crate::known_types::is_known_type_constraint(name)
        || crate::known_compound_types::is_known_compound_type(name)
        || crate::builtin_enum_consts::is_variant(name)
        || crate::known_types::is_builtin_constant_term(name)
        || simple::is_user_declared_type(name)
        || simple::is_user_declared_value_term(name)
        || simple::is_user_declared_enum_value(name)
        // A `constant FOO is export` in a `use`d module: a complete nullary
        // term, harvested by the module scan.
        || simple::is_imported_value_term(name)
        // A declared routine used as a matcher (`when foo { }`) really does
        // gobble the block in raku, but the message differs and the construct is
        // vanishingly rare; leaving it alone keeps this check to the case the
        // ticket is about.
        || simple::is_user_declared_sub(name)
        // A class declared in a `unit module` is registered under its short
        // name while the remaining compilation unit is parsed.  Its valid
        // package-qualified spelling therefore needs the same protection from
        // block gobbling as the short name (`RakuConfig::BadConfig`, from
        // RakuConfig, is the ecosystem example).
        || name
            .rsplit_once("::")
            .is_some_and(|(_, last)| simple::is_user_declared_type(last))
    {
        return true;
    }
    // A package-qualified enum value: `when Day::Mon { }`,
    // `when HTTP::HPACK::Indexing::Indexed { }`. The head names the enum type
    // (or, for a constant, the declaring package) and the last segment one of
    // its values.
    if let Some((head, last)) = name.rsplit_once("::") {
        let head_is_enum_type = simple::is_user_declared_enum_type(head)
            || head
                .rsplit_once("::")
                .is_some_and(|(_, short)| simple::is_user_declared_enum_type(short));
        let head_is_type = simple::is_user_declared_type(head)
            || head
                .rsplit_once("::")
                .is_some_and(|(_, short)| simple::is_user_declared_type(short))
            || crate::known_types::is_known_type_constraint(head)
            || crate::known_compound_types::is_known_compound_type(head);
        let last_is_value = simple::is_user_declared_enum_value(last)
            || crate::builtin_enum_consts::is_variant(last)
            || simple::is_imported_value_term(last);
        if (head_is_enum_type && !last.is_empty())
            || (head_is_type && (last_is_value || last.contains('-')))
        {
            return true;
        }
    }
    false
}

/// Build the `X::Comp::Group` raised when an undeclared bareword gobbles the
/// block that a surrounding construct (e.g. `when`) required.
///
/// `remaining_len` is the length of the still-unparsed input at the offending
/// `when`, so the CLI can report a line/column. Both matter for diagnosability:
/// the message used to be the bare `X::Comp::Group: Missing block` with no name
/// and no location, which in a 1300-line module (`Raku::Pod::Render`'s
/// `ProcessedPod`, whose `when X::LibCurl { … }` is undeclared because its
/// `LibCurl::Easy` dependency is absent) said nothing about where to look. raku
/// names the routine and the line; now so does mutsu.
fn gobbled_block_error(name: &str, remaining_len: usize) -> PError {
    let sorrow = crate::ast::compile_error::CompileError::make_exception(
        "X::Syntax::BlockGobbled",
        &[
            (
                "what",
                crate::ast::compile_error::ErrAttr::str(name.to_string()),
            ),
            (
                "message",
                crate::ast::compile_error::ErrAttr::str(format!(
                    "Function '{name}' needs parens to avoid gobbling block \
                     (or perhaps it's a class that's not declared or available in this scope?)"
                )),
            ),
        ],
    );
    let panic = crate::ast::compile_error::CompileError::make_exception(
        "X::Syntax::Missing",
        &[
            (
                "what",
                crate::ast::compile_error::ErrAttr::str("block".to_string()),
            ),
            (
                "message",
                crate::ast::compile_error::ErrAttr::str(format!(
                    "Missing block (apparently claimed by '{name}')"
                )),
            ),
        ],
    );
    let group = crate::ast::compile_error::CompileError::make_comp_group(
        format!(
            "Function '{name}' needs parens to avoid gobbling block \
             (or perhaps it's a class that's not declared or available in this scope?)\n\
             Missing block (apparently claimed by '{name}')"
        ),
        Some(panic),
        vec![sorrow],
        vec![],
    );
    let mut err = PError::fatal_with_exception(
        format!(
            "X::Comp::Group: Function '{name}' needs parens to avoid gobbling block \
             (or perhaps it's a class that's not declared or available in this scope?)\n\
             Missing block (apparently claimed by '{name}')"
        ),
        Box::new(group),
    );
    err.remaining_len = Some(remaining_len);
    err
}

pub fn default_stmt(input: &str) -> PResult<'_, Stmt> {
    let rest = keyword("default", input).ok_or_else(|| PError::expected("default statement"))?;
    let (rest, _) = ws(rest)?;
    let (rest, block) =
        super::parsed_block::parsed_block(rest, rest, crate::ast::parsed::BlockParams::None)?;
    let stmt = super::parsed_block::finish(crate::ast::parsed::ParsedStmt::Default(block))
        .map_err(PError::from_runtime)?;
    Ok((rest, stmt))
}
